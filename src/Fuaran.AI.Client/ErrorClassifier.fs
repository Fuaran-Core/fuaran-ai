// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

namespace Fuaran.AI.Client

open System
open Fuaran.Core
open Fuaran.AI
open Fuaran.Transport

/// Pure HTTP status, header, and vendor JSON error-body classifier preserving `Retry-After` delays into `Fuaran.Transport`.
[<RequireQualifiedAccess>]
module ErrorClassifier =

    [<Literal>]
    let private MaxRetryDelayMs = 999_999_999_000L

    let private tryField (name: string) (doc: JDoc) : JDoc option =
        match doc with
        | DObj fields -> fields |> List.tryFind (fun (k, _) -> k = name) |> Option.map snd
        | _ -> None

    let private tryStr (name: string) (doc: JDoc) : string option =
        match tryField name doc with
        | Some(DStr s) when not (String.IsNullOrWhiteSpace s) -> Some s
        | _ -> None

    let private tryFloat (doc: JDoc) : float option =
        match JDocDecoder.float doc with
        | Ok v when not (Double.IsNaN v) && not (Double.IsInfinity v) -> Some v
        | _ -> None

    /// Culture-invariant hand parser for non-negative ASCII integer or decimal numbers (`"12"`, `"1.5"`, `"250"`).
    let private tryParseNonNegativeDecimal (raw: string) : float option =
        if String.IsNullOrWhiteSpace raw then
            None
        else
            let s = raw.Trim()
            let mutable i = 0
            let mutable intPart = 0.0
            let mutable intDigits = 0

            while i < s.Length && s[i] >= '0' && s[i] <= '9' do
                intPart <- intPart * 10.0 + float (int s[i] - int '0')
                intDigits <- intDigits + 1
                i <- i + 1

            let mutable fracPart = 0.0
            let mutable fracScale = 0.1
            let mutable fracDigits = 0

            if i < s.Length && s[i] = '.' then
                i <- i + 1

                while i < s.Length && s[i] >= '0' && s[i] <= '9' do
                    fracPart <- fracPart + float (int s[i] - int '0') * fracScale
                    fracScale <- fracScale * 0.1
                    fracDigits <- fracDigits + 1
                    i <- i + 1

            if i = s.Length && (intDigits > 0 || fracDigits > 0) then
                Some(intPart + fracPart)
            else
                None

    let private clampMs (msFloat: float) : RetryAfter =
        if Double.IsNaN msFloat || msFloat <= 0.0 then
            RetryAfter.ofMilliseconds 0L
        elif msFloat >= float MaxRetryDelayMs then
            RetryAfter.ofMilliseconds MaxRetryDelayMs
        else
            RetryAfter.ofMilliseconds (int64 (Math.Ceiling msFloat))

    /// Extract `RetryAfter` from response headers (`retry-after-ms` or integer/decimal `Retry-After` seconds).
    let tryParseRetryAfterHeaders (headers: (string * string) list) : RetryAfter option =
        match Headers.tryFind "retry-after-ms" headers with
        | Some rawMs -> tryParseNonNegativeDecimal rawMs |> Option.map clampMs
        | None ->
            match TransportError.tryRetryAfter headers with
            | Some span ->
                let ms = RetryDecision.toMs span
                Some(RetryAfter.ofMilliseconds ms)
            | None ->
                match Headers.tryFind "Retry-After" headers with
                | Some rawSec ->
                    tryParseNonNegativeDecimal rawSec
                    |> Option.map (fun sec -> clampMs (sec * 1000.0))
                | None -> None

    let private tryParseGoogleRetryDelay (detailsDoc: JDoc) : RetryAfter option =
        match detailsDoc with
        | DArr items ->
            items
            |> List.tryPick (fun item ->
                match tryStr "retryDelay" item with
                | Some delayStr when delayStr.EndsWith("s", StringComparison.OrdinalIgnoreCase) ->
                    let numeric = delayStr.Substring(0, delayStr.Length - 1)

                    tryParseNonNegativeDecimal numeric
                    |> Option.map (fun sec -> clampMs (sec * 1000.0))
                | _ -> None)
        | _ -> None

    /// Extract `RetryAfter` from structured vendor JSON error bodies (`retry_after` or Google RPC `RetryInfo.retryDelay`).
    let tryParseRetryAfterBody (doc: JDoc) : RetryAfter option =
        let topRetry =
            tryField "retry_after" doc
            |> Option.bind tryFloat
            |> Option.map (fun sec -> clampMs (sec * 1000.0))

        match topRetry with
        | Some _ -> topRetry
        | None ->
            match tryField "error" doc with
            | Some errObj ->
                let nestedRetry =
                    tryField "retry_after" errObj
                    |> Option.bind tryFloat
                    |> Option.map (fun sec -> clampMs (sec * 1000.0))

                match nestedRetry with
                | Some _ -> nestedRetry
                | None -> tryField "details" errObj |> Option.bind tryParseGoogleRetryDelay
            | None -> None

    let private extractErrorMessage (statusCode: int) (body: string) (docOpt: JDoc option) : string =
        let fromDoc =
            docOpt
            |> Option.bind (fun doc ->
                match tryField "error" doc with
                | Some(DStr s) when not (String.IsNullOrWhiteSpace s) -> Some s
                | Some errObj ->
                    tryStr "message" errObj
                    |> Option.orElseWith (fun () -> tryStr "type" errObj)
                    |> Option.orElseWith (fun () -> tryStr "status" errObj)
                | None -> tryStr "message" doc)

        match fromDoc with
        | Some msg -> msg
        | None ->
            let trimmed = if isNull body then "" else body.Trim()

            if trimmed <> "" then
                if trimmed.Length > 400 then
                    trimmed.Substring(0, 400) + "..."
                else
                    trimmed
            else
                sprintf "HTTP %d" statusCode

    let private extractErrorCode (docOpt: JDoc option) : string option =
        docOpt
        |> Option.bind (fun doc ->
            match tryField "error" doc with
            | Some errObj ->
                tryStr "code" errObj
                |> Option.orElseWith (fun () -> tryStr "type" errObj)
                |> Option.orElseWith (fun () -> tryStr "status" errObj)
            | None -> tryStr "code" doc)

    /// Classify a non-2xx HTTP response `(statusCode, headers, body)` into `Fuaran.AI.ProviderError`, preserving `Retry-After`.
    let classifyResponse (statusCode: int) (headers: (string * string) list) (body: string) : ProviderError =
        let docOpt =
            if String.IsNullOrWhiteSpace body then
                None
            else
                match JDoc.read Codec.defaultLimits body with
                | Ok doc -> Some doc
                | Error _ -> None

        let retryAfterOpt =
            match tryParseRetryAfterHeaders headers with
            | Some r -> Some r
            | None -> docOpt |> Option.bind tryParseRetryAfterBody

        let message = extractErrorMessage statusCode body docOpt
        let codeOpt = extractErrorCode docOpt

        match statusCode with
        | 401
        | 403 -> ProviderError.Authentication(Some statusCode, message)
        | 429 -> ProviderError.RateLimited(Some 429, retryAfterOpt, message)
        | 408 -> ProviderError.TransientServer(408, retryAfterOpt, message)
        | 529 -> ProviderError.TransientServer(529, retryAfterOpt, message)
        | s when s >= 500 -> ProviderError.TransientServer(s, retryAfterOpt, message)
        | 400
        | 422 ->
            match codeOpt with
            | Some "invalid_json_schema" -> ProviderError.SchemaUnsupported("json_schema", message)
            | _ -> ProviderError.PermanentClient(statusCode, message)
        | other -> ProviderError.PermanentClient(other, message)

    /// Bridge `classifyResponse` into `Fuaran.Transport.HttpCall.sendWith` / `streamWith` so retryable statuses (`408`, `429`, `5xx`, `529`)
    /// and their parsed `Retry-After` durations reach `Fuaran.Transport.RetryDecision.decide` intact.
    let toTransportError (response: HttpResponse) : TransportError =
        match Headers.tryFind TransportError.RefusedHeader response.Headers with
        | Some _ -> TransportError.Refused response.Body
        | None ->
            let classified = classifyResponse response.StatusCode response.Headers response.Body

            if ProviderError.isRetryable classified then
                let waitOpt =
                    ProviderError.retryAfter classified |> Option.map RetryAfter.toTimeSpan

                TransportError.Transient(response, waitOpt)
            else
                TransportError.Permanent response

    let private classifyTransportError (partialBlocks: ContentBlock list) (error: TransportError) : ProviderError =
        match error with
        | TransportError.Transient(resp, _)
        | TransportError.Permanent resp -> classifyResponse resp.StatusCode resp.Headers resp.Body
        | TransportError.Network msg ->
            if partialBlocks.IsEmpty then
                ProviderError.TransientNetwork msg
            else
                ProviderError.StreamAborted(partialBlocks, msg)
        | TransportError.Refused reason -> ProviderError.RateLimited(None, None, reason)

    /// Translate a terminal `Fuaran.Transport.RetryFailure` into `Fuaran.AI.ProviderError`, wrapping multi-attempt exhaustion in `RetriesExhausted`.
    let ofRetryFailure (partialBlocks: ContentBlock list) (failure: RetryFailure) : ProviderError =
        let lastError =
            match failure.LastError with
            | Some err -> classifyTransportError partialBlocks err
            | None ->
                if partialBlocks.IsEmpty then
                    ProviderError.TransientNetwork "Operation cancelled before first attempt."
                else
                    ProviderError.StreamAborted(partialBlocks, "Operation cancelled.")

        match failure.Reason with
        | Fuaran.Transport.StopReason.ChunkDelivered ->
            match lastError with
            | ProviderError.StreamAborted _ -> lastError
            | other -> ProviderError.StreamAborted(partialBlocks, ProviderError.toMessage other)
        | Fuaran.Transport.StopReason.Cancelled ->
            if partialBlocks.IsEmpty then
                ProviderError.TransientNetwork "Operation cancelled."
            else
                ProviderError.StreamAborted(partialBlocks, "Operation cancelled.")
        | Fuaran.Transport.StopReason.AttemptsExhausted
        | Fuaran.Transport.StopReason.DeadlineReached when failure.Attempts > 1 ->
            ProviderError.RetriesExhausted(failure.Attempts, lastError)
        | _ -> lastError
