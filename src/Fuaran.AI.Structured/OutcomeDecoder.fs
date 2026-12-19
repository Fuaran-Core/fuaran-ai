// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

namespace Fuaran.AI.Structured

open System
open Fuaran.Core
open Fuaran.AI

/// Immutable stream accumulator preserving raw un-repaired text and tool-input chunks across constrained streams.
type StructuredStreamState = private {
    Core: StreamAccumulator
    RawTextChunksRev: string list
    RawToolChunksRev: string list
    Usage: Usage option
    StopReason: StopReason option
    StreamError: ProviderError option
}

/// Pure, total outcome decoding over constrained `CallResponse` payloads and `StreamEvent` sequences.
[<RequireQualifiedAccess>]
module OutcomeDecoder =

    /// Empty stream state prior to receiving any `StreamEvent`.
    let initialStreamState: StructuredStreamState = {
        Core = StreamAccumulator.initial
        RawTextChunksRev = []
        RawToolChunksRev = []
        Usage = None
        StopReason = None
        StreamError = None
    }

    /// Fold one `StreamEvent` into `state`.
    let stepStream (state: StructuredStreamState) (event: StreamEvent) : StructuredStreamState =
        let nextCore = StreamAccumulator.step state.Core event

        match event with
        | StreamEvent.TextDelta(_, text) -> {
            state with
                Core = nextCore
                RawTextChunksRev =
                    if text = "" then
                        state.RawTextChunksRev
                    else
                        text :: state.RawTextChunksRev
          }
        | StreamEvent.ToolInputDelta(_, partialJson) -> {
            state with
                Core = nextCore
                RawToolChunksRev =
                    if partialJson = "" then
                        state.RawToolChunksRev
                    else
                        partialJson :: state.RawToolChunksRev
          }
        | StreamEvent.UsageDelta usage -> {
            state with
                Core = nextCore
                Usage = Some usage
          }
        | StreamEvent.MessageStop stopReason -> {
            state with
                Core = nextCore
                StopReason = Some stopReason
          }
        | StreamEvent.StreamError err -> {
            state with
                Core = nextCore
                StreamError = Some err
          }
        | StreamEvent.ToolUseStart _
        | StreamEvent.ThinkingDelta _ -> { state with Core = nextCore }

    /// Fold an ordered list of `StreamEvent` values into `state`.
    let foldStream (state: StructuredStreamState) (events: StreamEvent list) : StructuredStreamState =
        List.fold stepStream state events

    let private collectVisibleText (blocks: ContentBlock list) : string =
        blocks
        |> List.choose (function
            | ContentBlock.Text t -> Some t
            | _ -> None)
        |> String.concat ""

    let private collectPartialTextFromBlocks (blocks: ContentBlock list) : string =
        let visible = collectVisibleText blocks

        if visible <> "" then
            visible
        else
            blocks
            |> List.choose (function
                | ContentBlock.ToolUse(_, _, DObj [ "_partialJson", DStr raw ]) -> Some raw
                | ContentBlock.ToolUse(_, _, doc) ->
                    match JDoc.tryWrite doc with
                    | Ok s -> Some s
                    | Error _ -> None
                | _ -> None)
            |> String.concat ""

    let rec private stripNullObjectMembers (doc: JDoc) : JDoc =
        match doc with
        | DObj fields ->
            fields
            |> List.choose (fun (k, v) ->
                match v with
                | DNull -> None
                | other -> Some(k, stripNullObjectMembers other))
            |> DObj
        | DArr items -> DArr(items |> List.map stripNullObjectMembers)
        | other -> other

    let private runDecoder
        (decoder: JDocDecoder<'T>)
        (rawTextOpt: string option)
        (payloadDoc: JDoc)
        (response: CallResponse)
        : StructuredCallOutcome<'T> =
        match decoder payloadDoc with
        | Ok value -> StructuredCallOutcome.Decoded(value, payloadDoc, response)
        | Error err ->
            let cleaned = stripNullObjectMembers payloadDoc

            if cleaned <> payloadDoc then
                match decoder cleaned with
                | Ok value -> StructuredCallOutcome.Decoded(value, cleaned, response)
                | Error err2 -> StructuredCallOutcome.DecodeFailed(DecodeError.render err2, rawTextOpt, response)
            else
                StructuredCallOutcome.DecodeFailed(DecodeError.render err, rawTextOpt, response)

    /// Decode a completed `CallResponse` through `decoder`, surfacing `ProviderRefusal` and `TruncatedAtMaxTokens` without throwing.
    let decodeResponse
        (decoder: JDocDecoder<'T>)
        (negotiated: NegotiatedConstraint option)
        (response: CallResponse)
        : StructuredCallOutcome<'T> =
        match response.StopReason with
        | StopReason.ContentFilter ->
            let text = collectVisibleText response.Content
            let msgOpt = if String.IsNullOrWhiteSpace text then None else Some text
            StructuredCallOutcome.ProviderRefusal(response.StopReason, msgOpt, response)

        | StopReason.MaxTokens ->
            let partial = collectPartialTextFromBlocks response.Content
            StructuredCallOutcome.TruncatedAtMaxTokens(partial, response.Usage, response)

        | _ ->
            let forcedToolOpt = negotiated |> Option.bind _.ForcedToolName
            let appliedOpt = negotiated |> Option.bind _.AppliedConstraint

            match forcedToolOpt, appliedOpt with
            | Some toolName, _ ->
                let matchingTool =
                    response.Content
                    |> List.tryPick (function
                        | ContentBlock.ToolUse(_, name, inputDoc) when name = toolName -> Some inputDoc
                        | _ -> None)
                    |> Option.orElseWith (fun () ->
                        response.Content
                        |> List.tryPick (function
                            | ContentBlock.ToolUse(_, _, inputDoc) -> Some inputDoc
                            | _ -> None))

                match matchingTool with
                | Some inputDoc ->
                    let rawOpt = JDoc.tryWrite inputDoc |> Result.toOption
                    runDecoder decoder rawOpt inputDoc response
                | None ->
                    StructuredCallOutcome.DecodeFailed(
                        sprintf "Expected forced tool_use block '%s', but assistant response contained none." toolName,
                        None,
                        response
                    )

            | None, Some(OutputConstraint.StructuralTag(beginTag, endTag, _)) ->
                let rawText = collectVisibleText response.Content
                let startIdx = rawText.IndexOf(beginTag, StringComparison.Ordinal)

                if startIdx < 0 then
                    StructuredCallOutcome.DecodeFailed(
                        sprintf "Constrained output did not contain opening structural tag '%s'." beginTag,
                        Some rawText,
                        response
                    )
                else
                    let contentStart = startIdx + beginTag.Length
                    let endIdx = rawText.IndexOf(endTag, contentStart, StringComparison.Ordinal)

                    if endIdx < 0 then
                        StructuredCallOutcome.DecodeFailed(
                            sprintf "Constrained output did not contain closing structural tag '%s'." endTag,
                            Some rawText,
                            response
                        )
                    else
                        let innerJson = rawText.Substring(contentStart, endIdx - contentStart)

                        match JDoc.read Codec.defaultLimits innerJson with
                        | Error parseErr ->
                            StructuredCallOutcome.DecodeFailed(DecodeError.render parseErr, Some innerJson, response)
                        | Ok payloadDoc -> runDecoder decoder (Some innerJson) payloadDoc response

            | _ ->
                let rawText = collectVisibleText response.Content

                if String.IsNullOrWhiteSpace rawText then
                    let anyTool =
                        response.Content
                        |> List.tryPick (function
                            | ContentBlock.ToolUse(_, _, inputDoc) -> Some inputDoc
                            | _ -> None)

                    match anyTool with
                    | Some inputDoc ->
                        let rawOpt = JDoc.tryWrite inputDoc |> Result.toOption
                        runDecoder decoder rawOpt inputDoc response
                    | None ->
                        StructuredCallOutcome.DecodeFailed(
                            "Assistant response contained no JSON text or structured tool payload.",
                            None,
                            response
                        )
                else
                    match JDoc.read Codec.defaultLimits rawText with
                    | Error parseErr ->
                        StructuredCallOutcome.DecodeFailed(DecodeError.render parseErr, Some rawText, response)
                    | Ok payloadDoc -> runDecoder decoder (Some rawText) payloadDoc response

    /// Decode a completed `CallResponse` through a `JVal` domain decoder (such as `Fuaran.Core.Idl.Decode`).
    let decodeJValResponse
        (decodeJVal: JVal -> Result<'T, string>)
        (negotiated: NegotiatedConstraint option)
        (response: CallResponse)
        : StructuredCallOutcome<'T> =
        let jdocDecoder: JDocDecoder<'T> =
            fun doc ->
                let cleaned = stripNullObjectMembers doc

                match JDoc.toJVal cleaned with
                | Error err -> Error err
                | Ok jv ->
                    match decodeJVal jv with
                    | Ok v -> Ok v
                    | Error msg -> Error(DecodeError.make DecodeCode.NotAdmitted "a valid domain value" msg)

        decodeResponse jdocDecoder negotiated response

    let private concatRev (revChunks: string list) : string =
        revChunks |> List.rev |> String.concat ""

    let private rawStreamPartial (state: StructuredStreamState) : string =
        let txt = concatRev state.RawTextChunksRev

        if txt <> "" then txt else concatRev state.RawToolChunksRev

    let private partialResponseOfState (model: string option) (stopReason: StopReason) (state: StructuredStreamState) = {
        Model = model
        Content = StreamAccumulator.partialBlocks state.Core
        StopReason = stopReason
        Usage = state.Usage
        ModelOutcome = None
    }

    /// Finalize an accumulated `StructuredStreamState` through `decoder` without throwing or repairing truncated JSON.
    let finalizeStream
        (decoder: JDocDecoder<'T>)
        (negotiated: NegotiatedConstraint option)
        (model: string option)
        (state: StructuredStreamState)
        : StructuredCallOutcome<'T> =
        match state.StreamError with
        | Some err -> StructuredCallOutcome.TransportOrCapabilityError(StructuredError.ProviderCallFailed err)
        | None ->
            match state.StopReason with
            | Some StopReason.ContentFilter ->
                let partialResp = partialResponseOfState model StopReason.ContentFilter state
                let txt = concatRev state.RawTextChunksRev
                let msgOpt = if String.IsNullOrWhiteSpace txt then None else Some txt
                StructuredCallOutcome.ProviderRefusal(StopReason.ContentFilter, msgOpt, partialResp)

            | Some StopReason.MaxTokens ->
                let partialResp = partialResponseOfState model StopReason.MaxTokens state
                let rawPartial = rawStreamPartial state
                StructuredCallOutcome.TruncatedAtMaxTokens(rawPartial, state.Usage, partialResp)

            | _ ->
                match StreamAccumulator.toResponse model None state.Core with
                | Ok response -> decodeResponse decoder negotiated response
                | Error(ProviderError.MalformedResponse detail) ->
                    let reason = Option.defaultValue StopReason.EndTurn state.StopReason
                    let partialResp = partialResponseOfState model reason state
                    let raw = rawStreamPartial state
                    let rawOpt = if raw = "" then None else Some raw
                    StructuredCallOutcome.DecodeFailed(detail, rawOpt, partialResp)
                | Error err -> StructuredCallOutcome.TransportOrCapabilityError(StructuredError.ProviderCallFailed err)

    /// Finalize an accumulated `StructuredStreamState` through a `JVal` domain decoder.
    let finalizeJValStream
        (decodeJVal: JVal -> Result<'T, string>)
        (negotiated: NegotiatedConstraint option)
        (model: string option)
        (state: StructuredStreamState)
        : StructuredCallOutcome<'T> =
        let jdocDecoder: JDocDecoder<'T> =
            fun doc ->
                let cleaned = stripNullObjectMembers doc

                match JDoc.toJVal cleaned with
                | Error err -> Error err
                | Ok jv ->
                    match decodeJVal jv with
                    | Ok v -> Ok v
                    | Error msg -> Error(DecodeError.make DecodeCode.NotAdmitted "a valid domain value" msg)

        finalizeStream jdocDecoder negotiated model state
