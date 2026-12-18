// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

namespace Fuaran.AI

open System
open Fuaran.Core

/// How a reasoning-token count was obtained from the provider response.
[<RequireQualifiedAccess>]
type ReasoningSplitSource =
    /// Reported natively as a dedicated counter by the provider API.
    | Native
    /// Derived by subtracting visible output from counted tokens.
    | Derived
    /// Read from a vendor usage-details sub-object where reasoning is a subset of output tokens.
    | ProviderDetail
    /// Unrecognised provenance token preserved verbatim.
    | Unknown of source: string

/// Companion operations for `ReasoningSplitSource`.
[<RequireQualifiedAccess>]
module ReasoningSplitSource =

    /// Canonical wire string of `source`.
    let toWire (source: ReasoningSplitSource) : string =
        match source with
        | ReasoningSplitSource.Native -> "native"
        | ReasoningSplitSource.Derived -> "derived"
        | ReasoningSplitSource.ProviderDetail -> "provider_detail"
        | ReasoningSplitSource.Unknown other -> other

    /// Parse a wire string (accepting `"sdk"` as a legacy alias of `ProviderDetail`).
    let ofWire (token: string) : ReasoningSplitSource =
        match token with
        | "native" -> ReasoningSplitSource.Native
        | "derived" -> ReasoningSplitSource.Derived
        | "provider_detail"
        | "sdk" -> ReasoningSplitSource.ProviderDetail
        | other -> ReasoningSplitSource.Unknown other

/// Unified five-counter token accounting for a single provider invocation.
/// Optional fields distinguish an unreported counter (`None`) from a reported zero (`Some 0`).
type Usage = {
    /// Non-cached input tokens billed at the base input rate.
    InputTokens: int
    /// Total output tokens generated (including any billed reasoning tokens).
    OutputTokens: int
    /// Input tokens served from a prompt cache hit, when reported.
    CacheReadTokens: int option
    /// Input tokens written into a prompt cache entry, when reported.
    CacheCreationTokens: int option
    /// Portion of `OutputTokens` spent on internal reasoning, when reported.
    ReasoningTokens: int option
    /// Provenance of `ReasoningTokens`, when a reasoning split is present.
    ReasoningSource: ReasoningSplitSource option
}

/// Companion operations for `Usage`.
[<RequireQualifiedAccess>]
module Usage =

    /// Usage with base `inputTokens` and `outputTokens` only and all optional counters unreported (`None`).
    let create (inputTokens: int) (outputTokens: int) : Usage = {
        InputTokens = inputTokens
        OutputTokens = outputTokens
        CacheReadTokens = None
        CacheCreationTokens = None
        ReasoningTokens = None
        ReasoningSource = None
    }

    /// Attach prompt-cache read and creation token counts.
    let withCache (cacheRead: int option) (cacheCreation: int option) (usage: Usage) : Usage = {
        usage with
            CacheReadTokens = cacheRead
            CacheCreationTokens = cacheCreation
    }

    /// Attach reasoning token count and its split source.
    let withReasoning (source: ReasoningSplitSource) (reasoningTokens: int) (usage: Usage) : Usage = {
        usage with
            ReasoningTokens = Some reasoningTokens
            ReasoningSource = Some source
    }

    /// Total prompt tokens processed across uncached, cache-read, and cache-creation buckets.
    let totalInputTokens (usage: Usage) : int =
        usage.InputTokens
        + Option.defaultValue 0 usage.CacheReadTokens
        + Option.defaultValue 0 usage.CacheCreationTokens

    /// Visible non-reasoning output tokens (`max 0 (OutputTokens - ReasoningTokens)`).
    let visibleOutputTokens (usage: Usage) : int =
        match usage.ReasoningTokens with
        | Some r -> max 0 (usage.OutputTokens - r)
        | None -> usage.OutputTokens

/// Normalised reason why a model ended a turn, with lossless `Unknown` preservation for new vendor tokens.
[<RequireQualifiedAccess>]
type StopReason =
    /// Model completed its reply naturally (`"end_turn"`).
    | EndTurn
    /// Model emitted one or more tool calls (`"tool_use"`).
    | ToolUse
    /// Model hit the output token ceiling (`"max_tokens"`).
    | MaxTokens
    /// Model matched a caller-supplied stop sequence (`"stop_sequence"`).
    | StopSequence
    /// Generation halted by a provider safety or policy filter (`"content_filter"`).
    | ContentFilter
    /// Long-running turn paused by the provider for continuation (`"pause_turn"`).
    | PauseTurn
    /// Unrecognised vendor stop token preserved verbatim.
    | Unknown of reason: string

/// Companion operations for `StopReason`.
[<RequireQualifiedAccess>]
module StopReason =

    /// Canonical wire string of `reason`.
    let toWire (reason: StopReason) : string =
        match reason with
        | StopReason.EndTurn -> "end_turn"
        | StopReason.ToolUse -> "tool_use"
        | StopReason.MaxTokens -> "max_tokens"
        | StopReason.StopSequence -> "stop_sequence"
        | StopReason.ContentFilter -> "content_filter"
        | StopReason.PauseTurn -> "pause_turn"
        | StopReason.Unknown other -> other

    /// Parse a canonical wire string into `StopReason`.
    let ofWire (token: string) : StopReason =
        match token with
        | "end_turn" -> StopReason.EndTurn
        | "tool_use" -> StopReason.ToolUse
        | "max_tokens" -> StopReason.MaxTokens
        | "stop_sequence" -> StopReason.StopSequence
        | "content_filter" -> StopReason.ContentFilter
        | "pause_turn" -> StopReason.PauseTurn
        | other -> StopReason.Unknown other

/// Server-advised back-off duration extracted from `Retry-After` headers or structured rate-limit payloads.
type RetryAfter = {
    /// Non-negative delay in milliseconds.
    DelayMs: int64
}

/// Companion operations for `RetryAfter`.
[<RequireQualifiedAccess>]
module RetryAfter =

    /// Build a `RetryAfter` from milliseconds (clamped to `0L` minimum).
    let ofMilliseconds (ms: int64) : RetryAfter = { DelayMs = max 0L ms }

    /// Build a `RetryAfter` from whole seconds (clamped to `0` minimum).
    let ofSeconds (seconds: int) : RetryAfter = {
        DelayMs = max 0L (int64 seconds * 1000L)
    }

    /// Convert to `System.TimeSpan`.
    let toTimeSpan (retryAfter: RetryAfter) : TimeSpan =
        TimeSpan.FromMilliseconds(float retryAfter.DelayMs)

/// Unified provider failure taxonomy joining transport, HTTP status, streaming, capability, and schema errors.
[<RequireQualifiedAccess>]
type ProviderError =
    /// Missing credentials, invalid endpoint URL, or invalid local call configuration.
    | Configuration of message: string
    /// HTTP 401 or 403 authentication or permission refusal.
    | Authentication of statusCode: int option * message: string
    /// HTTP 429 rate-limit or quota refusal with optional `RetryAfter` delay.
    | RateLimited of statusCode: int option * retryAfter: RetryAfter option * message: string
    /// HTTP 5xx or 529 overloaded server failure with optional `RetryAfter` delay.
    | TransientServer of statusCode: int * retryAfter: RetryAfter option * message: string
    /// Network, DNS, TLS, or socket timeout failure prior to an HTTP response.
    | TransientNetwork of message: string
    /// Non-retryable HTTP 4xx request refusal (excluding 401, 403, and 429).
    | PermanentClient of statusCode: int * message: string
    /// Response body was not valid JSON or violated the expected vendor wire schema.
    | MalformedResponse of detail: string
    /// Stream failed after emitting partial blocks, making automatic replay unsafe.
    | StreamAborted of partialBlocks: ContentBlock list * detail: string
    /// Transport retry loop exhausted its attempt budget; carries the final failure.
    | RetriesExhausted of attempts: int * lastError: ProviderError
    /// Requested modality or option is unsupported by the target model's static capabilities.
    | UnsupportedCapability of capability: string * detail: string
    /// Structured-output JSON Schema or grammar constraint uses a construct rejected by the provider.
    | SchemaUnsupported of feature: string * detail: string
    /// Unrecognised vendor error envelope preserved losslessly.
    | Unknown of raw: JDoc

/// Companion operations for `ProviderError`.
[<RequireQualifiedAccess>]
module ProviderError =

    /// True when a single failed attempt is eligible for automatic transport retry.
    let isRetryable (error: ProviderError) : bool =
        match error with
        | ProviderError.RateLimited _
        | ProviderError.TransientServer _
        | ProviderError.TransientNetwork _ -> true
        | ProviderError.Configuration _
        | ProviderError.Authentication _
        | ProviderError.PermanentClient _
        | ProviderError.MalformedResponse _
        | ProviderError.StreamAborted _
        | ProviderError.RetriesExhausted _
        | ProviderError.UnsupportedCapability _
        | ProviderError.SchemaUnsupported _
        | ProviderError.Unknown _ -> false

    /// Extract the `RetryAfter` hint when carried by the error (or by `RetriesExhausted`'s last error).
    let rec retryAfter (error: ProviderError) : RetryAfter option =
        match error with
        | ProviderError.RateLimited(_, hint, _)
        | ProviderError.TransientServer(_, hint, _) -> hint
        | ProviderError.RetriesExhausted(_, inner) -> retryAfter inner
        | ProviderError.Configuration _
        | ProviderError.Authentication _
        | ProviderError.TransientNetwork _
        | ProviderError.PermanentClient _
        | ProviderError.MalformedResponse _
        | ProviderError.StreamAborted _
        | ProviderError.UnsupportedCapability _
        | ProviderError.SchemaUnsupported _
        | ProviderError.Unknown _ -> None

    /// Human-readable diagnostic summary of `error`.
    let rec toMessage (error: ProviderError) : string =
        match error with
        | ProviderError.Configuration msg -> sprintf "Configuration error: %s" msg
        | ProviderError.Authentication(Some code, msg) -> sprintf "Authentication failed (HTTP %d): %s" code msg
        | ProviderError.Authentication(None, msg) -> sprintf "Authentication failed: %s" msg
        | ProviderError.RateLimited(codeOpt, hintOpt, msg) ->
            let statusPart =
                match codeOpt with
                | Some c -> sprintf " (HTTP %d)" c
                | None -> ""

            let retryPart =
                match hintOpt with
                | Some r -> sprintf " [retry-after %dms]" r.DelayMs
                | None -> ""

            sprintf "Rate limited%s%s: %s" statusPart retryPart msg
        | ProviderError.TransientServer(code, hintOpt, msg) ->
            let retryPart =
                match hintOpt with
                | Some r -> sprintf " [retry-after %dms]" r.DelayMs
                | None -> ""

            sprintf "Transient server error (HTTP %d)%s: %s" code retryPart msg
        | ProviderError.TransientNetwork msg -> sprintf "Transient network error: %s" msg
        | ProviderError.PermanentClient(code, msg) -> sprintf "Permanent client error (HTTP %d): %s" code msg
        | ProviderError.MalformedResponse detail -> sprintf "Malformed provider response: %s" detail
        | ProviderError.StreamAborted(_, detail) -> sprintf "Stream aborted mid-response: %s" detail
        | ProviderError.RetriesExhausted(attempts, last) ->
            sprintf "Retries exhausted after %d attempt(s); last error: %s" attempts (toMessage last)
        | ProviderError.UnsupportedCapability(cap, detail) -> sprintf "Unsupported capability '%s': %s" cap detail
        | ProviderError.SchemaUnsupported(feat, detail) -> sprintf "Unsupported schema feature '%s': %s" feat detail
        | ProviderError.Unknown raw -> sprintf "Unknown provider error (%s)" (JDoc.kindName raw)
