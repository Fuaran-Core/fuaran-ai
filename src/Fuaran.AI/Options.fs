// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

namespace Fuaran.AI

open Fuaran.Core

/// Reasoning effort hint passed to models supporting effort dials.
[<RequireQualifiedAccess>]
type EffortLevel =
    | Low
    | Medium
    | High
    | Max
    | Unknown of level: string

/// Companion operations for `EffortLevel`.
[<RequireQualifiedAccess>]
module EffortLevel =

    let toWire (effort: EffortLevel) : string =
        match effort with
        | EffortLevel.Low -> "low"
        | EffortLevel.Medium -> "medium"
        | EffortLevel.High -> "high"
        | EffortLevel.Max -> "max"
        | EffortLevel.Unknown other -> other

    let ofWire (token: string) : EffortLevel =
        match token with
        | "low" -> EffortLevel.Low
        | "medium" -> EffortLevel.Medium
        | "high" -> EffortLevel.High
        | "max" -> EffortLevel.Max
        | other -> EffortLevel.Unknown other

/// Configuration for extended thinking / reasoning blocks on a model call.
[<RequireQualifiedAccess>]
type ThinkingMode =
    /// Explicitly disable extended thinking for this call.
    | Disabled
    /// Vendor-managed adaptive thinking budget.
    | Adaptive
    /// Explicit maximum thinking token budget.
    | Budgeted of budgetTokens: int
    /// Unrecognised vendor thinking configuration preserved verbatim.
    | Unknown of raw: JDoc

/// Cache isolation and sharing semantics for a prompt-cache breakpoint.
[<RequireQualifiedAccess>]
type CacheScope =
    /// Role-invariant static prefix (such as tool definitions and base system instructions) shared across all callers.
    | Shared
    /// Role- or grant-projected prefix keyed by its rendered content digest so callers with identical projections share the cache without cross-role leakage.
    | RoleProjected of projectionDigest: string
    /// Conversation-turn prefix breakpoint within an active session.
    | EphemeralTurn
    /// Unrecognised vendor cache scope descriptor preserved verbatim.
    | Unknown of raw: JDoc

/// Position in a `CallRequest` where a prompt-cache breakpoint attaches.
[<RequireQualifiedAccess>]
type CacheTarget =
    /// End of the request's `Tools` declaration list.
    | Tools
    /// Specific block index within `CallRequest.System`.
    | SystemBlock of index: int
    /// Specific content block `(messageIndex, blockIndex)` within `CallRequest.Messages`.
    | MessageBlock of messageIndex: int * blockIndex: int
    /// Unrecognised vendor cache target preserved verbatim.
    | Unknown of raw: JDoc

/// Prompt-cache breakpoint instruction attached to a `CallRequest`.
type CacheHint = {
    Target: CacheTarget
    Scope: CacheScope
    /// Optional cache time-to-live hint in seconds when the vendor supports explicit TTL tiers.
    TtlSeconds: int option
}

/// How the model should choose among declared tools on a turn.
[<RequireQualifiedAccess>]
type ToolChoice =
    /// Model decides freely whether to call tools or reply with text.
    | Auto
    /// Model must call at least one declared tool.
    | Any
    /// Model is forbidden from calling tools on this turn.
    | None
    /// Model must call the named tool.
    | Specific of toolName: string
    /// Unrecognised vendor tool-choice payload preserved verbatim.
    | Unknown of raw: JDoc

/// Structured-output or constrained-decoding grammar requirement for the model's assistant output.
[<RequireQualifiedAccess>]
type OutputConstraint =
    /// Require well-formed JSON object output without a specific schema.
    | JsonObject
    /// Require conformance to a named JSON Schema document (`strict = true` enables constrained decoding where supported).
    | JsonSchema of name: string * description: string option * schema: JDoc * strict: bool
    /// Require conformance to a bounded-depth strict JSON Schema (`1 <= maxDepth <= 24`).
    | StrictJsonSchema of schemaName: string * maxDepth: int * schema: JVal
    /// Require conformance to a formal grammar specification (for example `"ebnf"`, `"lark"`, or `"regex"`).
    | Grammar of syntax: string * definition: string
    /// Require conformance to a `llama.cpp` GBNF context-free grammar (`"grammar"` field on OpenAI-compatible endpoints).
    | GbnfGrammar of grammar: string
    /// Require conformance to a `vLLM` or `SGLang` XGrammar EBNF grammar (`"guided_grammar"` field on OpenAI-compatible endpoints).
    | XGrammar of grammar: string
    /// Require conformance to an LLGuidance `TopLevelGrammar` Lark-JSON grammar (`"guided_grammar"` or `"lark"` grammar field).
    | LlGuidance of grammar: string
    /// Require conformance to a `vLLM` or `SGLang` structural-tag wrapper carrying a bounded strict JSON Schema.
    | StructuralTag of beginTag: string * endTag: string * schema: JVal
    /// Unrecognised vendor response-format constraint preserved verbatim.
    | Unknown of raw: JDoc

/// Per-call configuration options accompanying a `CallRequest`.
type CallOptions = {
    /// Target model identifier override; `None` uses the client's configured default model.
    Model: string option
    /// Maximum output tokens to generate on this turn.
    MaxTokens: int option
    /// Sampling temperature, when supported by the target model.
    Temperature: float option
    /// Effort dial for reasoning-capable models.
    Effort: EffortLevel option
    /// Extended thinking mode or token budget.
    Thinking: ThinkingMode option
    /// Ordered prompt-cache hints (including shared and role-projected breakpoints).
    CacheHints: CacheHint list
    /// Tool-selection constraint for this turn.
    ToolChoice: ToolChoice option
    /// Structured-output JSON Schema or grammar constraint descriptor.
    ResponseSchema: OutputConstraint option
    /// Custom stop sequences that terminate generation when matched.
    StopSequences: string list
}

/// Companion builders for `CallOptions` (`with*` sets a field; `add*` appends an item).
[<RequireQualifiedAccess>]
module CallOptions =

    /// Default options with every optional knob unset and empty lists.
    let empty: CallOptions = {
        Model = Option.None
        MaxTokens = Option.None
        Temperature = Option.None
        Effort = Option.None
        Thinking = Option.None
        CacheHints = []
        ToolChoice = Option.None
        ResponseSchema = Option.None
        StopSequences = []
    }

    let withModel (model: string) (options: CallOptions) : CallOptions = { options with Model = Some model }

    let withMaxTokens (maxTokens: int) (options: CallOptions) : CallOptions = {
        options with
            MaxTokens = Some maxTokens
    }

    let withTemperature (temperature: float) (options: CallOptions) : CallOptions = {
        options with
            Temperature = Some temperature
    }

    let withEffort (effort: EffortLevel) (options: CallOptions) : CallOptions = { options with Effort = Some effort }

    let withThinking (thinking: ThinkingMode) (options: CallOptions) : CallOptions = {
        options with
            Thinking = Some thinking
    }

    let withCacheHints (hints: CacheHint list) (options: CallOptions) : CallOptions = {
        options with
            CacheHints = hints
    }

    let addCacheHint (hint: CacheHint) (options: CallOptions) : CallOptions = {
        options with
            CacheHints = options.CacheHints @ [ hint ]
    }

    let withToolChoice (choice: ToolChoice) (options: CallOptions) : CallOptions = {
        options with
            ToolChoice = Some choice
    }

    let withResponseSchema (schema: OutputConstraint) (options: CallOptions) : CallOptions = {
        options with
            ResponseSchema = Some schema
    }

    let withStopSequences (sequences: string list) (options: CallOptions) : CallOptions = {
        options with
            StopSequences = sequences
    }

    let addStopSequence (sequence: string) (options: CallOptions) : CallOptions = {
        options with
            StopSequences = options.StopSequences @ [ sequence ]
    }

/// Closed audit record of how a provider client resolved `CallOptions.Model` for one call.
[<RequireQualifiedAccess>]
type ModelOverrideOutcome =
    /// No per-call model override was requested; the client's configured model served.
    | ConfiguredModel of model: string
    /// Per-call model override was requested and served directly.
    | OverrideHonoured of model: string
    /// Requested override could not be served by the provider and fell back to `served`.
    | OverrideFellBack of requested: string * served: string * reason: string

/// Companion operations for `ModelOverrideOutcome`.
[<RequireQualifiedAccess>]
module ModelOverrideOutcome =

    /// Model identifier that actually served the call.
    let servedModel (outcome: ModelOverrideOutcome) : string =
        match outcome with
        | ModelOverrideOutcome.ConfiguredModel m
        | ModelOverrideOutcome.OverrideHonoured m -> m
        | ModelOverrideOutcome.OverrideFellBack(_, served, _) -> served

/// Provider-neutral model invocation request with block-structured system instructions and conversation history.
type CallRequest = {
    /// Ordered system instruction blocks (kept separate from `Messages` so static and role-projected prefixes cache cleanly).
    System: ContentBlock list
    /// Ordered conversation turns, oldest first.
    Messages: Message list
    /// Tool declarations exposed to the model for this turn.
    Tools: ToolDefinition list
    /// Per-call model, token, caching, tool-choice, and structured-output options.
    Options: CallOptions
}

/// Provider-neutral model invocation response for a single turn.
type CallResponse = {
    /// Model identifier reported by the provider response, when present.
    Model: string option
    /// Ordered content blocks emitted by the assistant on this turn.
    Content: ContentBlock list
    /// Normalised turn termination reason.
    StopReason: StopReason
    /// Token accounting for this turn, when reported by the provider.
    Usage: Usage option
    /// Audit record of per-call model override resolution, when evaluated by a client.
    ModelOutcome: ModelOverrideOutcome option
}
