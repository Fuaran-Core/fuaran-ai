// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

namespace Fuaran.AI

open System
open Fuaran.Core

/// Vendor family of a model provider.
[<RequireQualifiedAccess>]
type ProviderFamily =
    | Anthropic
    | OpenAI
    | Google
    | OpenAICompatible of providerId: string
    | Unknown of raw: JDoc

/// Wire protocol surface spoken by a model endpoint.
[<RequireQualifiedAccess>]
type ApiSurface =
    | AnthropicMessages
    | OpenAIChatCompletions
    | OpenAIResponses
    | GeminiGenerateContent
    | OpenAIEmbeddings
    | GeminiEmbeddings
    | Unknown of raw: JDoc

/// Content or protocol modality supported by a model on input or output.
[<RequireQualifiedAccess>]
type Modality =
    | Text
    | Image
    | Audio
    | Video
    | Document
    | Tool
    | Thinking
    | Embedding
    | Unknown of modality: string

/// Companion operations for `Modality`.
[<RequireQualifiedAccess>]
module Modality =

    let toWire (modality: Modality) : string =
        match modality with
        | Modality.Text -> "text"
        | Modality.Image -> "image"
        | Modality.Audio -> "audio"
        | Modality.Video -> "video"
        | Modality.Document -> "document"
        | Modality.Tool -> "tool"
        | Modality.Thinking -> "thinking"
        | Modality.Embedding -> "embedding"
        | Modality.Unknown other -> other

    let ofWire (token: string) : Modality =
        match token with
        | "text" -> Modality.Text
        | "image" -> Modality.Image
        | "audio" -> Modality.Audio
        | "video" -> Modality.Video
        | "document" -> Modality.Document
        | "tool" -> Modality.Tool
        | "thinking" -> Modality.Thinking
        | "embedding" -> Modality.Embedding
        | other -> Modality.Unknown other

/// Level of native constrained-decoding / structured-output support documented by a vendor for a model.
[<RequireQualifiedAccess>]
type StructuredOutputSupport =
    | Unsupported
    | JsonModeOnly
    | StrictJsonSchema
    | GrammarAndJsonSchema
    | Unknown of raw: JDoc

/// Constrained-decoding grammar or bounded-depth schema capability supported by a model surface.
[<RequireQualifiedAccess>]
type GrammarSupport =
    /// Native constrained JSON Schema decoding up to bounded structural recursion depth `maxDepth`.
    | StrictJsonSchema of maxDepth: int
    /// Structured output enforced exclusively through forced tool or function-call parameter schemas.
    | ToolSchemaOnly
    /// `llama.cpp` GBNF context-free grammar token masking (`"grammar"` field).
    | GbnfGrammar
    /// `vLLM` and `SGLang` XGrammar EBNF token masking (`"guided_grammar"` field).
    | XGrammar
    /// `vLLM`, `SGLang`, and OpenAI Responses LLGuidance `TopLevelGrammar` Lark-JSON token masking.
    | LlGuidance
    /// Unrecognised vendor grammar capability descriptor preserved verbatim.
    | Unknown of raw: JDoc

/// Static, publicly documented vendor capability facts for a single model surface.
/// Contains strictly static vendor specifications only — never routing policy, failure rates, or prompt templates.
type ModelCapabilities = {
    Provider: ProviderFamily
    ModelId: string
    ApiSurface: ApiSurface
    ContextWindowTokens: int
    MaxOutputTokens: int
    InputModalities: Modality list
    OutputModalities: Modality list
    SupportsStreaming: bool
    SupportsToolUse: bool
    SupportsParallelToolCalls: bool
    SupportsPromptCaching: bool
    SupportsThinking: bool
    SupportsEffort: bool
    StructuredOutput: StructuredOutputSupport
    GrammarSupport: GrammarSupport list
}

/// Static catalogue of publicly documented model specifications and prefix-based family helpers.
[<RequireQualifiedAccess>]
module ModelCatalogue =

    let private normaliseId (modelId: string) : string =
        let trimmed =
            if isNull modelId then
                ""
            else
                modelId.Trim().ToLowerInvariant()

        if trimmed.StartsWith "models/" then
            trimmed.Substring 7
        else
            trimmed

    /// Infer the vendor family from a model identifier prefix (`claude*`, `gemini*` / `gemma*`, or OpenAI/compatible).
    let familyOfModelId (modelId: string) : ProviderFamily =
        let n = normaliseId modelId

        if String.IsNullOrEmpty n then
            ProviderFamily.Unknown(DStr "")
        elif n.StartsWith "claude" then
            ProviderFamily.Anthropic
        elif n.StartsWith "gemini" || n.StartsWith "gemma" then
            ProviderFamily.Google
        elif
            n.StartsWith "gpt-"
            || n.StartsWith "o1"
            || n.StartsWith "o3"
            || n.StartsWith "o4"
            || n.StartsWith "text-embedding-"
        then
            ProviderFamily.OpenAI
        else
            ProviderFamily.OpenAICompatible "compatible"

    /// Static entries compiled strictly from public vendor documentation.
    let known: ModelCapabilities list = [
        {
            Provider = ProviderFamily.Anthropic
            ModelId = "claude-opus-4-6"
            ApiSurface = ApiSurface.AnthropicMessages
            ContextWindowTokens = 200_000
            MaxOutputTokens = 32_000
            InputModalities = [ Modality.Text; Modality.Image; Modality.Document; Modality.Tool ]
            OutputModalities = [ Modality.Text; Modality.Tool; Modality.Thinking ]
            SupportsStreaming = true
            SupportsToolUse = true
            SupportsParallelToolCalls = true
            SupportsPromptCaching = true
            SupportsThinking = true
            SupportsEffort = true
            StructuredOutput = StructuredOutputSupport.StrictJsonSchema
            GrammarSupport = [ GrammarSupport.StrictJsonSchema 24; GrammarSupport.ToolSchemaOnly ]
        }
        {
            Provider = ProviderFamily.Anthropic
            ModelId = "claude-sonnet-4-6"
            ApiSurface = ApiSurface.AnthropicMessages
            ContextWindowTokens = 200_000
            MaxOutputTokens = 64_000
            InputModalities = [ Modality.Text; Modality.Image; Modality.Document; Modality.Tool ]
            OutputModalities = [ Modality.Text; Modality.Tool; Modality.Thinking ]
            SupportsStreaming = true
            SupportsToolUse = true
            SupportsParallelToolCalls = true
            SupportsPromptCaching = true
            SupportsThinking = true
            SupportsEffort = true
            StructuredOutput = StructuredOutputSupport.StrictJsonSchema
            GrammarSupport = [ GrammarSupport.StrictJsonSchema 24; GrammarSupport.ToolSchemaOnly ]
        }
        {
            Provider = ProviderFamily.Anthropic
            ModelId = "claude-haiku-4-5"
            ApiSurface = ApiSurface.AnthropicMessages
            ContextWindowTokens = 200_000
            MaxOutputTokens = 8_192
            InputModalities = [ Modality.Text; Modality.Image; Modality.Document; Modality.Tool ]
            OutputModalities = [ Modality.Text; Modality.Tool; Modality.Thinking ]
            SupportsStreaming = true
            SupportsToolUse = true
            SupportsParallelToolCalls = true
            SupportsPromptCaching = true
            SupportsThinking = true
            SupportsEffort = false
            StructuredOutput = StructuredOutputSupport.StrictJsonSchema
            GrammarSupport = [ GrammarSupport.StrictJsonSchema 24; GrammarSupport.ToolSchemaOnly ]
        }
        {
            Provider = ProviderFamily.OpenAI
            ModelId = "gpt-4o"
            ApiSurface = ApiSurface.OpenAIChatCompletions
            ContextWindowTokens = 128_000
            MaxOutputTokens = 16_384
            InputModalities = [ Modality.Text; Modality.Image; Modality.Audio; Modality.Tool ]
            OutputModalities = [ Modality.Text; Modality.Tool ]
            SupportsStreaming = true
            SupportsToolUse = true
            SupportsParallelToolCalls = true
            SupportsPromptCaching = true
            SupportsThinking = false
            SupportsEffort = false
            StructuredOutput = StructuredOutputSupport.StrictJsonSchema
            GrammarSupport = [ GrammarSupport.StrictJsonSchema 24; GrammarSupport.ToolSchemaOnly ]
        }
        {
            Provider = ProviderFamily.OpenAI
            ModelId = "gpt-4.1"
            ApiSurface = ApiSurface.OpenAIResponses
            ContextWindowTokens = 1_047_576
            MaxOutputTokens = 32_768
            InputModalities = [ Modality.Text; Modality.Image; Modality.Tool ]
            OutputModalities = [ Modality.Text; Modality.Tool ]
            SupportsStreaming = true
            SupportsToolUse = true
            SupportsParallelToolCalls = true
            SupportsPromptCaching = true
            SupportsThinking = false
            SupportsEffort = false
            StructuredOutput = StructuredOutputSupport.GrammarAndJsonSchema
            GrammarSupport = [
                GrammarSupport.StrictJsonSchema 24
                GrammarSupport.LlGuidance
                GrammarSupport.ToolSchemaOnly
            ]
        }
        {
            Provider = ProviderFamily.OpenAI
            ModelId = "o3"
            ApiSurface = ApiSurface.OpenAIResponses
            ContextWindowTokens = 200_000
            MaxOutputTokens = 100_000
            InputModalities = [ Modality.Text; Modality.Image; Modality.Tool ]
            OutputModalities = [ Modality.Text; Modality.Tool; Modality.Thinking ]
            SupportsStreaming = true
            SupportsToolUse = true
            SupportsParallelToolCalls = true
            SupportsPromptCaching = true
            SupportsThinking = true
            SupportsEffort = true
            StructuredOutput = StructuredOutputSupport.StrictJsonSchema
            GrammarSupport = [ GrammarSupport.StrictJsonSchema 24; GrammarSupport.ToolSchemaOnly ]
        }
        {
            Provider = ProviderFamily.OpenAI
            ModelId = "o4-mini"
            ApiSurface = ApiSurface.OpenAIResponses
            ContextWindowTokens = 200_000
            MaxOutputTokens = 100_000
            InputModalities = [ Modality.Text; Modality.Image; Modality.Tool ]
            OutputModalities = [ Modality.Text; Modality.Tool; Modality.Thinking ]
            SupportsStreaming = true
            SupportsToolUse = true
            SupportsParallelToolCalls = true
            SupportsPromptCaching = true
            SupportsThinking = true
            SupportsEffort = true
            StructuredOutput = StructuredOutputSupport.StrictJsonSchema
            GrammarSupport = [ GrammarSupport.StrictJsonSchema 24; GrammarSupport.ToolSchemaOnly ]
        }
        {
            Provider = ProviderFamily.OpenAI
            ModelId = "text-embedding-3-small"
            ApiSurface = ApiSurface.OpenAIEmbeddings
            ContextWindowTokens = 8_191
            MaxOutputTokens = 1_536
            InputModalities = [ Modality.Text ]
            OutputModalities = [ Modality.Embedding ]
            SupportsStreaming = false
            SupportsToolUse = false
            SupportsParallelToolCalls = false
            SupportsPromptCaching = false
            SupportsThinking = false
            SupportsEffort = false
            StructuredOutput = StructuredOutputSupport.Unsupported
            GrammarSupport = []
        }
        {
            Provider = ProviderFamily.OpenAI
            ModelId = "text-embedding-3-large"
            ApiSurface = ApiSurface.OpenAIEmbeddings
            ContextWindowTokens = 8_191
            MaxOutputTokens = 3_072
            InputModalities = [ Modality.Text ]
            OutputModalities = [ Modality.Embedding ]
            SupportsStreaming = false
            SupportsToolUse = false
            SupportsParallelToolCalls = false
            SupportsPromptCaching = false
            SupportsThinking = false
            SupportsEffort = false
            StructuredOutput = StructuredOutputSupport.Unsupported
            GrammarSupport = []
        }
        {
            Provider = ProviderFamily.Google
            ModelId = "gemini-2.5-pro"
            ApiSurface = ApiSurface.GeminiGenerateContent
            ContextWindowTokens = 1_048_576
            MaxOutputTokens = 65_536
            InputModalities = [
                Modality.Text
                Modality.Image
                Modality.Audio
                Modality.Video
                Modality.Document
                Modality.Tool
            ]
            OutputModalities = [ Modality.Text; Modality.Tool; Modality.Thinking ]
            SupportsStreaming = true
            SupportsToolUse = true
            SupportsParallelToolCalls = true
            SupportsPromptCaching = true
            SupportsThinking = true
            SupportsEffort = true
            StructuredOutput = StructuredOutputSupport.StrictJsonSchema
            GrammarSupport = [ GrammarSupport.StrictJsonSchema 24; GrammarSupport.ToolSchemaOnly ]
        }
        {
            Provider = ProviderFamily.Google
            ModelId = "gemini-2.5-flash"
            ApiSurface = ApiSurface.GeminiGenerateContent
            ContextWindowTokens = 1_048_576
            MaxOutputTokens = 65_536
            InputModalities = [
                Modality.Text
                Modality.Image
                Modality.Audio
                Modality.Video
                Modality.Document
                Modality.Tool
            ]
            OutputModalities = [ Modality.Text; Modality.Tool; Modality.Thinking ]
            SupportsStreaming = true
            SupportsToolUse = true
            SupportsParallelToolCalls = true
            SupportsPromptCaching = true
            SupportsThinking = true
            SupportsEffort = true
            StructuredOutput = StructuredOutputSupport.StrictJsonSchema
            GrammarSupport = [ GrammarSupport.StrictJsonSchema 24; GrammarSupport.ToolSchemaOnly ]
        }
        {
            Provider = ProviderFamily.Google
            ModelId = "gemini-embedding-001"
            ApiSurface = ApiSurface.GeminiEmbeddings
            ContextWindowTokens = 2_048
            MaxOutputTokens = 3_072
            InputModalities = [ Modality.Text ]
            OutputModalities = [ Modality.Embedding ]
            SupportsStreaming = false
            SupportsToolUse = false
            SupportsParallelToolCalls = false
            SupportsPromptCaching = false
            SupportsThinking = false
            SupportsEffort = false
            StructuredOutput = StructuredOutputSupport.Unsupported
            GrammarSupport = []
        }
    ]

    /// Static capability profile for a self-hosted `llama.cpp` (`llama-server`) OpenAI-compatible endpoint.
    let llamaCpp (modelId: string) (contextWindowTokens: int) (maxOutputTokens: int) : ModelCapabilities = {
        Provider = ProviderFamily.OpenAICompatible "llama.cpp"
        ModelId = modelId
        ApiSurface = ApiSurface.OpenAIChatCompletions
        ContextWindowTokens = contextWindowTokens
        MaxOutputTokens = maxOutputTokens
        InputModalities = [ Modality.Text; Modality.Tool ]
        OutputModalities = [ Modality.Text; Modality.Tool ]
        SupportsStreaming = true
        SupportsToolUse = true
        SupportsParallelToolCalls = false
        SupportsPromptCaching = false
        SupportsThinking = false
        SupportsEffort = false
        StructuredOutput = StructuredOutputSupport.GrammarAndJsonSchema
        GrammarSupport = [ GrammarSupport.GbnfGrammar; GrammarSupport.StrictJsonSchema 24 ]
    }

    /// Static capability profile for a self-hosted `vLLM` OpenAI-compatible endpoint supporting XGrammar and LLGuidance.
    let vllm (modelId: string) (contextWindowTokens: int) (maxOutputTokens: int) : ModelCapabilities = {
        Provider = ProviderFamily.OpenAICompatible "vllm"
        ModelId = modelId
        ApiSurface = ApiSurface.OpenAIChatCompletions
        ContextWindowTokens = contextWindowTokens
        MaxOutputTokens = maxOutputTokens
        InputModalities = [ Modality.Text; Modality.Tool ]
        OutputModalities = [ Modality.Text; Modality.Tool ]
        SupportsStreaming = true
        SupportsToolUse = true
        SupportsParallelToolCalls = true
        SupportsPromptCaching = false
        SupportsThinking = false
        SupportsEffort = false
        StructuredOutput = StructuredOutputSupport.GrammarAndJsonSchema
        GrammarSupport = [
            GrammarSupport.XGrammar
            GrammarSupport.LlGuidance
            GrammarSupport.StrictJsonSchema 24
            GrammarSupport.ToolSchemaOnly
        ]
    }

    /// Static capability profile for a self-hosted `SGLang` OpenAI-compatible endpoint supporting XGrammar and LLGuidance.
    let sglang (modelId: string) (contextWindowTokens: int) (maxOutputTokens: int) : ModelCapabilities = {
        Provider = ProviderFamily.OpenAICompatible "sglang"
        ModelId = modelId
        ApiSurface = ApiSurface.OpenAIChatCompletions
        ContextWindowTokens = contextWindowTokens
        MaxOutputTokens = maxOutputTokens
        InputModalities = [ Modality.Text; Modality.Tool ]
        OutputModalities = [ Modality.Text; Modality.Tool ]
        SupportsStreaming = true
        SupportsToolUse = true
        SupportsParallelToolCalls = true
        SupportsPromptCaching = false
        SupportsThinking = false
        SupportsEffort = false
        StructuredOutput = StructuredOutputSupport.GrammarAndJsonSchema
        GrammarSupport = [
            GrammarSupport.XGrammar
            GrammarSupport.LlGuidance
            GrammarSupport.StrictJsonSchema 24
            GrammarSupport.ToolSchemaOnly
        ]
    }

    /// Look up a model's static capabilities by identifier (normalising any leading `"models/"` prefix).
    let tryFind (modelId: string) : ModelCapabilities option =
        let target = normaliseId modelId
        known |> List.tryFind (fun entry -> normaliseId entry.ModelId = target)

    /// Look up a model's static capabilities for a specific `ApiSurface`.
    let tryFindOnSurface (surface: ApiSurface) (modelId: string) : ModelCapabilities option =
        let target = normaliseId modelId

        known
        |> List.tryFind (fun entry -> entry.ApiSurface = surface && normaliseId entry.ModelId = target)
