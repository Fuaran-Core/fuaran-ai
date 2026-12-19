// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

namespace Fuaran.AI

open Fuaran.Core
open Fuaran.Core.Idl

/// Canonical `Fuaran.Core.Idl` contract vocabulary for `Fuaran.AI`, validated by `Declare.check` and projected to `spec/idl.json`.
[<RequireQualifiedAccess>]
module ContractIdl =

    /// Hosted codec descriptor representing a lossless `Fuaran.Core.JDoc` foreign JSON slot inside the IDL vocabulary.
    let jdocType: IdlType =
        THosted {
            FSharp = "Fuaran.Core.JDoc"
            Encode = "Fuaran.Core.JDoc.toJVal"
            Decode = "Fuaran.Core.JDoc.ofJVal"
            Wire = Option.None
            Format = Option.None
            Refusal = HostedRefusal.Typed
        }

    let private reqField (name: string) (fieldType: IdlType) : IdlField = {
        Name = name
        Type = fieldType
        Opt = Optionality.Required
        Aliases = []
        Presence = Option.None
        Annotations = Annotations.Empty
        Keyed = false
    }

    let private optField (name: string) (fieldType: IdlType) : IdlField = {
        Name = name
        Type = fieldType
        Opt = Optionality.Optional
        Aliases = []
        Presence = Option.None
        Annotations = Annotations.Empty
        Keyed = false
    }

    let private unionCase (tag: string) (fields: IdlField list) : IdlUnionCase = {
        Tag = tag
        Fields = fields
        Annotations = Annotations.Empty
        Hosted = Option.None
    }

    let private unionDecl (name: string) (doc: string) (cases: IdlUnionCase list) : IdlUnion = {
        Name = name
        Params = []
        Cases = cases
        Annotations = {
            Annotations.Empty with
                Doc = Some doc
        }
        TagRule = UnionTagRule.CaseName
        Discrimination = UnionDiscrimination.Tagged
    }

    let private recordDecl (name: string) (doc: string) (fields: IdlField list) : IdlRecord = {
        Name = name
        Params = []
        Fields = fields
        Annotations = {
            Annotations.Empty with
                Doc = Some doc
        }
        Inline = false
    }

    let private networkReadEffect: EffectClass = {
        Host = HostEffect.ReadsHost
        Determinism = Effect.network
    }

    let private argument (name: string) (argType: IdlType) (doc: string) : IdlArgument = {
        Name = name
        Type = argType
        Opt = Optionality.Required
        Constraint = Option.None
        Doc = Some doc
    }

    /// Raw `Fuaran.Core.Idl` declaration of the `Fuaran.AI` types and `ModelProvider` contract.
    let raw: Idl = {
        Kinds = []
        Ops = []
        NodeFields = []
        Defaults = []
        Wire = {
            Discriminator = "$type"
            NodeEnvelope = NodeEnvelopeShape.NestedKind
            KeyOrder = KeyOrder.Declared
        }
        Harden = HardenPolicy.Undeclared
        Enums = []
        Records = [
            recordDecl "AttributeEntry" "Ordered key-value metadata attribute on a governed block." [
                reqField "key" TStr
                reqField "value" TStr
            ]
            recordDecl "WithheldCount" "Count of items withheld under a named disclosure policy." [
                reqField "policyId" TStr
                reqField "count" TInt
            ]
            recordDecl "BlockProvenance" "Verifiable provenance metadata attached to a governed block." [
                reqField "kind" TStr
                reqField "request" jdocType
                reqField "factIds" (TList TStr)
                reqField "withheld" (TList(TRecord("WithheldCount", [])))
                reqField "citations" (TList TStr)
                reqField "attributes" (TList(TRecord("AttributeEntry", [])))
            ]
            recordDecl "Message" "Ordered-block conversation message." [
                reqField "role" TStr
                reqField "content" (TList(TUnion("ContentBlock", [])))
            ]
            recordDecl "ToolDefinition" "Tool schema exposed to a model on a call." [
                reqField "name" TStr
                reqField "description" TStr
                reqField "inputSchema" jdocType
                optField "strict" TBool
            ]
            recordDecl "Usage" "Unified five-counter token accounting for a single provider turn." [
                reqField "inputTokens" TInt
                reqField "outputTokens" TInt
                optField "cacheReadTokens" TInt
                optField "cacheCreationTokens" TInt
                optField "reasoningTokens" TInt
                optField "reasoningSource" TStr
            ]
            recordDecl "RetryAfter" "Server-advised back-off duration in milliseconds." [ reqField "delayMs" TInt64 ]
            recordDecl "CacheHint" "Prompt-cache breakpoint instruction attached to a call request." [
                reqField "target" (TUnion("CacheTarget", []))
                reqField "scope" (TUnion("CacheScope", []))
                optField "ttlSeconds" TInt
            ]
            recordDecl "CallOptions" "Per-call configuration options accompanying a call request." [
                optField "model" TStr
                optField "maxTokens" TInt
                optField "temperature" TFloat
                optField "effort" TStr
                optField "thinking" (TUnion("ThinkingMode", []))
                reqField "cacheHints" (TList(TRecord("CacheHint", [])))
                optField "toolChoice" (TUnion("ToolChoice", []))
                optField "responseSchema" (TUnion("OutputConstraint", []))
                reqField "stopSequences" (TList TStr)
            ]
            recordDecl "CallRequest" "Provider-neutral model invocation request." [
                reqField "system" (TList(TUnion("ContentBlock", [])))
                reqField "messages" (TList(TRecord("Message", [])))
                reqField "tools" (TList(TRecord("ToolDefinition", [])))
                reqField "options" (TRecord("CallOptions", []))
            ]
            recordDecl "CallResponse" "Provider-neutral model invocation response." [
                optField "model" TStr
                reqField "content" (TList(TUnion("ContentBlock", [])))
                reqField "stopReason" TStr
                optField "usage" (TRecord("Usage", []))
                optField "modelOutcome" (TUnion("ModelOverrideOutcome", []))
            ]
            recordDecl
                "ModelCapabilities"
                "Static, publicly documented vendor capability facts for a single model surface."
                [
                    reqField "provider" (TUnion("ProviderFamily", []))
                    reqField "modelId" TStr
                    reqField "apiSurface" (TUnion("ApiSurface", []))
                    reqField "contextWindowTokens" TInt
                    reqField "maxOutputTokens" TInt
                    reqField "inputModalities" (TList TStr)
                    reqField "outputModalities" (TList TStr)
                    reqField "supportsStreaming" TBool
                    reqField "supportsToolUse" TBool
                    reqField "supportsParallelToolCalls" TBool
                    reqField "supportsPromptCaching" TBool
                    reqField "supportsThinking" TBool
                    reqField "supportsEffort" TBool
                    reqField "structuredOutput" (TUnion("StructuredOutputSupport", []))
                    reqField "grammarSupport" (TList(TUnion("GrammarSupport", [])))
                ]
            recordDecl "EventFrame" "Parsed Server-Sent Events frame." [
                optField "event" TStr
                reqField "data" TStr
                optField "id" TStr
                optField "retryMs" TInt64
            ]
            recordDecl "EmbeddingVersion" "Identity stamp of an embedding model." [
                reqField "providerId" TStr
                reqField "modelId" TStr
                reqField "dimensions" TInt
            ]
            recordDecl "EmbeddingRequest" "Unified batch embedding request." [
                reqField "model" TStr
                reqField "inputs" (TList TStr)
                optField "dimensions" TInt
            ]
            recordDecl "EmbeddingVector" "Single embedding vector paired with its batch index." [
                reqField "index" TInt
                reqField "values" (TList TFloat)
            ]
            recordDecl "EmbeddingResponse" "Unified batch embedding response." [
                reqField "version" (TRecord("EmbeddingVersion", []))
                reqField "vectors" (TList(TRecord("EmbeddingVector", [])))
                optField "usage" (TRecord("Usage", []))
            ]
        ]
        Unions = [
            unionDecl "ImageSource" "Source of an image content block." [
                unionCase "base64" [ reqField "mediaType" TStr; reqField "data" TStr ]
                unionCase "url" [ optField "mediaType" TStr; reqField "url" TStr ]
                unionCase "unknown" [ reqField "raw" jdocType ]
            ]
            unionDecl "ToolResultContent" "Payload returned inside a tool-result content block." [
                unionCase "text" [ reqField "text" TStr ]
                unionCase "json" [ reqField "value" jdocType ]
                unionCase "unknown" [ reqField "raw" jdocType ]
            ]
            unionDecl "ContentBlock" "Ordered content block within a system prompt or message turn." [
                unionCase "text" [ reqField "text" TStr ]
                unionCase "image" [ reqField "source" (TUnion("ImageSource", [])) ]
                unionCase "tool_use" [ reqField "id" TStr; reqField "name" TStr; reqField "input" jdocType ]
                unionCase "tool_result" [
                    reqField "toolUseId" TStr
                    optField "toolName" TStr
                    reqField "content" (TUnion("ToolResultContent", []))
                    reqField "isError" TBool
                ]
                unionCase "thinking" [ reqField "text" TStr; optField "signature" TStr ]
                unionCase "redacted_thinking" [ reqField "data" TStr ]
                unionCase "governed_block" [
                    reqField "summary" TStr
                    optField "payload" jdocType
                    reqField "provenance" (TRecord("BlockProvenance", []))
                ]
                unionCase "unknown" [ reqField "raw" jdocType ]
            ]
            unionDecl "ProviderError" "Unified provider failure taxonomy." [
                unionCase "configuration" [ reqField "message" TStr ]
                unionCase "authentication" [ optField "statusCode" TInt; reqField "message" TStr ]
                unionCase "rate_limited" [
                    optField "statusCode" TInt
                    optField "retryAfter" (TRecord("RetryAfter", []))
                    reqField "message" TStr
                ]
                unionCase "transient_server" [
                    reqField "statusCode" TInt
                    optField "retryAfter" (TRecord("RetryAfter", []))
                    reqField "message" TStr
                ]
                unionCase "transient_network" [ reqField "message" TStr ]
                unionCase "permanent_client" [ reqField "statusCode" TInt; reqField "message" TStr ]
                unionCase "malformed_response" [ reqField "detail" TStr ]
                unionCase "stream_aborted" [
                    reqField "partialBlocks" (TList(TUnion("ContentBlock", [])))
                    reqField "detail" TStr
                ]
                unionCase "retries_exhausted" [
                    reqField "attempts" TInt
                    reqField "lastError" (TUnion("ProviderError", []))
                ]
                unionCase "unsupported_capability" [ reqField "capability" TStr; reqField "detail" TStr ]
                unionCase "schema_unsupported" [ reqField "feature" TStr; reqField "detail" TStr ]
                unionCase "unknown" [ reqField "raw" jdocType ]
            ]
            unionDecl "ThinkingMode" "Extended thinking mode configuration." [
                unionCase "disabled" []
                unionCase "adaptive" []
                unionCase "budgeted" [ reqField "budgetTokens" TInt ]
                unionCase "unknown" [ reqField "raw" jdocType ]
            ]
            unionDecl "CacheScope" "Cache isolation and sharing semantics for a prompt-cache breakpoint." [
                unionCase "shared" []
                unionCase "role_projected" [ reqField "projectionDigest" TStr ]
                unionCase "ephemeral_turn" []
                unionCase "unknown" [ reqField "raw" jdocType ]
            ]
            unionDecl "CacheTarget" "Position in a call request where a prompt-cache breakpoint attaches." [
                unionCase "tools" []
                unionCase "system_block" [ reqField "index" TInt ]
                unionCase "message_block" [ reqField "messageIndex" TInt; reqField "blockIndex" TInt ]
                unionCase "unknown" [ reqField "raw" jdocType ]
            ]
            unionDecl "ToolChoice" "Tool-selection policy for a model turn." [
                unionCase "auto" []
                unionCase "any" []
                unionCase "none" []
                unionCase "specific" [ reqField "toolName" TStr ]
                unionCase "unknown" [ reqField "raw" jdocType ]
            ]
            unionDecl "OutputConstraint" "Structured-output JSON Schema or grammar constraint descriptor." [
                unionCase "json_object" []
                unionCase "json_schema" [
                    reqField "name" TStr
                    optField "description" TStr
                    reqField "schema" jdocType
                    reqField "strict" TBool
                ]
                unionCase "strict_json_schema" [
                    reqField "schemaName" TStr
                    reqField "maxDepth" TInt
                    reqField "schema" TJson
                ]
                unionCase "grammar" [ reqField "syntax" TStr; reqField "definition" TStr ]
                unionCase "gbnf_grammar" [ reqField "grammar" TStr ]
                unionCase "xgrammar" [ reqField "grammar" TStr ]
                unionCase "llguidance" [ reqField "grammar" TStr ]
                unionCase "structural_tag" [ reqField "beginTag" TStr; reqField "endTag" TStr; reqField "schema" TJson ]
                unionCase "unknown" [ reqField "raw" jdocType ]
            ]
            unionDecl "ModelOverrideOutcome" "Closed audit record of per-call model override resolution." [
                unionCase "configured" [ reqField "model" TStr ]
                unionCase "override_honoured" [ reqField "model" TStr ]
                unionCase "override_fell_back" [
                    reqField "requested" TStr
                    reqField "served" TStr
                    reqField "reason" TStr
                ]
            ]
            unionDecl "ProviderFamily" "Vendor family of a model provider." [
                unionCase "anthropic" []
                unionCase "openai" []
                unionCase "google" []
                unionCase "openai_compatible" [ reqField "providerId" TStr ]
                unionCase "unknown" [ reqField "raw" jdocType ]
            ]
            unionDecl "ApiSurface" "Wire protocol surface spoken by a model endpoint." [
                unionCase "anthropic_messages" []
                unionCase "openai_chat_completions" []
                unionCase "openai_responses" []
                unionCase "gemini_generate_content" []
                unionCase "openai_embeddings" []
                unionCase "gemini_embeddings" []
                unionCase "unknown" [ reqField "raw" jdocType ]
            ]
            unionDecl "StructuredOutputSupport" "Documented level of native structured-output support." [
                unionCase "unsupported" []
                unionCase "json_mode_only" []
                unionCase "strict_json_schema" []
                unionCase "grammar_and_json_schema" []
                unionCase "unknown" [ reqField "raw" jdocType ]
            ]
            unionDecl "GrammarSupport" "Constrained-decoding grammar or bounded-depth schema capability." [
                unionCase "strict_json_schema" [ reqField "maxDepth" TInt ]
                unionCase "tool_schema_only" []
                unionCase "gbnf_grammar" []
                unionCase "xgrammar" []
                unionCase "llguidance" []
                unionCase "unknown" [ reqField "raw" jdocType ]
            ]
            unionDecl "StreamEvent" "Closed streaming event vocabulary across model vendors." [
                unionCase "text_delta" [ reqField "index" TInt; reqField "text" TStr ]
                unionCase "tool_use_start" [ reqField "index" TInt; reqField "id" TStr; reqField "name" TStr ]
                unionCase "tool_input_delta" [ reqField "index" TInt; reqField "partialJson" TStr ]
                unionCase "thinking_delta" [ reqField "index" TInt; reqField "text" TStr; optField "signature" TStr ]
                unionCase "usage_delta" [ reqField "usage" (TRecord("Usage", [])) ]
                unionCase "message_stop" [ reqField "stopReason" TStr ]
                unionCase "stream_error" [ reqField "error" (TUnion("ProviderError", [])) ]
            ]
        ]
        Contracts = [
            {
                Name = "ModelProvider"
                Doc = Some "Unified ordered-block model invocation, streaming, and batch embedding contract."
                Methods = [
                    {
                        Id = "call"
                        Arguments = [
                            argument "request" (TRecord("CallRequest", [])) "Ordered-block model invocation request."
                        ]
                        Result = Some(TRecord("CallResponse", []))
                        Shape = MethodShape.Call
                        Effect = networkReadEffect
                        Destination = true
                        ReadPolicy = MethodReadPolicy.Unstated
                        Idempotent = false
                        Authority = [ "provider_caller" ]
                        Record = { Arguments = true; Result = true }
                        AuditKind = Some "model_call"
                        RateLimit = Option.None
                        Serves = [ 1 ]
                        Doc = Some "Invoke a model for a single turn and return its ordered content blocks and usage."
                    }
                    {
                        Id = "stream"
                        Arguments = [
                            argument "request" (TRecord("CallRequest", [])) "Ordered-block streaming model request."
                        ]
                        Result = Some(TUnion("StreamEvent", []))
                        Shape = MethodShape.Stream
                        Effect = networkReadEffect
                        Destination = true
                        ReadPolicy = MethodReadPolicy.Unstated
                        Idempotent = false
                        Authority = [ "provider_caller" ]
                        Record = { Arguments = true; Result = true }
                        AuditKind = Some "model_stream"
                        RateLimit = Option.None
                        Serves = [ 1 ]
                        Doc = Some "Stream closed incremental turn events for a single model invocation."
                    }
                    {
                        Id = "embed"
                        Arguments = [
                            argument "request" (TRecord("EmbeddingRequest", [])) "Batch text embedding request."
                        ]
                        Result = Some(TRecord("EmbeddingResponse", []))
                        Shape = MethodShape.Call
                        Effect = networkReadEffect
                        Destination = true
                        ReadPolicy = MethodReadPolicy.Unstated
                        Idempotent = true
                        Authority = [ "provider_caller" ]
                        Record = { Arguments = true; Result = false }
                        AuditKind = Some "model_embed"
                        RateLimit = Option.None
                        Serves = [ 1 ]
                        Doc = Some "Compute dense float32 embeddings for an ordered batch of texts."
                    }
                ]
            }
        ]
    }

    /// Check `raw` against every `Fuaran.Core.Idl` well-formedness rule.
    let check () : Result<CheckedIdl, VocabularyFault list> = Declare.check raw

    /// Render the canonical `idl.json` document text (`Artifact.render raw`).
    let render () : string = Artifact.render raw
