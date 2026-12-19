// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

namespace Fuaran.AI

open System
open Fuaran.Core

/// Lossless `Fuaran.Core.JDoc` encoders, decoders, and JSON text serialisers for the `Fuaran.AI` contract.
[<RequireQualifiedAccess>]
module Codec =

    [<Literal>]
    let Discriminator = "$type"

    [<Literal>]
    let UnknownTag = "unknown"

    /// Default limits used by `read*` JSON text helpers (`ReadOptions.strict.Limits`), with explicit limit overloads beside them.
    let defaultLimits: JsonLimits = ReadOptions.strict.Limits

    let private encodeInt (value: int) : JDoc = DNum(string value)

    let private encodeFloat (value: float) : JDoc =
        match JDoc.ofJVal (JFloat value) with
        | Ok doc -> doc
        | Error _ -> DNum "0"

    let private encodeFloat32 (value: float32) : JDoc = encodeFloat (float value)

    let private encodeInt64 (value: int64) : JDoc = DStr(string value)

    let private tryParseCanonicalInt64 (text: string) : int64 option =
        if String.IsNullOrEmpty text then
            Option.None
        elif text = "0" then
            Some 0L
        else
            let negative = text[0] = '-'
            let startIdx = if negative then 1 else 0

            if startIdx >= text.Length || text[startIdx] = '0' then
                Option.None
            else
                let mutable valid = true

                for i = startIdx to text.Length - 1 do
                    let c = text[i]

                    if c < '0' || c > '9' then
                        valid <- false

                if not valid then
                    Option.None
                else
                    match Int64.TryParse text with
                    | true, parsed -> Some parsed
                    | false, _ -> Option.None

    let private decodeInt64: JDocDecoder<int64> =
        fun doc ->
            match doc with
            | DStr text ->
                match tryParseCanonicalInt64 text with
                | Some n -> Ok n
                | Option.None ->
                    Error(
                        DecodeError.make
                            DecodeCode.OutOfRange
                            "a canonical 64-bit integer string"
                            ("the string '" + text + "'")
                    )
            | DNum text ->
                match tryParseCanonicalInt64 text with
                | Some n -> Ok n
                | Option.None ->
                    Error(DecodeError.make DecodeCode.OutOfRange "a 64-bit integer token" ("the number " + text))
            | other ->
                Error(
                    DecodeError.make
                        DecodeCode.WrongKind
                        "a 64-bit integer string or integer token"
                        (JDoc.kindName other)
                )

    let private optMember (name: string) (encode: 'T -> JDoc) (value: 'T option) : (string * JDoc) list =
        match value with
        | Some v -> [ name, encode v ]
        | Option.None -> []

    let private tagged (tag: string) (fields: (string * JDoc) list) : JDoc =
        DObj((Discriminator, DStr tag) :: fields)

    /// Encode an `Unknown raw` union payload so non-colliding foreign objects round-trip byte-for-byte
    /// while non-objects or objects carrying a reserved canonical `$type` tag wrap in `{"$type": "unknown", "raw": ...}`.
    let private encodeUnknown (knownTags: Set<string>) (raw: JDoc) : JDoc =
        match raw with
        | DObj fields ->
            match fields |> List.tryFind (fun (k, _) -> k = Discriminator) with
            | Some(_, DStr tag) when tag = UnknownTag || Set.contains tag knownTags -> tagged UnknownTag [ "raw", raw ]
            | _ -> raw
        | _ -> tagged UnknownTag [ "raw", raw ]

    /// Decode a vendor-facing tagged union: known canonical `$type` tags decode strictly, `{"$type": "unknown", "raw": ...}`
    /// unwraps `raw`, and any other object (missing `$type` or carrying a future `$type`) is preserved verbatim in `wrapUnknown`.
    let private decodeOpenUnion
        (knownCases: (string * JDocDecoder<'T>) list)
        (wrapUnknown: JDoc -> 'T)
        : JDocDecoder<'T> =
        let caseMap = Map.ofList knownCases

        fun doc ->
            match doc with
            | DObj fields ->
                match fields |> List.tryFind (fun (k, _) -> k = Discriminator) with
                | Some(_, DStr tag) when tag = UnknownTag ->
                    match fields |> List.tryFind (fun (k, _) -> k = "raw") with
                    | Some(_, inner) when fields.Length = 2 -> Ok(wrapUnknown inner)
                    | _ -> Ok(wrapUnknown doc)
                | Some(_, DStr tag) ->
                    match Map.tryFind tag caseMap with
                    | Some decoder -> decoder doc
                    | Option.None -> Ok(wrapUnknown doc)
                | Some(_, nonStr) ->
                    Error(
                        DecodeError.under
                            (PathSegment.Key Discriminator)
                            (DecodeError.make DecodeCode.WrongKind "string" (JDoc.kindName nonStr))
                    )
                | Option.None -> Ok(wrapUnknown doc)
            | other -> Error(DecodeError.make DecodeCode.WrongKind "object" (JDoc.kindName other))

    // ---- Blocks & Messages ----

    let encodeMessageRole (role: MessageRole) : JDoc = DStr(MessageRole.toWire role)

    let decodeMessageRole: JDocDecoder<MessageRole> =
        JDocDecoder.str |> JDocDecoder.map MessageRole.ofWire

    let private imageSourceTags = Set.ofList [ "base64"; "url" ]

    let encodeImageSource (source: ImageSource) : JDoc =
        match source with
        | ImageSource.Base64(mediaType, data) -> tagged "base64" [ "mediaType", DStr mediaType; "data", DStr data ]
        | ImageSource.Url(mediaType, url) -> tagged "url" (optMember "mediaType" DStr mediaType @ [ "url", DStr url ])
        | ImageSource.Unknown raw -> encodeUnknown imageSourceTags raw

    let decodeImageSource: JDocDecoder<ImageSource> =
        decodeOpenUnion
            [
                "base64",
                JDocDecoder.pair
                    (JDocDecoder.field "mediaType" JDocDecoder.str)
                    (JDocDecoder.field "data" JDocDecoder.str)
                    (fun mediaType data -> ImageSource.Base64(mediaType, data))
                "url",
                JDocDecoder.pair
                    (JDocDecoder.optField "mediaType" JDocDecoder.str)
                    (JDocDecoder.field "url" JDocDecoder.str)
                    (fun mediaType url -> ImageSource.Url(mediaType, url))
            ]
            ImageSource.Unknown

    let encodeWithheldCount (item: WithheldCount) : JDoc =
        DObj [ "policyId", DStr item.PolicyId; "count", encodeInt item.Count ]

    let decodeWithheldCount: JDocDecoder<WithheldCount> =
        JDocDecoder.pair
            (JDocDecoder.field "policyId" JDocDecoder.str)
            (JDocDecoder.field "count" JDocDecoder.int)
            (fun policyId count -> { PolicyId = policyId; Count = count })

    let private encodeAttributePair (key: string, value: string) : JDoc =
        DObj [ "key", DStr key; "value", DStr value ]

    let private decodeAttributePair: JDocDecoder<string * string> =
        JDocDecoder.pair
            (JDocDecoder.field "key" JDocDecoder.str)
            (JDocDecoder.field "value" JDocDecoder.str)
            (fun k v -> k, v)

    let encodeBlockProvenance (provenance: BlockProvenance) : JDoc =
        DObj [
            "kind", DStr provenance.Kind
            "request", provenance.Request
            "factIds", DArr(provenance.FactIds |> List.map DStr)
            "withheld", DArr(provenance.Withheld |> List.map encodeWithheldCount)
            "citations", DArr(provenance.Citations |> List.map DStr)
            "attributes", DArr(provenance.Attributes |> List.map encodeAttributePair)
        ]

    let decodeBlockProvenance: JDocDecoder<BlockProvenance> =
        JDocDecoder.field "kind" JDocDecoder.str
        |> JDocDecoder.bind (fun kind ->
            JDocDecoder.field "request" JDocDecoder.json
            |> JDocDecoder.bind (fun request ->
                JDocDecoder.fieldOr "factIds" [] (JDocDecoder.list JDocDecoder.str)
                |> JDocDecoder.bind (fun factIds ->
                    JDocDecoder.fieldOr "withheld" [] (JDocDecoder.list decodeWithheldCount)
                    |> JDocDecoder.bind (fun withheld ->
                        JDocDecoder.fieldOr "citations" [] (JDocDecoder.list JDocDecoder.str)
                        |> JDocDecoder.bind (fun citations ->
                            JDocDecoder.fieldOr "attributes" [] (JDocDecoder.list decodeAttributePair)
                            |> JDocDecoder.map (fun attributes -> {
                                Kind = kind
                                Request = request
                                FactIds = factIds
                                Withheld = withheld
                                Citations = citations
                                Attributes = attributes
                            }))))))

    let private toolResultContentTags = Set.ofList [ "text"; "json" ]

    let encodeToolResultContent (content: ToolResultContent) : JDoc =
        match content with
        | ToolResultContent.Text text -> tagged "text" [ "text", DStr text ]
        | ToolResultContent.Json value -> tagged "json" [ "value", value ]
        | ToolResultContent.Unknown raw -> encodeUnknown toolResultContentTags raw

    let decodeToolResultContent: JDocDecoder<ToolResultContent> =
        decodeOpenUnion
            [
                "text",
                JDocDecoder.field "text" JDocDecoder.str
                |> JDocDecoder.map ToolResultContent.Text
                "json",
                JDocDecoder.field "value" JDocDecoder.json
                |> JDocDecoder.map ToolResultContent.Json
            ]
            ToolResultContent.Unknown

    let private contentBlockTags =
        Set.ofList [
            "text"
            "image"
            "tool_use"
            "tool_result"
            "thinking"
            "redacted_thinking"
            "governed_block"
        ]

    let encodeContentBlock (block: ContentBlock) : JDoc =
        match block with
        | ContentBlock.Text text -> tagged "text" [ "text", DStr text ]
        | ContentBlock.Image source -> tagged "image" [ "source", encodeImageSource source ]
        | ContentBlock.ToolUse(id, name, input) ->
            tagged "tool_use" [ "id", DStr id; "name", DStr name; "input", input ]
        | ContentBlock.ToolResult(toolUseId, toolName, content, isError) ->
            tagged
                "tool_result"
                ([ "toolUseId", DStr toolUseId ]
                 @ optMember "toolName" DStr toolName
                 @ [ "content", encodeToolResultContent content; "isError", DBool isError ])
        | ContentBlock.Thinking(text, signature) ->
            tagged "thinking" ([ "text", DStr text ] @ optMember "signature" DStr signature)
        | ContentBlock.RedactedThinking data -> tagged "redacted_thinking" [ "data", DStr data ]
        | ContentBlock.GovernedBlock(summary, payload, provenance) ->
            tagged
                "governed_block"
                ([ "summary", DStr summary ]
                 @ optMember "payload" id payload
                 @ [ "provenance", encodeBlockProvenance provenance ])
        | ContentBlock.Unknown raw -> encodeUnknown contentBlockTags raw

    let decodeContentBlock: JDocDecoder<ContentBlock> =
        decodeOpenUnion
            [
                "text", JDocDecoder.field "text" JDocDecoder.str |> JDocDecoder.map ContentBlock.Text
                "image",
                JDocDecoder.field "source" decodeImageSource
                |> JDocDecoder.map ContentBlock.Image
                "tool_use",
                JDocDecoder.field "id" JDocDecoder.str
                |> JDocDecoder.bind (fun id ->
                    JDocDecoder.field "name" JDocDecoder.str
                    |> JDocDecoder.bind (fun name ->
                        JDocDecoder.field "input" JDocDecoder.json
                        |> JDocDecoder.map (fun input -> ContentBlock.ToolUse(id, name, input))))
                "tool_result",
                JDocDecoder.field "toolUseId" JDocDecoder.str
                |> JDocDecoder.bind (fun toolUseId ->
                    JDocDecoder.optField "toolName" JDocDecoder.str
                    |> JDocDecoder.bind (fun toolName ->
                        JDocDecoder.field "content" decodeToolResultContent
                        |> JDocDecoder.bind (fun content ->
                            JDocDecoder.fieldOr "isError" false JDocDecoder.bool
                            |> JDocDecoder.map (fun isError ->
                                ContentBlock.ToolResult(toolUseId, toolName, content, isError)))))
                "thinking",
                JDocDecoder.pair
                    (JDocDecoder.field "text" JDocDecoder.str)
                    (JDocDecoder.optField "signature" JDocDecoder.str)
                    (fun text signature -> ContentBlock.Thinking(text, signature))
                "redacted_thinking",
                JDocDecoder.field "data" JDocDecoder.str
                |> JDocDecoder.map ContentBlock.RedactedThinking
                "governed_block",
                JDocDecoder.field "summary" JDocDecoder.str
                |> JDocDecoder.bind (fun summary ->
                    JDocDecoder.optField "payload" JDocDecoder.json
                    |> JDocDecoder.bind (fun payload ->
                        JDocDecoder.field "provenance" decodeBlockProvenance
                        |> JDocDecoder.map (fun provenance ->
                            ContentBlock.GovernedBlock(summary, payload, provenance))))
            ]
            ContentBlock.Unknown

    let encodeMessage (message: Message) : JDoc =
        DObj [
            "role", encodeMessageRole message.Role
            "content", DArr(message.Content |> List.map encodeContentBlock)
        ]

    let decodeMessage: JDocDecoder<Message> =
        JDocDecoder.pair
            (JDocDecoder.field "role" decodeMessageRole)
            (JDocDecoder.field "content" (JDocDecoder.list decodeContentBlock))
            (fun role content -> { Role = role; Content = content })

    let encodeToolDefinition (tool: ToolDefinition) : JDoc =
        DObj(
            [
                "name", DStr tool.Name
                "description", DStr tool.Description
                "inputSchema", tool.InputSchema
            ]
            @ optMember "strict" DBool tool.Strict
        )

    let decodeToolDefinition: JDocDecoder<ToolDefinition> =
        JDocDecoder.field "name" JDocDecoder.str
        |> JDocDecoder.bind (fun name ->
            JDocDecoder.field "description" JDocDecoder.str
            |> JDocDecoder.bind (fun description ->
                JDocDecoder.field "inputSchema" JDocDecoder.json
                |> JDocDecoder.bind (fun inputSchema ->
                    JDocDecoder.optField "strict" JDocDecoder.bool
                    |> JDocDecoder.map (fun strict -> {
                        Name = name
                        Description = description
                        InputSchema = inputSchema
                        Strict = strict
                    }))))

    // ---- Outcomes: Usage, StopReason, RetryAfter, ProviderError ----

    let encodeReasoningSplitSource (source: ReasoningSplitSource) : JDoc =
        DStr(ReasoningSplitSource.toWire source)

    let decodeReasoningSplitSource: JDocDecoder<ReasoningSplitSource> =
        JDocDecoder.str |> JDocDecoder.map ReasoningSplitSource.ofWire

    let encodeUsage (usage: Usage) : JDoc =
        DObj(
            [
                "inputTokens", encodeInt usage.InputTokens
                "outputTokens", encodeInt usage.OutputTokens
            ]
            @ optMember "cacheReadTokens" encodeInt usage.CacheReadTokens
            @ optMember "cacheCreationTokens" encodeInt usage.CacheCreationTokens
            @ optMember "reasoningTokens" encodeInt usage.ReasoningTokens
            @ optMember "reasoningSource" encodeReasoningSplitSource usage.ReasoningSource
        )

    let decodeUsage: JDocDecoder<Usage> =
        JDocDecoder.field "inputTokens" JDocDecoder.int
        |> JDocDecoder.bind (fun inputTokens ->
            JDocDecoder.field "outputTokens" JDocDecoder.int
            |> JDocDecoder.bind (fun outputTokens ->
                JDocDecoder.optField "cacheReadTokens" JDocDecoder.int
                |> JDocDecoder.bind (fun cacheRead ->
                    JDocDecoder.optField "cacheCreationTokens" JDocDecoder.int
                    |> JDocDecoder.bind (fun cacheCreation ->
                        JDocDecoder.optField "reasoningTokens" JDocDecoder.int
                        |> JDocDecoder.bind (fun reasoningTokens ->
                            JDocDecoder.optField "reasoningSource" decodeReasoningSplitSource
                            |> JDocDecoder.map (fun reasoningSource -> {
                                InputTokens = inputTokens
                                OutputTokens = outputTokens
                                CacheReadTokens = cacheRead
                                CacheCreationTokens = cacheCreation
                                ReasoningTokens = reasoningTokens
                                ReasoningSource = reasoningSource
                            }))))))

    let encodeStopReason (reason: StopReason) : JDoc = DStr(StopReason.toWire reason)

    let decodeStopReason: JDocDecoder<StopReason> =
        JDocDecoder.str |> JDocDecoder.map StopReason.ofWire

    let encodeRetryAfter (retryAfter: RetryAfter) : JDoc =
        DObj [ "delayMs", encodeInt64 retryAfter.DelayMs ]

    let decodeRetryAfter: JDocDecoder<RetryAfter> =
        JDocDecoder.field "delayMs" decodeInt64
        |> JDocDecoder.andThen (fun ms ->
            if ms < 0L then
                Error(RootDecodeCode.OutOfRange, "a non-negative millisecond delay", string ms)
            else
                Ok { DelayMs = ms })

    let private providerErrorTags =
        Set.ofList [
            "configuration"
            "authentication"
            "rate_limited"
            "transient_server"
            "transient_network"
            "permanent_client"
            "malformed_response"
            "stream_aborted"
            "retries_exhausted"
            "unsupported_capability"
            "schema_unsupported"
        ]

    let rec encodeProviderError (error: ProviderError) : JDoc =
        match error with
        | ProviderError.Configuration message -> tagged "configuration" [ "message", DStr message ]
        | ProviderError.Authentication(statusCode, message) ->
            tagged "authentication" (optMember "statusCode" encodeInt statusCode @ [ "message", DStr message ])
        | ProviderError.RateLimited(statusCode, retryAfter, message) ->
            tagged
                "rate_limited"
                (optMember "statusCode" encodeInt statusCode
                 @ optMember "retryAfter" encodeRetryAfter retryAfter
                 @ [ "message", DStr message ])
        | ProviderError.TransientServer(statusCode, retryAfter, message) ->
            tagged
                "transient_server"
                ([ "statusCode", encodeInt statusCode ]
                 @ optMember "retryAfter" encodeRetryAfter retryAfter
                 @ [ "message", DStr message ])
        | ProviderError.TransientNetwork message -> tagged "transient_network" [ "message", DStr message ]
        | ProviderError.PermanentClient(statusCode, message) ->
            tagged "permanent_client" [ "statusCode", encodeInt statusCode; "message", DStr message ]
        | ProviderError.MalformedResponse detail -> tagged "malformed_response" [ "detail", DStr detail ]
        | ProviderError.StreamAborted(partialBlocks, detail) ->
            tagged "stream_aborted" [
                "partialBlocks", DArr(partialBlocks |> List.map encodeContentBlock)
                "detail", DStr detail
            ]
        | ProviderError.RetriesExhausted(attempts, lastError) ->
            tagged "retries_exhausted" [ "attempts", encodeInt attempts; "lastError", encodeProviderError lastError ]
        | ProviderError.UnsupportedCapability(capability, detail) ->
            tagged "unsupported_capability" [ "capability", DStr capability; "detail", DStr detail ]
        | ProviderError.SchemaUnsupported(feature, detail) ->
            tagged "schema_unsupported" [ "feature", DStr feature; "detail", DStr detail ]
        | ProviderError.Unknown raw -> encodeUnknown providerErrorTags raw

    let rec decodeProviderError: JDocDecoder<ProviderError> =
        fun doc ->
            let cases = [
                "configuration",
                JDocDecoder.field "message" JDocDecoder.str
                |> JDocDecoder.map ProviderError.Configuration
                "authentication",
                JDocDecoder.pair
                    (JDocDecoder.optField "statusCode" JDocDecoder.int)
                    (JDocDecoder.field "message" JDocDecoder.str)
                    (fun code msg -> ProviderError.Authentication(code, msg))
                "rate_limited",
                JDocDecoder.field "message" JDocDecoder.str
                |> JDocDecoder.bind (fun msg ->
                    JDocDecoder.optField "statusCode" JDocDecoder.int
                    |> JDocDecoder.bind (fun code ->
                        JDocDecoder.optField "retryAfter" decodeRetryAfter
                        |> JDocDecoder.map (fun retry -> ProviderError.RateLimited(code, retry, msg))))
                "transient_server",
                JDocDecoder.field "statusCode" JDocDecoder.int
                |> JDocDecoder.bind (fun code ->
                    JDocDecoder.optField "retryAfter" decodeRetryAfter
                    |> JDocDecoder.bind (fun retry ->
                        JDocDecoder.field "message" JDocDecoder.str
                        |> JDocDecoder.map (fun msg -> ProviderError.TransientServer(code, retry, msg))))
                "transient_network",
                JDocDecoder.field "message" JDocDecoder.str
                |> JDocDecoder.map ProviderError.TransientNetwork
                "permanent_client",
                JDocDecoder.pair
                    (JDocDecoder.field "statusCode" JDocDecoder.int)
                    (JDocDecoder.field "message" JDocDecoder.str)
                    (fun code msg -> ProviderError.PermanentClient(code, msg))
                "malformed_response",
                JDocDecoder.field "detail" JDocDecoder.str
                |> JDocDecoder.map ProviderError.MalformedResponse
                "stream_aborted",
                JDocDecoder.pair
                    (JDocDecoder.fieldOr "partialBlocks" [] (JDocDecoder.list decodeContentBlock))
                    (JDocDecoder.field "detail" JDocDecoder.str)
                    (fun blocks detail -> ProviderError.StreamAborted(blocks, detail))
                "retries_exhausted",
                JDocDecoder.pair
                    (JDocDecoder.field "attempts" JDocDecoder.int)
                    (JDocDecoder.field "lastError" decodeProviderError)
                    (fun attempts lastErr -> ProviderError.RetriesExhausted(attempts, lastErr))
                "unsupported_capability",
                JDocDecoder.pair
                    (JDocDecoder.field "capability" JDocDecoder.str)
                    (JDocDecoder.field "detail" JDocDecoder.str)
                    (fun cap detail -> ProviderError.UnsupportedCapability(cap, detail))
                "schema_unsupported",
                JDocDecoder.pair
                    (JDocDecoder.field "feature" JDocDecoder.str)
                    (JDocDecoder.field "detail" JDocDecoder.str)
                    (fun feat detail -> ProviderError.SchemaUnsupported(feat, detail))
            ]

            decodeOpenUnion cases ProviderError.Unknown doc

    // ---- CallOptions, CallRequest, CallResponse ----

    let encodeEffortLevel (effort: EffortLevel) : JDoc = DStr(EffortLevel.toWire effort)

    let decodeEffortLevel: JDocDecoder<EffortLevel> =
        JDocDecoder.str |> JDocDecoder.map EffortLevel.ofWire

    let private thinkingModeTags = Set.ofList [ "disabled"; "adaptive"; "budgeted" ]

    let encodeThinkingMode (mode: ThinkingMode) : JDoc =
        match mode with
        | ThinkingMode.Disabled -> tagged "disabled" []
        | ThinkingMode.Adaptive -> tagged "adaptive" []
        | ThinkingMode.Budgeted budgetTokens -> tagged "budgeted" [ "budgetTokens", encodeInt budgetTokens ]
        | ThinkingMode.Unknown raw -> encodeUnknown thinkingModeTags raw

    let decodeThinkingMode: JDocDecoder<ThinkingMode> =
        decodeOpenUnion
            [
                "disabled", JDocDecoder.succeed ThinkingMode.Disabled
                "adaptive", JDocDecoder.succeed ThinkingMode.Adaptive
                "budgeted",
                JDocDecoder.field "budgetTokens" JDocDecoder.int
                |> JDocDecoder.map ThinkingMode.Budgeted
            ]
            ThinkingMode.Unknown

    let private cacheScopeTags =
        Set.ofList [ "shared"; "role_projected"; "ephemeral_turn" ]

    let encodeCacheScope (scope: CacheScope) : JDoc =
        match scope with
        | CacheScope.Shared -> tagged "shared" []
        | CacheScope.RoleProjected digest -> tagged "role_projected" [ "projectionDigest", DStr digest ]
        | CacheScope.EphemeralTurn -> tagged "ephemeral_turn" []
        | CacheScope.Unknown raw -> encodeUnknown cacheScopeTags raw

    let decodeCacheScope: JDocDecoder<CacheScope> =
        decodeOpenUnion
            [
                "shared", JDocDecoder.succeed CacheScope.Shared
                "role_projected",
                JDocDecoder.field "projectionDigest" JDocDecoder.str
                |> JDocDecoder.map CacheScope.RoleProjected
                "ephemeral_turn", JDocDecoder.succeed CacheScope.EphemeralTurn
            ]
            CacheScope.Unknown

    let private cacheTargetTags =
        Set.ofList [ "tools"; "system_block"; "message_block" ]

    let encodeCacheTarget (target: CacheTarget) : JDoc =
        match target with
        | CacheTarget.Tools -> tagged "tools" []
        | CacheTarget.SystemBlock index -> tagged "system_block" [ "index", encodeInt index ]
        | CacheTarget.MessageBlock(messageIndex, blockIndex) ->
            tagged "message_block" [ "messageIndex", encodeInt messageIndex; "blockIndex", encodeInt blockIndex ]
        | CacheTarget.Unknown raw -> encodeUnknown cacheTargetTags raw

    let decodeCacheTarget: JDocDecoder<CacheTarget> =
        decodeOpenUnion
            [
                "tools", JDocDecoder.succeed CacheTarget.Tools
                "system_block",
                JDocDecoder.field "index" JDocDecoder.int
                |> JDocDecoder.map CacheTarget.SystemBlock
                "message_block",
                JDocDecoder.pair
                    (JDocDecoder.field "messageIndex" JDocDecoder.int)
                    (JDocDecoder.field "blockIndex" JDocDecoder.int)
                    (fun msgIdx blkIdx -> CacheTarget.MessageBlock(msgIdx, blkIdx))
            ]
            CacheTarget.Unknown

    let encodeCacheHint (hint: CacheHint) : JDoc =
        DObj(
            [
                "target", encodeCacheTarget hint.Target
                "scope", encodeCacheScope hint.Scope
            ]
            @ optMember "ttlSeconds" encodeInt hint.TtlSeconds
        )

    let decodeCacheHint: JDocDecoder<CacheHint> =
        JDocDecoder.field "target" decodeCacheTarget
        |> JDocDecoder.bind (fun target ->
            JDocDecoder.field "scope" decodeCacheScope
            |> JDocDecoder.bind (fun scope ->
                JDocDecoder.optField "ttlSeconds" JDocDecoder.int
                |> JDocDecoder.map (fun ttl -> {
                    Target = target
                    Scope = scope
                    TtlSeconds = ttl
                })))

    let private toolChoiceTags = Set.ofList [ "auto"; "any"; "none"; "specific" ]

    let encodeToolChoice (choice: ToolChoice) : JDoc =
        match choice with
        | ToolChoice.Auto -> tagged "auto" []
        | ToolChoice.Any -> tagged "any" []
        | ToolChoice.None -> tagged "none" []
        | ToolChoice.Specific toolName -> tagged "specific" [ "toolName", DStr toolName ]
        | ToolChoice.Unknown raw -> encodeUnknown toolChoiceTags raw

    let decodeToolChoice: JDocDecoder<ToolChoice> =
        decodeOpenUnion
            [
                "auto", JDocDecoder.succeed ToolChoice.Auto
                "any", JDocDecoder.succeed ToolChoice.Any
                "none", JDocDecoder.succeed ToolChoice.None
                "specific",
                JDocDecoder.field "toolName" JDocDecoder.str
                |> JDocDecoder.map ToolChoice.Specific
            ]
            ToolChoice.Unknown

    let private outputConstraintTags =
        Set.ofList [
            "json_object"
            "json_schema"
            "strict_json_schema"
            "grammar"
            "gbnf_grammar"
            "xgrammar"
            "llguidance"
            "structural_tag"
        ]

    let private encodeJVal (value: JVal) : JDoc =
        match JDoc.ofJVal value with
        | Ok doc -> doc
        | Error _ -> DObj []

    let private decodeJVal: JDocDecoder<JVal> = fun doc -> JDoc.toJVal doc

    let encodeOutputConstraint (constraintSpec: OutputConstraint) : JDoc =
        match constraintSpec with
        | OutputConstraint.JsonObject -> tagged "json_object" []
        | OutputConstraint.JsonSchema(name, description, schema, strict) ->
            tagged
                "json_schema"
                ([ "name", DStr name ]
                 @ optMember "description" DStr description
                 @ [ "schema", schema; "strict", DBool strict ])
        | OutputConstraint.StrictJsonSchema(schemaName, maxDepth, schema) ->
            tagged "strict_json_schema" [
                "schemaName", DStr schemaName
                "maxDepth", encodeInt maxDepth
                "schema", encodeJVal schema
            ]
        | OutputConstraint.Grammar(syntax, definition) ->
            tagged "grammar" [ "syntax", DStr syntax; "definition", DStr definition ]
        | OutputConstraint.GbnfGrammar grammar -> tagged "gbnf_grammar" [ "grammar", DStr grammar ]
        | OutputConstraint.XGrammar grammar -> tagged "xgrammar" [ "grammar", DStr grammar ]
        | OutputConstraint.LlGuidance grammar -> tagged "llguidance" [ "grammar", DStr grammar ]
        | OutputConstraint.StructuralTag(beginTag, endTag, schema) ->
            tagged "structural_tag" [
                "beginTag", DStr beginTag
                "endTag", DStr endTag
                "schema", encodeJVal schema
            ]
        | OutputConstraint.Unknown raw -> encodeUnknown outputConstraintTags raw

    let decodeOutputConstraint: JDocDecoder<OutputConstraint> =
        decodeOpenUnion
            [
                "json_object", JDocDecoder.succeed OutputConstraint.JsonObject
                "json_schema",
                JDocDecoder.field "name" JDocDecoder.str
                |> JDocDecoder.bind (fun name ->
                    JDocDecoder.optField "description" JDocDecoder.str
                    |> JDocDecoder.bind (fun description ->
                        JDocDecoder.field "schema" JDocDecoder.json
                        |> JDocDecoder.bind (fun schema ->
                            JDocDecoder.fieldOr "strict" true JDocDecoder.bool
                            |> JDocDecoder.map (fun strict ->
                                OutputConstraint.JsonSchema(name, description, schema, strict)))))
                "strict_json_schema",
                JDocDecoder.field "schemaName" JDocDecoder.str
                |> JDocDecoder.bind (fun schemaName ->
                    JDocDecoder.field "maxDepth" JDocDecoder.int
                    |> JDocDecoder.bind (fun maxDepth ->
                        JDocDecoder.field "schema" decodeJVal
                        |> JDocDecoder.map (fun schema ->
                            OutputConstraint.StrictJsonSchema(schemaName, maxDepth, schema))))
                "grammar",
                JDocDecoder.pair
                    (JDocDecoder.field "syntax" JDocDecoder.str)
                    (JDocDecoder.field "definition" JDocDecoder.str)
                    (fun syntax definition -> OutputConstraint.Grammar(syntax, definition))
                "gbnf_grammar",
                JDocDecoder.field "grammar" JDocDecoder.str
                |> JDocDecoder.map OutputConstraint.GbnfGrammar
                "xgrammar",
                JDocDecoder.field "grammar" JDocDecoder.str
                |> JDocDecoder.map OutputConstraint.XGrammar
                "llguidance",
                JDocDecoder.field "grammar" JDocDecoder.str
                |> JDocDecoder.map OutputConstraint.LlGuidance
                "structural_tag",
                JDocDecoder.field "beginTag" JDocDecoder.str
                |> JDocDecoder.bind (fun beginTag ->
                    JDocDecoder.field "endTag" JDocDecoder.str
                    |> JDocDecoder.bind (fun endTag ->
                        JDocDecoder.field "schema" decodeJVal
                        |> JDocDecoder.map (fun schema -> OutputConstraint.StructuralTag(beginTag, endTag, schema))))
            ]
            OutputConstraint.Unknown

    let encodeCallOptions (options: CallOptions) : JDoc =
        DObj(
            optMember "model" DStr options.Model
            @ optMember "maxTokens" encodeInt options.MaxTokens
            @ optMember "temperature" encodeFloat options.Temperature
            @ optMember "effort" encodeEffortLevel options.Effort
            @ optMember "thinking" encodeThinkingMode options.Thinking
            @ [ "cacheHints", DArr(options.CacheHints |> List.map encodeCacheHint) ]
            @ optMember "toolChoice" encodeToolChoice options.ToolChoice
            @ optMember "responseSchema" encodeOutputConstraint options.ResponseSchema
            @ [ "stopSequences", DArr(options.StopSequences |> List.map DStr) ]
        )

    let decodeCallOptions: JDocDecoder<CallOptions> =
        JDocDecoder.optField "model" JDocDecoder.str
        |> JDocDecoder.bind (fun model ->
            JDocDecoder.optField "maxTokens" JDocDecoder.int
            |> JDocDecoder.bind (fun maxTokens ->
                JDocDecoder.optField "temperature" JDocDecoder.float
                |> JDocDecoder.bind (fun temperature ->
                    JDocDecoder.optField "effort" decodeEffortLevel
                    |> JDocDecoder.bind (fun effort ->
                        JDocDecoder.optField "thinking" decodeThinkingMode
                        |> JDocDecoder.bind (fun thinking ->
                            JDocDecoder.fieldOr "cacheHints" [] (JDocDecoder.list decodeCacheHint)
                            |> JDocDecoder.bind (fun cacheHints ->
                                JDocDecoder.optField "toolChoice" decodeToolChoice
                                |> JDocDecoder.bind (fun toolChoice ->
                                    JDocDecoder.optField "responseSchema" decodeOutputConstraint
                                    |> JDocDecoder.bind (fun responseSchema ->
                                        JDocDecoder.fieldOr
                                            "stopSequences"
                                            []
                                            (JDocDecoder.list JDocDecoder.str)
                                        |> JDocDecoder.map (fun stopSequences -> {
                                            Model = model
                                            MaxTokens = maxTokens
                                            Temperature = temperature
                                            Effort = effort
                                            Thinking = thinking
                                            CacheHints = cacheHints
                                            ToolChoice = toolChoice
                                            ResponseSchema = responseSchema
                                            StopSequences = stopSequences
                                        })))))))))

    let encodeModelOverrideOutcome (outcome: ModelOverrideOutcome) : JDoc =
        match outcome with
        | ModelOverrideOutcome.ConfiguredModel model -> tagged "configured" [ "model", DStr model ]
        | ModelOverrideOutcome.OverrideHonoured model -> tagged "override_honoured" [ "model", DStr model ]
        | ModelOverrideOutcome.OverrideFellBack(requested, served, reason) ->
            tagged "override_fell_back" [ "requested", DStr requested; "served", DStr served; "reason", DStr reason ]

    let decodeModelOverrideOutcome: JDocDecoder<ModelOverrideOutcome> =
        JDocDecoder.tagDispatch Discriminator [
            "configured",
            JDocDecoder.field "model" JDocDecoder.str
            |> JDocDecoder.map ModelOverrideOutcome.ConfiguredModel
            "override_honoured",
            JDocDecoder.field "model" JDocDecoder.str
            |> JDocDecoder.map ModelOverrideOutcome.OverrideHonoured
            "override_fell_back",
            JDocDecoder.field "requested" JDocDecoder.str
            |> JDocDecoder.bind (fun requested ->
                JDocDecoder.field "served" JDocDecoder.str
                |> JDocDecoder.bind (fun served ->
                    JDocDecoder.field "reason" JDocDecoder.str
                    |> JDocDecoder.map (fun reason ->
                        ModelOverrideOutcome.OverrideFellBack(requested, served, reason))))
        ]

    let encodeCallRequest (request: CallRequest) : JDoc =
        DObj [
            "system", DArr(request.System |> List.map encodeContentBlock)
            "messages", DArr(request.Messages |> List.map encodeMessage)
            "tools", DArr(request.Tools |> List.map encodeToolDefinition)
            "options", encodeCallOptions request.Options
        ]

    let decodeCallRequest: JDocDecoder<CallRequest> =
        JDocDecoder.fieldOr "system" [] (JDocDecoder.list decodeContentBlock)
        |> JDocDecoder.bind (fun system ->
            JDocDecoder.field "messages" (JDocDecoder.list decodeMessage)
            |> JDocDecoder.bind (fun messages ->
                JDocDecoder.fieldOr "tools" [] (JDocDecoder.list decodeToolDefinition)
                |> JDocDecoder.bind (fun tools ->
                    JDocDecoder.field "options" decodeCallOptions
                    |> JDocDecoder.map (fun options -> {
                        System = system
                        Messages = messages
                        Tools = tools
                        Options = options
                    }))))

    let encodeCallResponse (response: CallResponse) : JDoc =
        DObj(
            optMember "model" DStr response.Model
            @ [
                "content", DArr(response.Content |> List.map encodeContentBlock)
                "stopReason", encodeStopReason response.StopReason
            ]
            @ optMember "usage" encodeUsage response.Usage
            @ optMember "modelOutcome" encodeModelOverrideOutcome response.ModelOutcome
        )

    let decodeCallResponse: JDocDecoder<CallResponse> =
        JDocDecoder.optField "model" JDocDecoder.str
        |> JDocDecoder.bind (fun model ->
            JDocDecoder.field "content" (JDocDecoder.list decodeContentBlock)
            |> JDocDecoder.bind (fun content ->
                JDocDecoder.field "stopReason" decodeStopReason
                |> JDocDecoder.bind (fun stopReason ->
                    JDocDecoder.optField "usage" decodeUsage
                    |> JDocDecoder.bind (fun usage ->
                        JDocDecoder.optField "modelOutcome" decodeModelOverrideOutcome
                        |> JDocDecoder.map (fun outcome -> {
                            Model = model
                            Content = content
                            StopReason = stopReason
                            Usage = usage
                            ModelOutcome = outcome
                        })))))

    // ---- Capabilities ----

    let private providerFamilyTags =
        Set.ofList [ "anthropic"; "openai"; "google"; "openai_compatible" ]

    let encodeProviderFamily (family: ProviderFamily) : JDoc =
        match family with
        | ProviderFamily.Anthropic -> tagged "anthropic" []
        | ProviderFamily.OpenAI -> tagged "openai" []
        | ProviderFamily.Google -> tagged "google" []
        | ProviderFamily.OpenAICompatible providerId -> tagged "openai_compatible" [ "providerId", DStr providerId ]
        | ProviderFamily.Unknown raw -> encodeUnknown providerFamilyTags raw

    let decodeProviderFamily: JDocDecoder<ProviderFamily> =
        decodeOpenUnion
            [
                "anthropic", JDocDecoder.succeed ProviderFamily.Anthropic
                "openai", JDocDecoder.succeed ProviderFamily.OpenAI
                "google", JDocDecoder.succeed ProviderFamily.Google
                "openai_compatible",
                JDocDecoder.field "providerId" JDocDecoder.str
                |> JDocDecoder.map ProviderFamily.OpenAICompatible
            ]
            ProviderFamily.Unknown

    let private apiSurfaceTags =
        Set.ofList [
            "anthropic_messages"
            "openai_chat_completions"
            "openai_responses"
            "gemini_generate_content"
            "openai_embeddings"
            "gemini_embeddings"
        ]

    let encodeApiSurface (surface: ApiSurface) : JDoc =
        match surface with
        | ApiSurface.AnthropicMessages -> tagged "anthropic_messages" []
        | ApiSurface.OpenAIChatCompletions -> tagged "openai_chat_completions" []
        | ApiSurface.OpenAIResponses -> tagged "openai_responses" []
        | ApiSurface.GeminiGenerateContent -> tagged "gemini_generate_content" []
        | ApiSurface.OpenAIEmbeddings -> tagged "openai_embeddings" []
        | ApiSurface.GeminiEmbeddings -> tagged "gemini_embeddings" []
        | ApiSurface.Unknown raw -> encodeUnknown apiSurfaceTags raw

    let decodeApiSurface: JDocDecoder<ApiSurface> =
        decodeOpenUnion
            [
                "anthropic_messages", JDocDecoder.succeed ApiSurface.AnthropicMessages
                "openai_chat_completions", JDocDecoder.succeed ApiSurface.OpenAIChatCompletions
                "openai_responses", JDocDecoder.succeed ApiSurface.OpenAIResponses
                "gemini_generate_content", JDocDecoder.succeed ApiSurface.GeminiGenerateContent
                "openai_embeddings", JDocDecoder.succeed ApiSurface.OpenAIEmbeddings
                "gemini_embeddings", JDocDecoder.succeed ApiSurface.GeminiEmbeddings
            ]
            ApiSurface.Unknown

    let encodeModality (modality: Modality) : JDoc = DStr(Modality.toWire modality)

    let decodeModality: JDocDecoder<Modality> =
        JDocDecoder.str |> JDocDecoder.map Modality.ofWire

    let private structuredOutputTags =
        Set.ofList [
            "unsupported"
            "json_mode_only"
            "strict_json_schema"
            "grammar_and_json_schema"
        ]

    let encodeStructuredOutputSupport (support: StructuredOutputSupport) : JDoc =
        match support with
        | StructuredOutputSupport.Unsupported -> tagged "unsupported" []
        | StructuredOutputSupport.JsonModeOnly -> tagged "json_mode_only" []
        | StructuredOutputSupport.StrictJsonSchema -> tagged "strict_json_schema" []
        | StructuredOutputSupport.GrammarAndJsonSchema -> tagged "grammar_and_json_schema" []
        | StructuredOutputSupport.Unknown raw -> encodeUnknown structuredOutputTags raw

    let decodeStructuredOutputSupport: JDocDecoder<StructuredOutputSupport> =
        decodeOpenUnion
            [
                "unsupported", JDocDecoder.succeed StructuredOutputSupport.Unsupported
                "json_mode_only", JDocDecoder.succeed StructuredOutputSupport.JsonModeOnly
                "strict_json_schema", JDocDecoder.succeed StructuredOutputSupport.StrictJsonSchema
                "grammar_and_json_schema", JDocDecoder.succeed StructuredOutputSupport.GrammarAndJsonSchema
            ]
            StructuredOutputSupport.Unknown

    let private grammarSupportTags =
        Set.ofList [
            "strict_json_schema"
            "tool_schema_only"
            "gbnf_grammar"
            "xgrammar"
            "llguidance"
        ]

    let encodeGrammarSupport (support: GrammarSupport) : JDoc =
        match support with
        | GrammarSupport.StrictJsonSchema maxDepth -> tagged "strict_json_schema" [ "maxDepth", encodeInt maxDepth ]
        | GrammarSupport.ToolSchemaOnly -> tagged "tool_schema_only" []
        | GrammarSupport.GbnfGrammar -> tagged "gbnf_grammar" []
        | GrammarSupport.XGrammar -> tagged "xgrammar" []
        | GrammarSupport.LlGuidance -> tagged "llguidance" []
        | GrammarSupport.Unknown raw -> encodeUnknown grammarSupportTags raw

    let decodeGrammarSupport: JDocDecoder<GrammarSupport> =
        decodeOpenUnion
            [
                "strict_json_schema",
                JDocDecoder.field "maxDepth" JDocDecoder.int
                |> JDocDecoder.map GrammarSupport.StrictJsonSchema
                "tool_schema_only", JDocDecoder.succeed GrammarSupport.ToolSchemaOnly
                "gbnf_grammar", JDocDecoder.succeed GrammarSupport.GbnfGrammar
                "xgrammar", JDocDecoder.succeed GrammarSupport.XGrammar
                "llguidance", JDocDecoder.succeed GrammarSupport.LlGuidance
            ]
            GrammarSupport.Unknown

    let encodeModelCapabilities (caps: ModelCapabilities) : JDoc =
        DObj [
            "provider", encodeProviderFamily caps.Provider
            "modelId", DStr caps.ModelId
            "apiSurface", encodeApiSurface caps.ApiSurface
            "contextWindowTokens", encodeInt caps.ContextWindowTokens
            "maxOutputTokens", encodeInt caps.MaxOutputTokens
            "inputModalities", DArr(caps.InputModalities |> List.map encodeModality)
            "outputModalities", DArr(caps.OutputModalities |> List.map encodeModality)
            "supportsStreaming", DBool caps.SupportsStreaming
            "supportsToolUse", DBool caps.SupportsToolUse
            "supportsParallelToolCalls", DBool caps.SupportsParallelToolCalls
            "supportsPromptCaching", DBool caps.SupportsPromptCaching
            "supportsThinking", DBool caps.SupportsThinking
            "supportsEffort", DBool caps.SupportsEffort
            "structuredOutput", encodeStructuredOutputSupport caps.StructuredOutput
            "grammarSupport", DArr(caps.GrammarSupport |> List.map encodeGrammarSupport)
        ]

    let decodeModelCapabilities: JDocDecoder<ModelCapabilities> =
        JDocDecoder.field "provider" decodeProviderFamily
        |> JDocDecoder.bind (fun provider ->
            JDocDecoder.field "modelId" JDocDecoder.str
            |> JDocDecoder.bind (fun modelId ->
                JDocDecoder.field "apiSurface" decodeApiSurface
                |> JDocDecoder.bind (fun apiSurface ->
                    JDocDecoder.field "contextWindowTokens" JDocDecoder.int
                    |> JDocDecoder.bind (fun contextWindow ->
                        JDocDecoder.field "maxOutputTokens" JDocDecoder.int
                        |> JDocDecoder.bind (fun maxOutput ->
                            JDocDecoder.field "inputModalities" (JDocDecoder.list decodeModality)
                            |> JDocDecoder.bind (fun inputModalities ->
                                JDocDecoder.field "outputModalities" (JDocDecoder.list decodeModality)
                                |> JDocDecoder.bind (fun outputModalities ->
                                    JDocDecoder.field "supportsStreaming" JDocDecoder.bool
                                    |> JDocDecoder.bind (fun streaming ->
                                        JDocDecoder.field "supportsToolUse" JDocDecoder.bool
                                        |> JDocDecoder.bind (fun toolUse ->
                                            JDocDecoder.field "supportsParallelToolCalls" JDocDecoder.bool
                                            |> JDocDecoder.bind (fun parallelTools ->
                                                JDocDecoder.field "supportsPromptCaching" JDocDecoder.bool
                                                |> JDocDecoder.bind (fun caching ->
                                                    JDocDecoder.field "supportsThinking" JDocDecoder.bool
                                                    |> JDocDecoder.bind (fun thinking ->
                                                        JDocDecoder.field "supportsEffort" JDocDecoder.bool
                                                        |> JDocDecoder.bind (fun effort ->
                                                            JDocDecoder.field
                                                                "structuredOutput"
                                                                decodeStructuredOutputSupport
                                                            |> JDocDecoder.bind (fun structured ->
                                                                JDocDecoder.fieldOr
                                                                    "grammarSupport"
                                                                    []
                                                                    (JDocDecoder.list decodeGrammarSupport)
                                                                |> JDocDecoder.map (fun grammarSupport -> {
                                                                    Provider = provider
                                                                    ModelId = modelId
                                                                    ApiSurface = apiSurface
                                                                    ContextWindowTokens = contextWindow
                                                                    MaxOutputTokens = maxOutput
                                                                    InputModalities = inputModalities
                                                                    OutputModalities = outputModalities
                                                                    SupportsStreaming = streaming
                                                                    SupportsToolUse = toolUse
                                                                    SupportsParallelToolCalls =
                                                                        parallelTools
                                                                    SupportsPromptCaching = caching
                                                                    SupportsThinking = thinking
                                                                    SupportsEffort = effort
                                                                    StructuredOutput = structured
                                                                    GrammarSupport = grammarSupport
                                                                })))))))))))))))

    // ---- Closed StreamEvent & EventFrame ----

    let encodeStreamEvent (event: StreamEvent) : JDoc =
        match event with
        | StreamEvent.TextDelta(index, text) -> tagged "text_delta" [ "index", encodeInt index; "text", DStr text ]
        | StreamEvent.ToolUseStart(index, id, name) ->
            tagged "tool_use_start" [ "index", encodeInt index; "id", DStr id; "name", DStr name ]
        | StreamEvent.ToolInputDelta(index, partialJson) ->
            tagged "tool_input_delta" [ "index", encodeInt index; "partialJson", DStr partialJson ]
        | StreamEvent.ThinkingDelta(index, text, signature) ->
            tagged
                "thinking_delta"
                ([ "index", encodeInt index; "text", DStr text ]
                 @ optMember "signature" DStr signature)
        | StreamEvent.UsageDelta usage -> tagged "usage_delta" [ "usage", encodeUsage usage ]
        | StreamEvent.MessageStop stopReason -> tagged "message_stop" [ "stopReason", encodeStopReason stopReason ]
        | StreamEvent.StreamError error -> tagged "stream_error" [ "error", encodeProviderError error ]

    let decodeStreamEvent: JDocDecoder<StreamEvent> =
        JDocDecoder.tagDispatch Discriminator [
            "text_delta",
            JDocDecoder.pair
                (JDocDecoder.field "index" JDocDecoder.int)
                (JDocDecoder.field "text" JDocDecoder.str)
                (fun idx text -> StreamEvent.TextDelta(idx, text))
            "tool_use_start",
            JDocDecoder.field "index" JDocDecoder.int
            |> JDocDecoder.bind (fun idx ->
                JDocDecoder.field "id" JDocDecoder.str
                |> JDocDecoder.bind (fun id ->
                    JDocDecoder.field "name" JDocDecoder.str
                    |> JDocDecoder.map (fun name -> StreamEvent.ToolUseStart(idx, id, name))))
            "tool_input_delta",
            JDocDecoder.pair
                (JDocDecoder.field "index" JDocDecoder.int)
                (JDocDecoder.field "partialJson" JDocDecoder.str)
                (fun idx partialJson -> StreamEvent.ToolInputDelta(idx, partialJson))
            "thinking_delta",
            JDocDecoder.field "index" JDocDecoder.int
            |> JDocDecoder.bind (fun idx ->
                JDocDecoder.field "text" JDocDecoder.str
                |> JDocDecoder.bind (fun text ->
                    JDocDecoder.optField "signature" JDocDecoder.str
                    |> JDocDecoder.map (fun sigOpt -> StreamEvent.ThinkingDelta(idx, text, sigOpt))))
            "usage_delta", JDocDecoder.field "usage" decodeUsage |> JDocDecoder.map StreamEvent.UsageDelta
            "message_stop",
            JDocDecoder.field "stopReason" decodeStopReason
            |> JDocDecoder.map StreamEvent.MessageStop
            "stream_error",
            JDocDecoder.field "error" decodeProviderError
            |> JDocDecoder.map StreamEvent.StreamError
        ]

    let encodeEventFrame (frame: EventFrame) : JDoc =
        DObj(
            optMember "event" DStr frame.Event
            @ [ "data", DStr frame.Data ]
            @ optMember "id" DStr frame.Id
            @ optMember "retryMs" encodeInt64 frame.RetryMs
        )

    let decodeEventFrame: JDocDecoder<EventFrame> =
        JDocDecoder.optField "event" JDocDecoder.str
        |> JDocDecoder.bind (fun eventOpt ->
            JDocDecoder.field "data" JDocDecoder.str
            |> JDocDecoder.bind (fun data ->
                JDocDecoder.optField "id" JDocDecoder.str
                |> JDocDecoder.bind (fun idOpt ->
                    JDocDecoder.optField "retryMs" decodeInt64
                    |> JDocDecoder.map (fun retryMs -> {
                        Event = eventOpt
                        Data = data
                        Id = idOpt
                        RetryMs = retryMs
                    }))))

    // ---- Embeddings ----

    let encodeEmbeddingVersion (version: EmbeddingVersion) : JDoc =
        DObj [
            "providerId", DStr version.ProviderId
            "modelId", DStr version.ModelId
            "dimensions", encodeInt version.Dimensions
        ]

    let decodeEmbeddingVersion: JDocDecoder<EmbeddingVersion> =
        JDocDecoder.field "providerId" JDocDecoder.str
        |> JDocDecoder.bind (fun providerId ->
            JDocDecoder.field "modelId" JDocDecoder.str
            |> JDocDecoder.bind (fun modelId ->
                JDocDecoder.field "dimensions" JDocDecoder.int
                |> JDocDecoder.andThen (fun dims ->
                    if dims <= 0 then
                        Error(RootDecodeCode.OutOfRange, "a positive embedding dimension", string dims)
                    else
                        Ok {
                            ProviderId = providerId
                            ModelId = modelId
                            Dimensions = dims
                        })))

    let encodeEmbeddingRequest (request: EmbeddingRequest) : JDoc =
        DObj(
            [ "model", DStr request.Model; "inputs", DArr(request.Inputs |> List.map DStr) ]
            @ optMember "dimensions" encodeInt request.Dimensions
        )

    let decodeEmbeddingRequest: JDocDecoder<EmbeddingRequest> =
        JDocDecoder.field "model" JDocDecoder.str
        |> JDocDecoder.bind (fun model ->
            JDocDecoder.field "inputs" (JDocDecoder.list JDocDecoder.str)
            |> JDocDecoder.bind (fun inputs ->
                JDocDecoder.optField "dimensions" JDocDecoder.int
                |> JDocDecoder.map (fun dims -> {
                    Model = model
                    Inputs = inputs
                    Dimensions = dims
                })))

    let encodeEmbeddingVector (vector: EmbeddingVector) : JDoc =
        DObj [
            "index", encodeInt vector.Index
            "values", DArr(vector.Values |> Array.toList |> List.map encodeFloat32)
        ]

    let decodeEmbeddingVector: JDocDecoder<EmbeddingVector> =
        JDocDecoder.pair
            (JDocDecoder.field "index" JDocDecoder.int)
            (JDocDecoder.field "values" (JDocDecoder.list JDocDecoder.float))
            (fun idx values -> {
                Index = idx
                Values = values |> List.map float32 |> List.toArray
            })

    let encodeEmbeddingResponse (response: EmbeddingResponse) : JDoc =
        DObj(
            [
                "version", encodeEmbeddingVersion response.Version
                "vectors", DArr(response.Vectors |> List.map encodeEmbeddingVector)
            ]
            @ optMember "usage" encodeUsage response.Usage
        )

    let decodeEmbeddingResponse: JDocDecoder<EmbeddingResponse> =
        JDocDecoder.field "version" decodeEmbeddingVersion
        |> JDocDecoder.bind (fun version ->
            JDocDecoder.field "vectors" (JDocDecoder.list decodeEmbeddingVector)
            |> JDocDecoder.bind (fun vectors ->
                JDocDecoder.optField "usage" decodeUsage
                |> JDocDecoder.map (fun usage -> {
                    Version = version
                    Vectors = vectors
                    Usage = usage
                })))

    // ---- JSON text read / write helpers ----

    /// Write any typed value to compact JSON text via its `JDoc` encoder and `JDoc.tryWrite`.
    let writeJsonWith (encode: 'T -> JDoc) (value: 'T) : Result<string, DecodeError> = JDoc.tryWrite (encode value)

    /// Read any typed value from JSON text under `limits` via `JDocDecoder.read`.
    let readJsonWithLimits (limits: JsonLimits) (decoder: JDocDecoder<'T>) (json: string) : Result<'T, DecodeError> =
        JDocDecoder.read limits decoder json

    /// Read any typed value from JSON text under `defaultLimits`.
    let readJsonWith (decoder: JDocDecoder<'T>) (json: string) : Result<'T, DecodeError> =
        JDocDecoder.read defaultLimits decoder json
