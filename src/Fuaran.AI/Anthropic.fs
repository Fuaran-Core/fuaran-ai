// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

namespace Fuaran.AI

open System
open Fuaran.Core
open Fuaran.AI.AiWireHelpers

/// Pure, immutable wire and Server-Sent Events (SSE) mappings for the Anthropic Messages API (`POST /v1/messages`).
[<RequireQualifiedAccess>]
module Anthropic =

    [<Literal>]
    let DefaultBaseUrl = "https://api.anthropic.com"

    [<Literal>]
    let MessagesPath = "/v1/messages"

    [<Literal>]
    let DefaultApiVersion = "2023-06-01"

    [<Literal>]
    let DefaultMaxTokens = 4096

    /// Resolve the full Messages API endpoint URL against a configurable `baseUrl`.
    let messagesUrl (baseUrl: string) : string =
        joinV1Url DefaultBaseUrl baseUrl MessagesPath

    let private cacheControlOf (hint: CacheHint) : JDoc =
        match hint.TtlSeconds with
        | Some ttl when ttl >= 3600 -> DObj [ "type", DStr "ephemeral"; "ttl", DStr "1h" ]
        | _ -> DObj [ "type", DStr "ephemeral" ]

    let private withCacheControl (hint: CacheHint) (doc: JDoc) : JDoc =
        match doc with
        | DObj fields ->
            let filtered = fields |> List.filter (fun (k, _) -> k <> "cache_control")
            DObj(filtered @ [ "cache_control", cacheControlOf hint ])
        | other -> other

    let private tryHintFor (target: CacheTarget) (hints: CacheHint list) : CacheHint option =
        hints |> List.filter (fun h -> h.Target = target) |> List.tryLast

    let private encodeImageSource (source: ImageSource) : JDoc =
        match source with
        | ImageSource.Base64(mediaType, data) ->
            DObj [ "type", DStr "base64"; "media_type", DStr mediaType; "data", DStr data ]
        | ImageSource.Url(_, url) -> DObj [ "type", DStr "url"; "url", DStr url ]
        | ImageSource.Unknown raw -> raw

    let private encodeToolResultContent (content: ToolResultContent) : JDoc =
        match content with
        | ToolResultContent.Text text -> DStr text
        | ToolResultContent.Json value -> DStr(writeCompact value)
        | ToolResultContent.Unknown raw -> raw

    let private encodeContentBlock (block: ContentBlock) : JDoc =
        match block with
        | ContentBlock.Text text -> DObj [ "type", DStr "text"; "text", DStr text ]
        | ContentBlock.Image source -> DObj [ "type", DStr "image"; "source", encodeImageSource source ]
        | ContentBlock.ToolUse(id, name, input) ->
            DObj [ "type", DStr "tool_use"; "id", DStr id; "name", DStr name; "input", input ]
        | ContentBlock.ToolResult(toolUseId, _, content, isError) ->
            DObj(
                [
                    "type", DStr "tool_result"
                    "tool_use_id", DStr toolUseId
                    "content", encodeToolResultContent content
                ]
                @ (if isError then [ "is_error", DBool true ] else [])
            )
        | ContentBlock.Thinking(text, sigOpt) ->
            DObj(
                [ "type", DStr "thinking"; "thinking", DStr text ]
                @ optField "signature" DStr sigOpt
            )
        | ContentBlock.RedactedThinking data -> DObj [ "type", DStr "redacted_thinking"; "data", DStr data ]
        | ContentBlock.GovernedBlock(summary, _payload, provenance) ->
            DObj [ "type", DStr "text"; "text", DStr(governedSafeText summary provenance) ]
        | ContentBlock.Unknown raw -> raw

    let private encodeToolDefinition (tool: ToolDefinition) : JDoc =
        DObj(
            [
                "name", DStr tool.Name
                "description", DStr tool.Description
                "input_schema", tool.InputSchema
            ]
            @ optField "strict" DBool tool.Strict
        )

    let private encodeToolChoice (choice: ToolChoice) : JDoc =
        match choice with
        | ToolChoice.Auto -> DObj [ "type", DStr "auto" ]
        | ToolChoice.Any -> DObj [ "type", DStr "any" ]
        | ToolChoice.None -> DObj [ "type", DStr "none" ]
        | ToolChoice.Specific toolName -> DObj [ "type", DStr "tool"; "name", DStr toolName ]
        | ToolChoice.Unknown raw -> raw

    let private encodeThinkingMode (mode: ThinkingMode) : Result<JDoc, ProviderError> =
        match mode with
        | ThinkingMode.Disabled -> Ok(DObj [ "type", DStr "disabled" ])
        | ThinkingMode.Adaptive -> Ok(DObj [ "type", DStr "adaptive" ])
        | ThinkingMode.Budgeted budgetTokens when budgetTokens > 0 ->
            Ok(DObj [ "type", DStr "enabled"; "budget_tokens", encodeInt budgetTokens ])
        | ThinkingMode.Budgeted budgetTokens ->
            Error(
                ProviderError.Configuration(
                    sprintf "Anthropic ThinkingMode.Budgeted requires a positive budget (got %d)." budgetTokens
                )
            )
        | ThinkingMode.Unknown raw -> Ok raw

    let private encodeOutputFormat (constraintSpec: OutputConstraint) : Result<JDoc, ProviderError> =
        match constraintSpec with
        | OutputConstraint.JsonObject -> Ok(DObj [ "type", DStr "json_object" ])
        | OutputConstraint.JsonSchema(name, descOpt, schema, strict) ->
            Ok(
                DObj(
                    [ "type", DStr "json_schema"; "name", DStr name ]
                    @ optField "description" DStr descOpt
                    @ [ "schema", schema; "strict", DBool strict ]
                )
            )
        | OutputConstraint.StrictJsonSchema(schemaName, maxDepth, schema) ->
            toAnthropicStrictSchemaDoc maxDepth schema
            |> Result.map (fun schemaDoc ->
                DObj [
                    "type", DStr "json_schema"
                    "name", DStr schemaName
                    "schema", schemaDoc
                    "strict", DBool true
                ])
        | OutputConstraint.Grammar(syntax, _) ->
            Error(
                ProviderError.SchemaUnsupported(
                    "grammar:" + syntax,
                    "Anthropic Messages API does not support formal grammar output constraints."
                )
            )
        | OutputConstraint.GbnfGrammar _ ->
            Error(
                ProviderError.SchemaUnsupported(
                    "grammar:gbnf",
                    "Anthropic Messages API does not support GBNF grammar output constraints."
                )
            )
        | OutputConstraint.XGrammar _ ->
            Error(
                ProviderError.SchemaUnsupported(
                    "grammar:xgrammar",
                    "Anthropic Messages API does not support XGrammar output constraints."
                )
            )
        | OutputConstraint.LlGuidance _ ->
            Error(
                ProviderError.SchemaUnsupported(
                    "grammar:llguidance",
                    "Anthropic Messages API does not support LLGuidance output constraints."
                )
            )
        | OutputConstraint.StructuralTag _ ->
            Error(
                ProviderError.SchemaUnsupported(
                    "structural_tag",
                    "Anthropic Messages API does not support structural_tag output constraints."
                )
            )
        | OutputConstraint.Unknown raw -> Ok raw

    /// Build an Anthropic `/v1/messages` request payload with an optional fallback `defaultModel` and `stream` toggle.
    let buildRequestWith
        (defaultModel: string option)
        (stream: bool)
        (request: CallRequest)
        : Result<JDoc, ProviderError> =
        match resolveModel defaultModel request.Options with
        | Error err -> Error err
        | Ok model ->
            let maxTokens = Option.defaultValue DefaultMaxTokens request.Options.MaxTokens

            if maxTokens <= 0 then
                Error(ProviderError.Configuration(sprintf "Anthropic max_tokens must be positive (got %d)." maxTokens))
            else
                let thinkingResult =
                    match request.Options.Thinking with
                    | None -> Ok None
                    | Some mode -> encodeThinkingMode mode |> Result.map Some

                let formatResult =
                    match request.Options.ResponseSchema with
                    | None -> Ok None
                    | Some spec -> encodeOutputFormat spec |> Result.map Some

                match thinkingResult, formatResult with
                | Error err, _ -> Error err
                | _, Error err -> Error err
                | Ok thinkingOpt, Ok formatOpt ->
                    let hints = request.Options.CacheHints

                    let systemField =
                        if request.System.IsEmpty then
                            []
                        else
                            let blocks =
                                request.System
                                |> List.mapi (fun idx block ->
                                    let encoded = encodeContentBlock block

                                    match tryHintFor (CacheTarget.SystemBlock idx) hints with
                                    | Some hint -> withCacheControl hint encoded
                                    | None -> encoded)

                            [ "system", DArr blocks ]

                    let messagesJson =
                        request.Messages
                        |> List.mapi (fun msgIdx msg ->
                            let contentBlocks =
                                msg.Content
                                |> List.mapi (fun blkIdx block ->
                                    let encoded = encodeContentBlock block

                                    match tryHintFor (CacheTarget.MessageBlock(msgIdx, blkIdx)) hints with
                                    | Some hint -> withCacheControl hint encoded
                                    | None -> encoded)

                            DObj [ "role", DStr(MessageRole.toWire msg.Role); "content", DArr contentBlocks ])

                    let toolsField =
                        if request.Tools.IsEmpty then
                            []
                        else
                            let lastIdx = request.Tools.Length - 1
                            let toolsHint = tryHintFor CacheTarget.Tools hints

                            let encodedTools =
                                request.Tools
                                |> List.mapi (fun idx tool ->
                                    let encoded = encodeToolDefinition tool

                                    match toolsHint with
                                    | Some hint when idx = lastIdx -> withCacheControl hint encoded
                                    | _ -> encoded)

                            [ "tools", DArr encodedTools ]

                    let outputConfigField =
                        let cfgMembers =
                            optField "effort" (fun e -> DStr(EffortLevel.toWire e)) request.Options.Effort
                            @ optField "format" id formatOpt

                        if cfgMembers.IsEmpty then
                            []
                        else
                            [ "output_config", DObj cfgMembers ]

                    let stopField =
                        if request.Options.StopSequences.IsEmpty then
                            []
                        else
                            [ "stop_sequences", DArr(request.Options.StopSequences |> List.map DStr) ]

                    let streamField = if stream then [ "stream", DBool true ] else []

                    Ok(
                        DObj(
                            [ "model", DStr model; "max_tokens", encodeInt maxTokens ]
                            @ systemField
                            @ [ "messages", DArr messagesJson ]
                            @ toolsField
                            @ optField "tool_choice" encodeToolChoice request.Options.ToolChoice
                            @ optField "temperature" encodeFloat request.Options.Temperature
                            @ optField "thinking" id thinkingOpt
                            @ outputConfigField
                            @ stopField
                            @ streamField
                        )
                    )

    /// Build a non-streaming Anthropic `/v1/messages` request payload.
    let buildRequest (request: CallRequest) : Result<JDoc, ProviderError> = buildRequestWith None false request

    /// Build a streaming Anthropic `/v1/messages` request payload (`"stream": true`).
    let buildStreamRequest (request: CallRequest) : Result<JDoc, ProviderError> = buildRequestWith None true request

    let private tryExtractCacheHint (target: CacheTarget) (doc: JDoc) : CacheHint option =
        match tryField "cache_control" doc with
        | Some(DObj _ as cc) ->
            let ttlOpt =
                match tryStr "ttl" cc with
                | Some "1h" -> Some 3600
                | _ -> None

            Some {
                Target = target
                Scope = CacheScope.Shared
                TtlSeconds = ttlOpt
            }
        | _ -> None

    let private decodeRequestImageSource (sourceDoc: JDoc) : ImageSource =
        match tryStr "type" sourceDoc with
        | Some "base64" ->
            match tryStr "media_type" sourceDoc, tryStr "data" sourceDoc with
            | Some mediaType, Some data -> ImageSource.Base64(mediaType, data)
            | _ -> ImageSource.Unknown sourceDoc
        | Some "url" ->
            match tryStr "url" sourceDoc with
            | Some url -> ImageSource.Url(None, url)
            | None -> ImageSource.Unknown sourceDoc
        | _ -> ImageSource.Unknown sourceDoc

    let private decodeRequestToolResultContent (contentOpt: JDoc option) : ToolResultContent =
        match contentOpt with
        | None
        | Some DNull -> ToolResultContent.Text ""
        | Some(DStr text) -> ToolResultContent.Text text
        | Some(DArr parts as rawArr) ->
            let textParts =
                parts
                |> List.choose (fun item ->
                    if tryStr "type" item = Some "text" then
                        tryStr "text" item
                    else
                        None)

            if not parts.IsEmpty && textParts.Length = parts.Length then
                ToolResultContent.Text(String.concat "\n" textParts)
            else
                ToolResultContent.Unknown rawArr
        | Some(DObj _ as objDoc) -> ToolResultContent.Json objDoc
        | Some other -> ToolResultContent.Unknown other

    let private decodeRequestContentBlock
        (toolNames: Map<string, string>)
        (rawBlock: JDoc)
        : Result<ContentBlock * Map<string, string>, ProviderError> =
        let blockDoc = stripField "cache_control" rawBlock

        match blockDoc with
        | DObj _ ->
            match tryStr "type" blockDoc with
            | Some "text" ->
                match tryStr "text" blockDoc with
                | Some text -> Ok(ContentBlock.Text text, toolNames)
                | None ->
                    Error(
                        ProviderError.PermanentClient(
                            400,
                            "Anthropic request text block is missing string field 'text'."
                        )
                    )
            | Some "image" ->
                match tryField "source" blockDoc with
                | Some srcDoc -> Ok(ContentBlock.Image(decodeRequestImageSource srcDoc), toolNames)
                | None ->
                    Error(
                        ProviderError.PermanentClient(
                            400,
                            "Anthropic request image block is missing object field 'source'."
                        )
                    )
            | Some "tool_use" ->
                match tryStr "id" blockDoc, tryStr "name" blockDoc with
                | Some id, Some name when not (String.IsNullOrWhiteSpace id) && not (String.IsNullOrWhiteSpace name) ->
                    let inputDoc = tryField "input" blockDoc |> Option.defaultValue (DObj [])
                    Ok(ContentBlock.ToolUse(id, name, inputDoc), Map.add id name toolNames)
                | _ ->
                    Error(
                        ProviderError.PermanentClient(
                            400,
                            "Anthropic request tool_use block requires non-empty 'id' and 'name' strings."
                        )
                    )
            | Some "tool_result" ->
                match tryStr "tool_use_id" blockDoc with
                | Some toolUseId when not (String.IsNullOrWhiteSpace toolUseId) ->
                    let content = decodeRequestToolResultContent (tryField "content" blockDoc)
                    let isError = tryBool "is_error" blockDoc |> Option.defaultValue false
                    let resolvedName = Map.tryFind toolUseId toolNames
                    Ok(ContentBlock.ToolResult(toolUseId, resolvedName, content, isError), toolNames)
                | _ ->
                    Error(
                        ProviderError.PermanentClient(
                            400,
                            "Anthropic request tool_result block requires non-empty 'tool_use_id'."
                        )
                    )
            | Some "thinking" ->
                let text = tryStr "thinking" blockDoc |> Option.defaultValue ""
                let sigOpt = tryStr "signature" blockDoc
                Ok(ContentBlock.Thinking(text, sigOpt), toolNames)
            | Some "redacted_thinking" ->
                match tryStr "data" blockDoc with
                | Some data -> Ok(ContentBlock.RedactedThinking data, toolNames)
                | None ->
                    Error(
                        ProviderError.PermanentClient(
                            400,
                            "Anthropic request redacted_thinking block requires string field 'data'."
                        )
                    )
            | _ -> Ok(ContentBlock.Unknown blockDoc, toolNames)
        | _ -> Error(ProviderError.PermanentClient(400, "Anthropic request content block must be a JSON object."))

    let private decodeRequestToolDefinition (rawTool: JDoc) : Result<ToolDefinition, ProviderError> =
        let toolDoc = stripField "cache_control" rawTool

        match tryStr "name" toolDoc, tryField "input_schema" toolDoc with
        | Some name, Some schema when not (String.IsNullOrWhiteSpace name) ->
            Ok {
                Name = name
                Description = tryStr "description" toolDoc |> Option.defaultValue ""
                InputSchema = schema
                Strict = tryBool "strict" toolDoc
            }
        | _ ->
            Error(
                ProviderError.PermanentClient(
                    400,
                    "Anthropic tool definition requires non-empty 'name' and 'input_schema'."
                )
            )

    let private decodeRequestToolChoice (choiceDoc: JDoc) : ToolChoice =
        match tryStr "type" choiceDoc with
        | Some "auto" -> ToolChoice.Auto
        | Some "any" -> ToolChoice.Any
        | Some "none" -> ToolChoice.None
        | Some "tool" ->
            match tryStr "name" choiceDoc with
            | Some toolName when not (String.IsNullOrWhiteSpace toolName) -> ToolChoice.Specific toolName
            | _ -> ToolChoice.Unknown choiceDoc
        | _ -> ToolChoice.Unknown choiceDoc

    let private decodeRequestThinking (thinkingDoc: JDoc) : Result<ThinkingMode, ProviderError> =
        match tryStr "type" thinkingDoc with
        | Some "disabled" -> Ok ThinkingMode.Disabled
        | Some "adaptive" -> Ok ThinkingMode.Adaptive
        | Some "enabled" ->
            match tryInt "budget_tokens" thinkingDoc with
            | Some budget when budget > 0 -> Ok(ThinkingMode.Budgeted budget)
            | _ ->
                Error(
                    ProviderError.PermanentClient(
                        400,
                        "Anthropic 'thinking.type = enabled' requires a positive integer 'budget_tokens'."
                    )
                )
        | _ -> Ok(ThinkingMode.Unknown thinkingDoc)

    let private decodeRequestOutputFormat (formatDoc: JDoc) : OutputConstraint =
        match tryStr "type" formatDoc with
        | Some "json_object" -> OutputConstraint.JsonObject
        | Some "json_schema" ->
            match tryStr "name" formatDoc, tryField "schema" formatDoc with
            | Some name, Some schema when not (String.IsNullOrWhiteSpace name) ->
                let descOpt = tryStr "description" formatDoc
                let strict = tryBool "strict" formatDoc |> Option.defaultValue false
                OutputConstraint.JsonSchema(name, descOpt, schema, strict)
            | _ -> OutputConstraint.Unknown formatDoc
        | _ -> OutputConstraint.Unknown formatDoc

    /// Decode an outbound Anthropic `/v1/messages` request payload back into a typed `CallRequest`.
    let readRequest (doc: JDoc) : Result<CallRequest, ProviderError> =
        match doc with
        | DObj _ ->
            match tryStr "model" doc with
            | None -> Error(ProviderError.PermanentClient(400, "Anthropic request is missing required 'model' string."))
            | Some rawModel when String.IsNullOrWhiteSpace rawModel ->
                Error(ProviderError.PermanentClient(400, "Anthropic request 'model' must be non-empty."))
            | Some rawModel ->
                let maxTokensRes =
                    match tryField "max_tokens" doc with
                    | None
                    | Some DNull -> Ok None
                    | Some mtDoc ->
                        match asInt mtDoc with
                        | Some n when n > 0 -> Ok(Some n)
                        | _ ->
                            Error(
                                ProviderError.PermanentClient(
                                    400,
                                    "Anthropic request 'max_tokens' must be a positive integer."
                                )
                            )

                let systemRes =
                    match tryField "system" doc with
                    | None
                    | Some DNull -> Ok([], [])
                    | Some(DStr s) -> Ok([ ContentBlock.Text s ], [])
                    | Some(DArr sysItems) ->
                        let rec loop idx accBlocks accHints names rem =
                            match rem with
                            | [] -> Ok(List.rev accBlocks, List.rev accHints)
                            | item :: rest ->
                                let nextHints =
                                    match tryExtractCacheHint (CacheTarget.SystemBlock idx) item with
                                    | Some h -> h :: accHints
                                    | None -> accHints

                                match decodeRequestContentBlock names item with
                                | Error err -> Error err
                                | Ok(blk, nextNames) -> loop (idx + 1) (blk :: accBlocks) nextHints nextNames rest

                        loop 0 [] [] Map.empty sysItems
                    | Some _ ->
                        Error(
                            ProviderError.PermanentClient(
                                400,
                                "Anthropic request 'system' must be a string or an array of content blocks."
                            )
                        )

                let messagesRes =
                    match tryField "messages" doc with
                    | Some(DArr rawMsgs) ->
                        let rec loopMsg msgIdx accMsgs accHints names remMsgs =
                            match remMsgs with
                            | [] -> Ok(List.rev accMsgs, List.rev accHints)
                            | msgDoc :: restMsgs ->
                                match tryStr "role" msgDoc, tryField "content" msgDoc with
                                | None, _ ->
                                    Error(
                                        ProviderError.PermanentClient(
                                            400,
                                            "Anthropic request message is missing 'role' string."
                                        )
                                    )
                                | Some roleStr, Some(DStr text) ->
                                    let msg: Message = {
                                        Role = MessageRole.ofWire roleStr
                                        Content = [ ContentBlock.Text text ]
                                    }

                                    loopMsg (msgIdx + 1) (msg :: accMsgs) accHints names restMsgs
                                | Some roleStr, Some(DArr rawBlocks) ->
                                    let rec loopBlk blkIdx accBlks innerHints innerNames remBlks =
                                        match remBlks with
                                        | [] -> Ok(List.rev accBlks, innerHints, innerNames)
                                        | blkItem :: restBlks ->
                                            let nextHints =
                                                match
                                                    tryExtractCacheHint
                                                        (CacheTarget.MessageBlock(msgIdx, blkIdx))
                                                        blkItem
                                                with
                                                | Some h -> h :: innerHints
                                                | None -> innerHints

                                            match decodeRequestContentBlock innerNames blkItem with
                                            | Error err -> Error err
                                            | Ok(blk, nextNames) ->
                                                loopBlk (blkIdx + 1) (blk :: accBlks) nextHints nextNames restBlks

                                    match loopBlk 0 [] accHints names rawBlocks with
                                    | Error err -> Error err
                                    | Ok(blocks, nextHints, nextNames) ->
                                        let msg: Message = {
                                            Role = MessageRole.ofWire roleStr
                                            Content = blocks
                                        }

                                        loopMsg (msgIdx + 1) (msg :: accMsgs) nextHints nextNames restMsgs
                                | _ ->
                                    Error(
                                        ProviderError.PermanentClient(
                                            400,
                                            "Anthropic request message 'content' must be a string or an array of blocks."
                                        )
                                    )

                        loopMsg 0 [] [] Map.empty rawMsgs
                    | _ ->
                        Error(
                            ProviderError.PermanentClient(
                                400,
                                "Anthropic request is missing required 'messages' array."
                            )
                        )

                let toolsRes =
                    match tryField "tools" doc with
                    | None
                    | Some DNull -> Ok([], [])
                    | Some(DArr rawTools) ->
                        let toolHints =
                            match List.tryLast rawTools with
                            | Some lastTool -> tryExtractCacheHint CacheTarget.Tools lastTool |> Option.toList
                            | None -> []

                        mapResultList decodeRequestToolDefinition rawTools
                        |> Result.map (fun defs -> defs, toolHints)
                    | Some _ ->
                        Error(ProviderError.PermanentClient(400, "Anthropic request 'tools' must be a JSON array."))

                let thinkingRes =
                    match tryField "thinking" doc with
                    | None
                    | Some DNull -> Ok None
                    | Some tDoc -> decodeRequestThinking tDoc |> Result.map Some

                let stopRes =
                    match tryField "stop_sequences" doc with
                    | None
                    | Some DNull -> Ok []
                    | Some(DArr items) ->
                        if items |> List.forall (fun x -> Option.isSome (asString x)) then
                            Ok(items |> List.choose asString)
                        else
                            Error(
                                ProviderError.PermanentClient(
                                    400,
                                    "Anthropic request 'stop_sequences' entries must be strings."
                                )
                            )
                    | Some _ ->
                        Error(
                            ProviderError.PermanentClient(
                                400,
                                "Anthropic request 'stop_sequences' must be an array of strings."
                            )
                        )

                match maxTokensRes, systemRes, messagesRes, toolsRes, thinkingRes, stopRes with
                | Error err, _, _, _, _, _ -> Error err
                | _, Error err, _, _, _, _ -> Error err
                | _, _, Error err, _, _, _ -> Error err
                | _, _, _, Error err, _, _ -> Error err
                | _, _, _, _, Error err, _ -> Error err
                | _, _, _, _, _, Error err -> Error err
                | Ok maxTokOpt,
                  Ok(sysBlocks, sysHints),
                  Ok(msgs, msgHints),
                  Ok(tools, toolHints),
                  Ok thinkingOpt,
                  Ok stopSeqs ->
                    let outputCfgOpt = tryField "output_config" doc

                    let effortOpt =
                        outputCfgOpt |> Option.bind (tryStr "effort") |> Option.map EffortLevel.ofWire

                    let responseSchemaOpt =
                        outputCfgOpt
                        |> Option.bind (tryField "format")
                        |> Option.map decodeRequestOutputFormat

                    let toolChoiceOpt = tryField "tool_choice" doc |> Option.map decodeRequestToolChoice

                    let tempOpt = tryFloat "temperature" doc

                    let options: CallOptions = {
                        Model = Some(rawModel.Trim())
                        MaxTokens = maxTokOpt
                        Temperature = tempOpt
                        Effort = effortOpt
                        Thinking = thinkingOpt
                        CacheHints = sysHints @ msgHints @ toolHints
                        ToolChoice = toolChoiceOpt
                        ResponseSchema = responseSchemaOpt
                        StopSequences = stopSeqs
                    }

                    Ok {
                        System = sysBlocks
                        Messages = msgs
                        Tools = tools
                        Options = options
                    }
        | _ -> Error(ProviderError.PermanentClient(400, "Anthropic request payload must be a JSON object."))

    /// Parse an outbound Anthropic `/v1/messages` JSON text body into a typed `CallRequest`.
    let readRequestJson (json: string) : Result<CallRequest, ProviderError> =
        readDoc "Anthropic request" json |> Result.bind readRequest

    let private mapStopReason (hasToolUse: bool) (rawOpt: string option) : StopReason =
        match rawOpt with
        | Some "end_turn" -> StopReason.EndTurn
        | Some "tool_use" -> StopReason.ToolUse
        | Some "max_tokens" -> StopReason.MaxTokens
        | Some "stop_sequence" -> StopReason.StopSequence
        | Some "pause_turn" -> StopReason.PauseTurn
        | Some "refusal" -> StopReason.ContentFilter
        | Some other -> StopReason.Unknown other
        | None ->
            if hasToolUse then
                StopReason.ToolUse
            else
                StopReason.EndTurn

    let private parseUsage (usageDoc: JDoc) : Usage option =
        match tryInt "input_tokens" usageDoc, tryInt "output_tokens" usageDoc with
        | Some inputTokens, Some outputTokens ->
            let cacheRead = tryInt "cache_read_input_tokens" usageDoc
            let cacheCreation = tryInt "cache_creation_input_tokens" usageDoc

            Some(Usage.create inputTokens outputTokens |> Usage.withCache cacheRead cacheCreation)
        | _ -> None

    let private classifyAnthropicError (errTypeOpt: string option) (message: string) : ProviderError =
        match errTypeOpt with
        | Some "authentication_error"
        | Some "permission_error" -> ProviderError.Authentication(None, message)
        | Some "rate_limit_error" -> ProviderError.RateLimited(Some 429, None, message)
        | Some "overloaded_error" -> ProviderError.TransientServer(529, None, message)
        | Some "api_error" -> ProviderError.TransientServer(500, None, message)
        | _ -> ProviderError.PermanentClient(400, message)

    let private parseContentBlock (blockDoc: JDoc) : Result<ContentBlock, ProviderError> =
        match tryStr "type" blockDoc with
        | Some "text" ->
            match tryStr "text" blockDoc with
            | Some text -> Ok(ContentBlock.Text text)
            | None -> Error(ProviderError.MalformedResponse "Anthropic text block is missing string field 'text'.")
        | Some "thinking" ->
            match tryStr "thinking" blockDoc with
            | Some thinkingText ->
                let sigOpt = tryStr "signature" blockDoc
                Ok(ContentBlock.Thinking(thinkingText, sigOpt))
            | None ->
                Error(ProviderError.MalformedResponse "Anthropic thinking block is missing string field 'thinking'.")
        | Some "redacted_thinking" ->
            match tryStr "data" blockDoc with
            | Some data -> Ok(ContentBlock.RedactedThinking data)
            | None ->
                Error(
                    ProviderError.MalformedResponse "Anthropic redacted_thinking block is missing string field 'data'."
                )
        | Some "tool_use" ->
            match tryStr "id" blockDoc, tryStr "name" blockDoc with
            | Some id, Some name ->
                let input = tryField "input" blockDoc |> Option.defaultValue (DObj [])
                Ok(ContentBlock.ToolUse(id, name, input))
            | _ ->
                Error(
                    ProviderError.MalformedResponse
                        "Anthropic tool_use block is missing required string 'id' or 'name'."
                )
        | Some "tool_result" ->
            match tryStr "tool_use_id" blockDoc with
            | Some toolUseId ->
                let isError = tryBool "is_error" blockDoc |> Option.defaultValue false

                let content =
                    match tryField "content" blockDoc with
                    | Some(DStr s) -> ToolResultContent.Text s
                    | Some raw -> ToolResultContent.Unknown raw
                    | None -> ToolResultContent.Text ""

                Ok(ContentBlock.ToolResult(toolUseId, None, content, isError))
            | None ->
                Error(
                    ProviderError.MalformedResponse "Anthropic tool_result block is missing string field 'tool_use_id'."
                )
        | Some "image" ->
            match tryField "source" blockDoc with
            | Some src ->
                match tryStr "type" src with
                | Some "base64" ->
                    match tryStr "media_type" src, tryStr "data" src with
                    | Some mt, Some d -> Ok(ContentBlock.Image(ImageSource.Base64(mt, d)))
                    | _ -> Ok(ContentBlock.Image(ImageSource.Unknown src))
                | Some "url" ->
                    match tryStr "url" src with
                    | Some u -> Ok(ContentBlock.Image(ImageSource.Url(tryStr "media_type" src, u)))
                    | None -> Ok(ContentBlock.Image(ImageSource.Unknown src))
                | _ -> Ok(ContentBlock.Image(ImageSource.Unknown src))
            | None -> Ok(ContentBlock.Unknown blockDoc)
        | _ -> Ok(ContentBlock.Unknown blockDoc)

    /// Parse a non-streaming Anthropic `/v1/messages` JSON response document into a `CallResponse`.
    let readResponse (doc: JDoc) : Result<CallResponse, ProviderError> =
        match doc with
        | DObj _ ->
            if tryStr "type" doc = Some "error" then
                let msg =
                    tryVendorErrorMessage doc
                    |> Option.defaultValue "Anthropic API returned an error envelope."

                Error(classifyAnthropicError (tryVendorErrorType doc) msg)
            else
                match tryField "content" doc |> Option.bind asArray with
                | None ->
                    Error(
                        ProviderError.MalformedResponse "Anthropic Messages response is missing array field 'content'."
                    )
                | Some rawBlocks ->
                    match mapResultList parseContentBlock rawBlocks with
                    | Error err -> Error err
                    | Ok blocks ->
                        let hasToolUse =
                            blocks
                            |> List.exists (function
                                | ContentBlock.ToolUse _ -> true
                                | _ -> false)

                        let stopReason = mapStopReason hasToolUse (tryStr "stop_reason" doc)
                        let usage = tryField "usage" doc |> Option.bind parseUsage
                        let model = tryStr "model" doc

                        Ok {
                            Model = model
                            Content = blocks
                            StopReason = stopReason
                            Usage = usage
                            ModelOutcome = None
                        }
        | _ -> Error(ProviderError.MalformedResponse "Anthropic Messages response root must be a JSON object.")

    /// Parse a non-streaming Anthropic `/v1/messages` JSON text body into a `CallResponse`.
    let readResponseJson (json: string) : Result<CallResponse, ProviderError> =
        readDoc "Anthropic response" json |> Result.bind readResponse

    /// Immutable state threaded across Anthropic SSE frames.
    type StreamState = private {
        Model: string option
        Usage: Usage option
        HasToolUse: bool
        PendingStopReason: StopReason option
        Stopped: bool
    }

    /// Initial immutable state before the first Anthropic SSE frame.
    let initialStreamState: StreamState = {
        Model = None
        Usage = None
        HasToolUse = false
        PendingStopReason = None
        Stopped = false
    }

    /// Model identifier captured from the `message_start` SSE frame, when received.
    let streamModel (state: StreamState) : string option = state.Model

    let private mergeDeltaUsage (prior: Usage option) (usageDoc: JDoc) : Usage option =
        let inputOpt = tryInt "input_tokens" usageDoc
        let outputOpt = tryInt "output_tokens" usageDoc
        let cacheReadOpt = tryInt "cache_read_input_tokens" usageDoc
        let cacheCreateOpt = tryInt "cache_creation_input_tokens" usageDoc

        match prior with
        | Some baseUsage ->
            Some {
                baseUsage with
                    InputTokens = Option.defaultValue baseUsage.InputTokens inputOpt
                    OutputTokens = Option.defaultValue baseUsage.OutputTokens outputOpt
                    CacheReadTokens =
                        match cacheReadOpt with
                        | Some _ -> cacheReadOpt
                        | None -> baseUsage.CacheReadTokens
                    CacheCreationTokens =
                        match cacheCreateOpt with
                        | Some _ -> cacheCreateOpt
                        | None -> baseUsage.CacheCreationTokens
            }
        | None ->
            match inputOpt, outputOpt with
            | Some i, Some o -> Some(Usage.create i o |> Usage.withCache cacheReadOpt cacheCreateOpt)
            | None, Some o -> Some(Usage.create 0 o |> Usage.withCache cacheReadOpt cacheCreateOpt)
            | _ -> None

    /// Pure single-frame SSE transition for Anthropic Messages streams.
    let stepStream (state: StreamState) (frame: EventFrame) : StreamState * StreamEvent list =
        let rawData = frame.Data.Trim()

        if String.IsNullOrEmpty rawData || rawData = "[DONE]" then
            state, []
        else
            match readDoc "Anthropic SSE frame" rawData with
            | Error err -> state, [ StreamEvent.StreamError err ]
            | Ok doc ->
                let eventType =
                    match frame.Event with
                    | Some e when not (String.IsNullOrWhiteSpace e) && e <> "message" -> Some(e.Trim())
                    | _ -> tryStr "type" doc

                match eventType with
                | Some "ping"
                | Some "content_block_stop" -> state, []

                | Some "message_start" ->
                    let msgOpt = tryField "message" doc
                    let modelOpt = msgOpt |> Option.bind (tryStr "model") |> Option.orElse state.Model

                    let usageOpt =
                        msgOpt
                        |> Option.bind (tryField "usage")
                        |> Option.bind parseUsage
                        |> Option.orElse state.Usage

                    let events =
                        match usageOpt with
                        | Some u -> [ StreamEvent.UsageDelta u ]
                        | None -> []

                    {
                        state with
                            Model = modelOpt
                            Usage = usageOpt
                    },
                    events

                | Some "content_block_start" ->
                    let index = tryInt "index" doc |> Option.defaultValue 0

                    match tryField "content_block" doc with
                    | None -> state, []
                    | Some cb ->
                        match tryStr "type" cb with
                        | Some "tool_use" ->
                            let id = tryStr "id" cb |> Option.defaultValue ""
                            let name = tryStr "name" cb |> Option.defaultValue ""
                            let startEvt = StreamEvent.ToolUseStart(index, id, name)

                            let initialArgsEvt =
                                match tryField "input" cb with
                                | Some(DObj(_ :: _ as nonEmpty)) -> [
                                    StreamEvent.ToolInputDelta(index, writeCompact (DObj nonEmpty))
                                  ]
                                | _ -> []

                            { state with HasToolUse = true }, startEvt :: initialArgsEvt

                        | Some "thinking" ->
                            let text = tryStr "thinking" cb |> Option.defaultValue ""
                            let sigOpt = tryStr "signature" cb

                            if text <> "" || sigOpt.IsSome then
                                state, [ StreamEvent.ThinkingDelta(index, text, sigOpt) ]
                            else
                                state, []

                        | Some "text" ->
                            let text = tryStr "text" cb |> Option.defaultValue ""

                            if text <> "" then
                                state, [ StreamEvent.TextDelta(index, text) ]
                            else
                                state, []

                        | _ -> state, []

                | Some "content_block_delta" ->
                    let index = tryInt "index" doc |> Option.defaultValue 0

                    match tryField "delta" doc with
                    | None -> state, []
                    | Some delta ->
                        match tryStr "type" delta with
                        | Some "text_delta" ->
                            let text = tryStr "text" delta |> Option.defaultValue ""
                            state, [ StreamEvent.TextDelta(index, text) ]
                        | Some "input_json_delta" ->
                            let partial = tryStr "partial_json" delta |> Option.defaultValue ""
                            state, [ StreamEvent.ToolInputDelta(index, partial) ]
                        | Some "thinking_delta" ->
                            let thinking = tryStr "thinking" delta |> Option.defaultValue ""
                            state, [ StreamEvent.ThinkingDelta(index, thinking, None) ]
                        | Some "signature_delta" ->
                            let sigText = tryStr "signature" delta |> Option.defaultValue ""
                            state, [ StreamEvent.ThinkingDelta(index, "", Some sigText) ]
                        | _ -> state, []

                | Some "message_delta" ->
                    let rawStop = tryField "delta" doc |> Option.bind (tryStr "stop_reason")

                    let nextPendingStop =
                        match rawStop with
                        | Some _ -> Some(mapStopReason state.HasToolUse rawStop)
                        | None -> state.PendingStopReason

                    let nextUsage =
                        match tryField "usage" doc with
                        | Some uDoc -> mergeDeltaUsage state.Usage uDoc
                        | None -> state.Usage

                    let events =
                        match nextUsage with
                        | Some u -> [ StreamEvent.UsageDelta u ]
                        | None -> []

                    {
                        state with
                            PendingStopReason = nextPendingStop
                            Usage = nextUsage
                    },
                    events

                | Some "message_stop" ->
                    if state.Stopped then
                        state, []
                    else
                        let stopReason =
                            match state.PendingStopReason with
                            | Some r -> r
                            | None ->
                                if state.HasToolUse then
                                    StopReason.ToolUse
                                else
                                    StopReason.EndTurn

                        { state with Stopped = true }, [ StreamEvent.MessageStop stopReason ]

                | Some "error" ->
                    let msg =
                        tryVendorErrorMessage doc
                        |> Option.defaultValue "Anthropic stream emitted an error event."

                    let err = classifyAnthropicError (tryVendorErrorType doc) msg
                    state, [ StreamEvent.StreamError err ]

                | _ -> state, []
