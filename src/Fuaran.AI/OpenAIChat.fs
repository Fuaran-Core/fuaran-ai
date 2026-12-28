// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

namespace Fuaran.AI

open System
open Fuaran.Core
open Fuaran.AI.AiWireHelpers

/// Pure, immutable wire and SSE streaming mappings for OpenAI Chat Completions (`POST /v1/chat/completions`),
/// OpenAI-compatible endpoints (via configurable `baseUrl`), and OpenAI Embeddings (`POST /v1/embeddings`).
[<RequireQualifiedAccess>]
module OpenAIChat =

    [<Literal>]
    let DefaultBaseUrl = "https://api.openai.com"

    [<Literal>]
    let ChatCompletionsPath = "/v1/chat/completions"

    [<Literal>]
    let EmbeddingsPath = "/v1/embeddings"

    /// Resolve the Chat Completions endpoint URL against a configurable `baseUrl`.
    let chatCompletionsUrl (baseUrl: string) : string =
        joinV1Url DefaultBaseUrl baseUrl ChatCompletionsPath

    /// Resolve the Embeddings endpoint URL against a configurable `baseUrl`.
    let embeddingsUrl (baseUrl: string) : string =
        joinV1Url DefaultBaseUrl baseUrl EmbeddingsPath

    let private encodeImagePart (source: ImageSource) : JDoc =
        match source with
        | ImageSource.Url(_, url) -> DObj [ "type", DStr "image_url"; "image_url", DObj [ "url", DStr url ] ]
        | ImageSource.Base64(mediaType, data) ->
            let dataUrl = sprintf "data:%s;base64,%s" mediaType data
            DObj [ "type", DStr "image_url"; "image_url", DObj [ "url", DStr dataUrl ] ]
        | ImageSource.Unknown raw -> raw

    let private encodeUserPart (block: ContentBlock) : JDoc option =
        match block with
        | ContentBlock.Text text -> Some(DObj [ "type", DStr "text"; "text", DStr text ])
        | ContentBlock.Image source -> Some(encodeImagePart source)
        | ContentBlock.GovernedBlock(summary, _payload, provenance) ->
            Some(DObj [ "type", DStr "text"; "text", DStr(governedSafeText summary provenance) ])
        | ContentBlock.Unknown raw -> Some raw
        | ContentBlock.Thinking _
        | ContentBlock.RedactedThinking _
        | ContentBlock.ToolUse _
        | ContentBlock.ToolResult _ -> None

    let private collapseContentParts (parts: JDoc list) : JDoc =
        match parts with
        | [ DObj [ ("type", DStr "text"); ("text", DStr singleText) ] ] -> DStr singleText
        | _ -> DArr parts

    let private encodeSystemMessage (systemBlocks: ContentBlock list) : JDoc list =
        let parts = systemBlocks |> List.choose encodeUserPart

        if parts.IsEmpty then
            []
        else
            [ DObj [ "role", DStr "system"; "content", collapseContentParts parts ] ]

    let private encodeAssistantMessage (blocks: ContentBlock list) : JDoc =
        let textSegments =
            blocks
            |> List.choose (function
                | ContentBlock.Text t when t <> "" -> Some t
                | ContentBlock.GovernedBlock(summary, _payload, provenance) -> Some(governedSafeText summary provenance)
                | _ -> None)

        let toolCalls =
            blocks
            |> List.choose (function
                | ContentBlock.ToolUse(id, name, input) ->
                    Some(
                        DObj [
                            "id", DStr id
                            "type", DStr "function"
                            "function", DObj [ "name", DStr name; "arguments", DStr(writeCompact input) ]
                        ]
                    )
                | _ -> None)

        let contentField =
            match textSegments, toolCalls with
            | [], _ :: _ -> []
            | [], [] -> [ "content", DStr "" ]
            | segs, _ -> [ "content", DStr(String.concat "\n" segs) ]

        let toolCallsField =
            if toolCalls.IsEmpty then
                []
            else
                [ "tool_calls", DArr toolCalls ]

        DObj([ "role", DStr "assistant" ] @ contentField @ toolCallsField)

    let private encodeUserOrOtherMessage (roleWire: string) (blocks: ContentBlock list) : JDoc list =
        let emitted = ResizeArray<JDoc>()
        let pendingParts = ResizeArray<JDoc>()

        let flushPending () =
            if pendingParts.Count > 0 then
                let parts = List.ofSeq pendingParts
                pendingParts.Clear()
                emitted.Add(DObj [ "role", DStr roleWire; "content", collapseContentParts parts ])

        for block in blocks do
            match block with
            | ContentBlock.ToolResult(toolUseId, _, content, _) ->
                flushPending ()

                emitted.Add(
                    DObj [
                        "role", DStr "tool"
                        "tool_call_id", DStr toolUseId
                        "content", DStr(toolResultText content)
                    ]
                )
            | other ->
                match encodeUserPart other with
                | Some part -> pendingParts.Add part
                | None -> ()

        flushPending ()

        if emitted.Count = 0 then
            [ DObj [ "role", DStr roleWire; "content", DStr "" ] ]
        else
            List.ofSeq emitted

    let private encodeConversationMessage (msg: Message) : JDoc list =
        match msg.Role with
        | MessageRole.Assistant -> [ encodeAssistantMessage msg.Content ]
        | MessageRole.User -> encodeUserOrOtherMessage "user" msg.Content
        | MessageRole.Unknown other -> encodeUserOrOtherMessage other msg.Content

    let private encodeToolDefinition (tool: ToolDefinition) : JDoc =
        DObj [
            "type", DStr "function"
            "function",
            DObj(
                [
                    "name", DStr tool.Name
                    "description", DStr tool.Description
                    "parameters", tool.InputSchema
                ]
                @ optField "strict" DBool tool.Strict
            )
        ]

    let private encodeToolChoice (choice: ToolChoice) : JDoc =
        match choice with
        | ToolChoice.Auto -> DStr "auto"
        | ToolChoice.Any -> DStr "required"
        | ToolChoice.None -> DStr "none"
        | ToolChoice.Specific toolName -> DObj [ "type", DStr "function"; "function", DObj [ "name", DStr toolName ] ]
        | ToolChoice.Unknown raw -> raw

    let private encodeOutputConstraintFields
        (constraintSpec: OutputConstraint)
        : Result<(string * JDoc) list, ProviderError> =
        match constraintSpec with
        | OutputConstraint.JsonObject -> Ok [ "response_format", DObj [ "type", DStr "json_object" ] ]
        | OutputConstraint.JsonSchema(name, descOpt, schema, strict) ->
            Ok [
                "response_format",
                DObj [
                    "type", DStr "json_schema"
                    "json_schema",
                    DObj(
                        [ "name", DStr name ]
                        @ optField "description" DStr descOpt
                        @ [ "schema", schema; "strict", DBool strict ]
                    )
                ]
            ]
        | OutputConstraint.StrictJsonSchema(schemaName, maxDepth, schema) ->
            toOpenAIStrictSchemaDoc maxDepth schema
            |> Result.map (fun schemaDoc -> [
                "response_format",
                DObj [
                    "type", DStr "json_schema"
                    "json_schema", DObj [ "name", DStr schemaName; "schema", schemaDoc; "strict", DBool true ]
                ]
            ])
        | OutputConstraint.Grammar(syntax, definition) ->
            Ok [
                "response_format",
                DObj [
                    "type", DStr "grammar"
                    "grammar", DObj [ "syntax", DStr syntax; "definition", DStr definition ]
                ]
            ]
        | OutputConstraint.GbnfGrammar grammar ->
            if String.IsNullOrWhiteSpace grammar then
                Error(ProviderError.Configuration "OutputConstraint.GbnfGrammar requires a non-empty grammar string.")
            else
                Ok [ "grammar", DStr grammar ]
        | OutputConstraint.XGrammar grammar ->
            if String.IsNullOrWhiteSpace grammar then
                Error(ProviderError.Configuration "OutputConstraint.XGrammar requires a non-empty grammar string.")
            else
                Ok [ "guided_grammar", DStr grammar; "guided_decoding_backend", DStr "xgrammar" ]
        | OutputConstraint.LlGuidance grammar ->
            if String.IsNullOrWhiteSpace grammar then
                Error(ProviderError.Configuration "OutputConstraint.LlGuidance requires a non-empty grammar string.")
            else
                Ok [ "guided_grammar", DStr grammar; "guided_decoding_backend", DStr "guidance" ]
        | OutputConstraint.StructuralTag(beginTag, endTag, schema) ->
            if String.IsNullOrWhiteSpace beginTag || String.IsNullOrWhiteSpace endTag then
                Error(
                    ProviderError.Configuration
                        "OutputConstraint.StructuralTag requires non-empty beginTag and endTag strings."
                )
            else
                jdocOfJVal "structural_tag" schema
                |> Result.map (fun schemaDoc ->
                    let stripped =
                        match schemaDoc with
                        | DObj fs -> DObj(fs |> List.filter (fun (k, _) -> k <> "$schema"))
                        | other -> other

                    [
                        "response_format",
                        DObj [
                            "type", DStr "structural_tag"
                            "structures",
                            DArr [ DObj [ "begin", DStr beginTag; "schema", stripped; "end", DStr endTag ] ]
                            "triggers", DArr [ DStr beginTag ]
                        ]
                    ])
        | OutputConstraint.Unknown raw -> Ok [ "response_format", raw ]

    /// Build an OpenAI `/v1/chat/completions` request payload with an optional fallback `defaultModel` and `stream` toggle.
    let buildRequestWith
        (defaultModel: string option)
        (stream: bool)
        (request: CallRequest)
        : Result<JDoc, ProviderError> =
        match resolveModel defaultModel request.Options with
        | Error err -> Error err
        | Ok model ->
            match request.Options.MaxTokens with
            | Some maxTok when maxTok <= 0 ->
                Error(
                    ProviderError.Configuration(
                        sprintf "OpenAI max_completion_tokens must be positive (got %d)." maxTok
                    )
                )
            | _ ->
                let constraintResult =
                    match request.Options.ResponseSchema with
                    | None -> Ok []
                    | Some spec -> encodeOutputConstraintFields spec

                match constraintResult with
                | Error err -> Error err
                | Ok constraintFields ->
                    let wireMessages =
                        encodeSystemMessage request.System
                        @ (request.Messages |> List.collect encodeConversationMessage)

                    let toolsField =
                        if request.Tools.IsEmpty then
                            []
                        else
                            [ "tools", DArr(request.Tools |> List.map encodeToolDefinition) ]

                    let stopField =
                        if request.Options.StopSequences.IsEmpty then
                            []
                        else
                            [ "stop", DArr(request.Options.StopSequences |> List.map DStr) ]

                    let streamFields =
                        if stream then
                            [ "stream", DBool true; "stream_options", DObj [ "include_usage", DBool true ] ]
                        else
                            []

                    Ok(
                        DObj(
                            [ "model", DStr model; "messages", DArr wireMessages ]
                            @ toolsField
                            @ optField "tool_choice" encodeToolChoice request.Options.ToolChoice
                            @ optField "max_completion_tokens" encodeInt request.Options.MaxTokens
                            @ optField "temperature" encodeFloat request.Options.Temperature
                            @ optField "reasoning_effort" (fun e -> DStr(EffortLevel.toWire e)) request.Options.Effort
                            @ constraintFields
                            @ stopField
                            @ streamFields
                        )
                    )

    /// Build a non-streaming OpenAI `/v1/chat/completions` request payload.
    let buildRequest (request: CallRequest) : Result<JDoc, ProviderError> = buildRequestWith None false request

    /// Build a streaming OpenAI `/v1/chat/completions` request payload (`"stream": true` with `include_usage`).
    let buildStreamRequest (request: CallRequest) : Result<JDoc, ProviderError> = buildRequestWith None true request

    let private decodeRequestImagePart (partDoc: JDoc) : ImageSource =
        match tryField "image_url" partDoc with
        | Some imgObj ->
            match tryStr "url" imgObj with
            | Some rawUrl ->
                match tryParseDataUrl rawUrl with
                | Some base64Src -> base64Src
                | None -> ImageSource.Url(None, rawUrl)
            | None -> ImageSource.Unknown partDoc
        | None -> ImageSource.Unknown partDoc

    let private decodeRequestContentParts (contentOpt: JDoc option) : Result<ContentBlock list, ProviderError> =
        match contentOpt with
        | None
        | Some DNull -> Ok []
        | Some(DStr s) -> Ok [ ContentBlock.Text s ]
        | Some(DArr parts) ->
            parts
            |> mapResultList (fun part ->
                match part with
                | DObj _ ->
                    match tryStr "type" part with
                    | Some "text" ->
                        match tryStr "text" part with
                        | Some t -> Ok(ContentBlock.Text t)
                        | None ->
                            Error(
                                ProviderError.PermanentClient(
                                    400,
                                    "OpenAI Chat 'text' content part is missing string field 'text'."
                                )
                            )
                    | Some "refusal" ->
                        let refusalText = tryStr "refusal" part |> Option.defaultValue ""
                        Ok(ContentBlock.Text refusalText)
                    | Some "image_url" -> Ok(ContentBlock.Image(decodeRequestImagePart part))
                    | _ -> Ok(ContentBlock.Unknown part)
                | _ ->
                    Error(
                        ProviderError.PermanentClient(
                            400,
                            "OpenAI Chat content part array entries must be JSON objects."
                        )
                    ))
        | Some _ ->
            Error(
                ProviderError.PermanentClient(
                    400,
                    "OpenAI Chat message 'content' must be a string, null, or array of content parts."
                )
            )

    let private decodeRequestToolCall
        (toolNames: Map<string, string>)
        (callDoc: JDoc)
        : Result<ContentBlock * Map<string, string>, ProviderError> =
        match tryStr "id" callDoc, tryField "function" callDoc with
        | Some id, Some fnObj when not (String.IsNullOrWhiteSpace id) ->
            match tryStr "name" fnObj with
            | Some name when not (String.IsNullOrWhiteSpace name) ->
                let rawArgs = tryStr "arguments" fnObj |> Option.defaultValue "{}"

                parseJsonArguments "OpenAI Chat request tool_calls" rawArgs
                |> Result.map (fun inputDoc -> ContentBlock.ToolUse(id, name, inputDoc), Map.add id name toolNames)
            | _ ->
                Error(
                    ProviderError.PermanentClient(
                        400,
                        "OpenAI Chat request tool_call is missing non-empty 'function.name'."
                    )
                )
        | _ ->
            Error(
                ProviderError.PermanentClient(
                    400,
                    "OpenAI Chat request tool_call requires non-empty 'id' and 'function' object."
                )
            )

    let private decodeRequestToolResultContent (contentOpt: JDoc option) : Result<ToolResultContent, ProviderError> =
        match contentOpt with
        | None
        | Some DNull -> Ok(ToolResultContent.Text "")
        | Some(DStr s) -> Ok(ToolResultContent.Text s)
        | Some(DArr parts as rawArr) ->
            let texts =
                parts
                |> List.choose (fun p ->
                    if tryStr "type" p = Some "text" then
                        tryStr "text" p
                    else
                        None)

            if not parts.IsEmpty && texts.Length = parts.Length then
                Ok(ToolResultContent.Text(String.concat "\n" texts))
            else
                Ok(ToolResultContent.Unknown rawArr)
        | Some(DObj _ as objDoc) -> Ok(ToolResultContent.Json objDoc)
        | Some _ ->
            Error(
                ProviderError.PermanentClient(
                    400,
                    "OpenAI Chat 'tool' message content must be a string, object, or array of text parts."
                )
            )

    let private decodeRequestToolDefinition (toolDoc: JDoc) : Result<ToolDefinition, ProviderError> =
        match tryStr "type" toolDoc, tryField "function" toolDoc with
        | Some "function", Some fnObj ->
            match tryStr "name" fnObj with
            | Some name when not (String.IsNullOrWhiteSpace name) ->
                let schema = tryField "parameters" fnObj |> Option.defaultValue (DObj [])

                Ok {
                    Name = name
                    Description = tryStr "description" fnObj |> Option.defaultValue ""
                    InputSchema = schema
                    Strict = tryBool "strict" fnObj
                }
            | _ ->
                Error(
                    ProviderError.PermanentClient(
                        400,
                        "OpenAI Chat tool definition requires non-empty 'function.name'."
                    )
                )
        | _ ->
            Error(
                ProviderError.PermanentClient(
                    400,
                    "OpenAI Chat tool definition requires 'type = function' and a 'function' object."
                )
            )

    let private decodeRequestToolChoice (choiceDoc: JDoc) : ToolChoice =
        match choiceDoc with
        | DStr "auto" -> ToolChoice.Auto
        | DStr "required" -> ToolChoice.Any
        | DStr "none" -> ToolChoice.None
        | DObj _ when tryStr "type" choiceDoc = Some "function" ->
            match tryField "function" choiceDoc |> Option.bind (tryStr "name") with
            | Some name when not (String.IsNullOrWhiteSpace name) -> ToolChoice.Specific name
            | _ -> ToolChoice.Unknown choiceDoc
        | _ -> ToolChoice.Unknown choiceDoc

    let private decodeRequestOutputConstraint (doc: JDoc) : Result<OutputConstraint option, ProviderError> =
        match tryField "grammar" doc with
        | Some(DStr g) when not (String.IsNullOrWhiteSpace g) -> Ok(Some(OutputConstraint.GbnfGrammar g))
        | Some _ -> Error(ProviderError.PermanentClient(400, "OpenAI Chat 'grammar' must be a non-empty string."))
        | None ->
            match tryField "guided_grammar" doc with
            | Some(DStr g) when not (String.IsNullOrWhiteSpace g) ->
                match tryStr "guided_decoding_backend" doc with
                | Some "guidance" -> Ok(Some(OutputConstraint.LlGuidance g))
                | _ -> Ok(Some(OutputConstraint.XGrammar g))
            | Some _ ->
                Error(ProviderError.PermanentClient(400, "OpenAI Chat 'guided_grammar' must be a non-empty string."))
            | None ->
                match tryField "guided_json" doc with
                | Some(DObj _ as schemaDoc) ->
                    Ok(Some(OutputConstraint.JsonSchema("guided_json", None, schemaDoc, true)))
                | _ ->
                    match tryField "response_format" doc with
                    | None
                    | Some DNull -> Ok None
                    | Some rfDoc ->
                        match tryStr "type" rfDoc with
                        | Some "json_object" -> Ok(Some OutputConstraint.JsonObject)
                        | Some "json_schema" ->
                            match tryField "json_schema" rfDoc with
                            | Some jsObj ->
                                match tryStr "name" jsObj, tryField "schema" jsObj with
                                | Some name, Some schema when not (String.IsNullOrWhiteSpace name) ->
                                    let descOpt = tryStr "description" jsObj
                                    let strict = tryBool "strict" jsObj |> Option.defaultValue false
                                    Ok(Some(OutputConstraint.JsonSchema(name, descOpt, schema, strict)))
                                | _ -> Ok(Some(OutputConstraint.Unknown rfDoc))
                            | None -> Ok(Some(OutputConstraint.Unknown rfDoc))
                        | Some "grammar" ->
                            match tryField "grammar" rfDoc with
                            | Some gObj ->
                                match tryStr "syntax" gObj, tryStr "definition" gObj with
                                | Some syn, Some def -> Ok(Some(OutputConstraint.Grammar(syn, def)))
                                | _ -> Ok(Some(OutputConstraint.Unknown rfDoc))
                            | None -> Ok(Some(OutputConstraint.Unknown rfDoc))
                        | Some "structural_tag" ->
                            match tryField "structures" rfDoc |> Option.bind asArray with
                            | Some(first :: _) ->
                                match tryStr "begin" first, tryStr "end" first, tryField "schema" first with
                                | Some bTag, Some eTag, Some sDoc ->
                                    match JDoc.toJVal sDoc with
                                    | Ok jval -> Ok(Some(OutputConstraint.StructuralTag(bTag, eTag, jval)))
                                    | Error _ -> Ok(Some(OutputConstraint.Unknown rfDoc))
                                | _ -> Ok(Some(OutputConstraint.Unknown rfDoc))
                            | _ -> Ok(Some(OutputConstraint.Unknown rfDoc))
                        | _ -> Ok(Some(OutputConstraint.Unknown rfDoc))

    /// Decode an outbound OpenAI `/v1/chat/completions` (or OpenAI-compatible) request payload back into a typed `CallRequest`.
    let readRequest (doc: JDoc) : Result<CallRequest, ProviderError> =
        match doc with
        | DObj _ ->
            match tryStr "model" doc with
            | None ->
                Error(ProviderError.PermanentClient(400, "OpenAI Chat request is missing required 'model' string."))
            | Some rawModel when String.IsNullOrWhiteSpace rawModel ->
                Error(ProviderError.PermanentClient(400, "OpenAI Chat request 'model' must be non-empty."))
            | Some rawModel ->
                match tryField "messages" doc with
                | Some(DArr rawMsgs) ->
                    let systemBlocks = ResizeArray<ContentBlock>()
                    let emittedMsgs = ResizeArray<Message>()
                    let pendingToolResults = ResizeArray<ContentBlock>()
                    let mutable seenConversationTurn = false
                    let mutable toolNames = Map.empty<string, string>
                    let mutable lastRoleWasToolCoalesceableUser = false

                    let flushPendingTools () =
                        if pendingToolResults.Count > 0 then
                            let blocks = List.ofSeq pendingToolResults
                            pendingToolResults.Clear()
                            emittedMsgs.Add(Message.user blocks)
                            lastRoleWasToolCoalesceableUser <- true

                    let rec decodeMessages rem =
                        match rem with
                        | [] ->
                            flushPendingTools ()
                            Ok()
                        | msgDoc :: rest ->
                            match tryStr "role" msgDoc with
                            | None ->
                                Error(
                                    ProviderError.PermanentClient(
                                        400,
                                        "OpenAI Chat request message is missing 'role' string."
                                    )
                                )
                            | Some "system" when not seenConversationTurn ->
                                match decodeRequestContentParts (tryField "content" msgDoc) with
                                | Error err -> Error err
                                | Ok blocks ->
                                    for b in blocks do
                                        systemBlocks.Add b

                                    decodeMessages rest
                            | Some "assistant" ->
                                seenConversationTurn <- true
                                flushPendingTools ()
                                lastRoleWasToolCoalesceableUser <- false
                                let contentFieldOpt = tryField "content" msgDoc

                                let textBlocksRes =
                                    match contentFieldOpt with
                                    | None
                                    | Some DNull -> Ok []
                                    | Some(DStr "") -> Ok []
                                    | Some other -> decodeRequestContentParts (Some other)

                                let toolCallsRes =
                                    match tryField "tool_calls" msgDoc with
                                    | None
                                    | Some DNull ->
                                        match tryField "function_call" msgDoc with
                                        | Some fnObj ->
                                            match tryStr "name" fnObj with
                                            | Some fnName when not (String.IsNullOrWhiteSpace fnName) ->
                                                let rawArgs = tryStr "arguments" fnObj |> Option.defaultValue "{}"

                                                parseJsonArguments "OpenAI Chat request function_call" rawArgs
                                                |> Result.map (fun inDoc ->
                                                    let synthId = "legacy_call_" + fnName
                                                    toolNames <- Map.add synthId fnName toolNames
                                                    [ ContentBlock.ToolUse(synthId, fnName, inDoc) ])
                                            | _ ->
                                                Error(
                                                    ProviderError.PermanentClient(
                                                        400,
                                                        "OpenAI Chat legacy 'function_call' requires non-empty 'name'."
                                                    )
                                                )
                                        | None -> Ok []
                                    | Some(DArr rawCalls) ->
                                        let rec loopCalls acc curNames remCalls =
                                            match remCalls with
                                            | [] ->
                                                toolNames <- curNames
                                                Ok(List.rev acc)
                                            | c :: rs ->
                                                match decodeRequestToolCall curNames c with
                                                | Error err -> Error err
                                                | Ok(blk, nextNames) -> loopCalls (blk :: acc) nextNames rs

                                        loopCalls [] toolNames rawCalls
                                    | Some _ ->
                                        Error(
                                            ProviderError.PermanentClient(
                                                400,
                                                "OpenAI Chat assistant 'tool_calls' must be an array."
                                            )
                                        )

                                match textBlocksRes, toolCallsRes with
                                | Error err, _ -> Error err
                                | _, Error err -> Error err
                                | Ok textBlks, Ok callBlks ->
                                    let combined =
                                        match textBlks, callBlks with
                                        | [], [] -> [ ContentBlock.Text "" ]
                                        | tb, cb -> tb @ cb

                                    emittedMsgs.Add(Message.assistant combined)
                                    decodeMessages rest

                            | Some "tool" ->
                                seenConversationTurn <- true

                                match tryStr "tool_call_id" msgDoc with
                                | Some callId when not (String.IsNullOrWhiteSpace callId) ->
                                    match decodeRequestToolResultContent (tryField "content" msgDoc) with
                                    | Error err -> Error err
                                    | Ok resContent ->
                                        let isErr = tryBool "is_error" msgDoc |> Option.defaultValue false
                                        let resolvedName = Map.tryFind callId toolNames

                                        let trBlock = ContentBlock.ToolResult(callId, resolvedName, resContent, isErr)

                                        if lastRoleWasToolCoalesceableUser && emittedMsgs.Count > 0 then
                                            let lastIdx = emittedMsgs.Count - 1
                                            let prev = emittedMsgs[lastIdx]

                                            emittedMsgs[lastIdx] <- {
                                                prev with
                                                    Content = prev.Content @ [ trBlock ]
                                            }
                                        else
                                            pendingToolResults.Add trBlock

                                        decodeMessages rest
                                | _ ->
                                    Error(
                                        ProviderError.PermanentClient(
                                            400,
                                            "OpenAI Chat 'tool' message requires non-empty 'tool_call_id'."
                                        )
                                    )

                            | Some roleWire ->
                                seenConversationTurn <- true

                                match decodeRequestContentParts (tryField "content" msgDoc) with
                                | Error err -> Error err
                                | Ok blocks ->
                                    if roleWire = "user" then
                                        let prefixTools = List.ofSeq pendingToolResults
                                        pendingToolResults.Clear()
                                        emittedMsgs.Add(Message.user (prefixTools @ blocks))
                                        lastRoleWasToolCoalesceableUser <- true
                                    else
                                        flushPendingTools ()
                                        lastRoleWasToolCoalesceableUser <- false

                                        emittedMsgs.Add {
                                            Role = MessageRole.ofWire roleWire
                                            Content = blocks
                                        }

                                    decodeMessages rest

                    let toolsRes =
                        match tryField "tools" doc with
                        | None
                        | Some DNull -> Ok []
                        | Some(DArr rawTools) -> mapResultList decodeRequestToolDefinition rawTools
                        | Some _ ->
                            Error(
                                ProviderError.PermanentClient(400, "OpenAI Chat request 'tools' must be a JSON array.")
                            )

                    let maxTokRes =
                        let rawMaxOpt =
                            match tryField "max_completion_tokens" doc with
                            | Some v when v <> DNull -> Some v
                            | _ ->
                                match tryField "max_tokens" doc with
                                | Some v when v <> DNull -> Some v
                                | _ -> None

                        match rawMaxOpt with
                        | None -> Ok None
                        | Some mtDoc ->
                            match asInt mtDoc with
                            | Some n when n > 0 -> Ok(Some n)
                            | _ ->
                                Error(
                                    ProviderError.PermanentClient(
                                        400,
                                        "OpenAI Chat max_completion_tokens / max_tokens must be a positive integer."
                                    )
                                )

                    let stopRes =
                        match tryField "stop" doc with
                        | None
                        | Some DNull -> Ok []
                        | Some(DStr s) -> Ok [ s ]
                        | Some(DArr items) ->
                            if items |> List.forall (fun x -> Option.isSome (asString x)) then
                                Ok(items |> List.choose asString)
                            else
                                Error(
                                    ProviderError.PermanentClient(
                                        400,
                                        "OpenAI Chat 'stop' array entries must be strings."
                                    )
                                )
                        | Some _ ->
                            Error(
                                ProviderError.PermanentClient(
                                    400,
                                    "OpenAI Chat 'stop' must be a string or array of strings."
                                )
                            )

                    match decodeMessages rawMsgs, toolsRes, maxTokRes, stopRes, decodeRequestOutputConstraint doc with
                    | Error err, _, _, _, _ -> Error err
                    | _, Error err, _, _, _ -> Error err
                    | _, _, Error err, _, _ -> Error err
                    | _, _, _, Error err, _ -> Error err
                    | _, _, _, _, Error err -> Error err
                    | Ok(), Ok tools, Ok maxTokOpt, Ok stopSeqs, Ok constraintOpt ->
                        let options: CallOptions = {
                            Model = Some(rawModel.Trim())
                            MaxTokens = maxTokOpt
                            Temperature = tryFloat "temperature" doc
                            Effort = tryStr "reasoning_effort" doc |> Option.map EffortLevel.ofWire
                            Thinking = None
                            CacheHints = []
                            ToolChoice = tryField "tool_choice" doc |> Option.map decodeRequestToolChoice
                            ResponseSchema = constraintOpt
                            StopSequences = stopSeqs
                        }

                        Ok {
                            System = List.ofSeq systemBlocks
                            Messages = List.ofSeq emittedMsgs
                            Tools = tools
                            Options = options
                        }
                | _ ->
                    Error(
                        ProviderError.PermanentClient(400, "OpenAI Chat request is missing required 'messages' array.")
                    )
        | _ -> Error(ProviderError.PermanentClient(400, "OpenAI Chat request payload must be a JSON object."))

    /// Parse an outbound OpenAI `/v1/chat/completions` JSON text body into a typed `CallRequest`.
    let readRequestJson (json: string) : Result<CallRequest, ProviderError> =
        readDoc "OpenAI Chat request" json |> Result.bind readRequest

    let private mapFinishReason (hasToolUse: bool) (rawOpt: string option) : StopReason =
        match rawOpt with
        | Some "stop" -> StopReason.EndTurn
        | Some "tool_calls"
        | Some "function_call" -> StopReason.ToolUse
        | Some "length" -> StopReason.MaxTokens
        | Some "content_filter" -> StopReason.ContentFilter
        | Some other -> StopReason.Unknown other
        | None ->
            if hasToolUse then
                StopReason.ToolUse
            else
                StopReason.EndTurn

    let private parseUsage (usageDoc: JDoc) : Usage option =
        match tryInt "prompt_tokens" usageDoc, tryInt "completion_tokens" usageDoc with
        | Some promptTokens, Some completionTokens ->
            let cachedOpt =
                tryField "prompt_tokens_details" usageDoc
                |> Option.bind (tryInt "cached_tokens")

            let reasoningOpt =
                tryField "completion_tokens_details" usageDoc
                |> Option.bind (tryInt "reasoning_tokens")

            let uncachedInput = max 0 (promptTokens - Option.defaultValue 0 cachedOpt)

            let baseUsage =
                Usage.create uncachedInput completionTokens |> Usage.withCache cachedOpt None

            match reasoningOpt with
            | Some r -> Some(Usage.withReasoning ReasoningSplitSource.ProviderDetail r baseUsage)
            | None -> Some baseUsage
        | _ -> None

    let private parseToolCall (tcDoc: JDoc) : Result<ContentBlock, ProviderError> =
        let id = tryStr "id" tcDoc |> Option.defaultValue ""

        match tryField "function" tcDoc with
        | None -> Ok(ContentBlock.Unknown tcDoc)
        | Some fnDoc ->
            match tryStr "name" fnDoc with
            | None ->
                Error(
                    ProviderError.MalformedResponse "OpenAI tool_call function object is missing string field 'name'."
                )
            | Some name ->
                let rawArgs = tryStr "arguments" fnDoc |> Option.defaultValue "{}"

                let argsResult =
                    if String.IsNullOrWhiteSpace rawArgs then
                        Ok(DObj [])
                    else
                        readDoc (sprintf "OpenAI tool_call '%s' arguments" name) rawArgs

                match argsResult with
                | Ok argsDoc -> Ok(ContentBlock.ToolUse(id, name, argsDoc))
                | Error err -> Error err

    let private messageHasRefusal (msgDoc: JDoc) : bool =
        let topLevelRefusal =
            match tryStr "refusal" msgDoc with
            | Some r when r <> "" -> true
            | _ -> false

        let partRefusal =
            match tryField "content" msgDoc with
            | Some(DArr parts) ->
                parts
                |> List.exists (fun part ->
                    tryStr "type" part = Some "refusal"
                    && (tryStr "refusal" part |> Option.exists (fun r -> r <> "")))
            | _ -> false

        topLevelRefusal || partRefusal

    let private parseMessageBlocks (msgDoc: JDoc) : Result<ContentBlock list, ProviderError> =
        let reasoningBlocks =
            match
                tryStr "reasoning_content" msgDoc
                |> Option.orElseWith (fun () -> tryStr "reasoning" msgDoc)
            with
            | Some r when not (String.IsNullOrEmpty r) -> [ ContentBlock.Thinking(r, None) ]
            | _ -> []

        let contentBlocks =
            match tryField "content" msgDoc with
            | Some(DStr s) when s <> "" -> [ ContentBlock.Text s ]
            | Some(DArr parts) ->
                parts
                |> List.map (fun part ->
                    match tryStr "type" part with
                    | Some "text" ->
                        match tryStr "text" part with
                        | Some t -> ContentBlock.Text t
                        | None -> ContentBlock.Unknown part
                    | Some "refusal" ->
                        match tryStr "refusal" part with
                        | Some r -> ContentBlock.Text r
                        | None -> ContentBlock.Unknown part
                    | _ -> ContentBlock.Unknown part)
            | _ ->
                match tryStr "refusal" msgDoc with
                | Some refusal when refusal <> "" -> [ ContentBlock.Text refusal ]
                | _ -> []

        let rawToolCalls =
            tryField "tool_calls" msgDoc |> Option.bind asArray |> Option.defaultValue []

        match mapResultList parseToolCall rawToolCalls with
        | Error err -> Error err
        | Ok toolBlocks -> Ok(reasoningBlocks @ contentBlocks @ toolBlocks)

    /// Parse a non-streaming OpenAI `/v1/chat/completions` JSON response document into a `CallResponse`.
    let readResponse (doc: JDoc) : Result<CallResponse, ProviderError> =
        match doc with
        | DObj _ ->
            match tryField "error" doc with
            | Some errVal when errVal <> DNull ->
                let msg =
                    tryVendorErrorMessage doc
                    |> Option.defaultValue "OpenAI Chat API returned an error response."

                Error(ProviderError.PermanentClient(400, msg))
            | _ ->
                match tryField "choices" doc |> Option.bind asArray with
                | None ->
                    Error(
                        ProviderError.MalformedResponse
                            "OpenAI Chat Completions response is missing array field 'choices'."
                    )
                | Some [] ->
                    Ok {
                        Model = tryStr "model" doc
                        Content = []
                        StopReason = StopReason.EndTurn
                        Usage = tryField "usage" doc |> Option.bind parseUsage
                        ModelOutcome = None
                    }
                | Some(firstChoice :: _) ->
                    let msgResult =
                        match tryField "message" firstChoice with
                        | Some msgDoc -> parseMessageBlocks msgDoc
                        | None -> Ok []

                    match msgResult with
                    | Error err -> Error err
                    | Ok blocks ->
                        let hasToolUse =
                            blocks
                            |> List.exists (function
                                | ContentBlock.ToolUse _ -> true
                                | _ -> false)

                        let hasRefusal =
                            match tryField "message" firstChoice with
                            | Some msgDoc -> messageHasRefusal msgDoc
                            | None -> false

                        let baseReason = mapFinishReason hasToolUse (tryStr "finish_reason" firstChoice)

                        let stopReason =
                            if hasRefusal && not hasToolUse && baseReason = StopReason.EndTurn then
                                StopReason.ContentFilter
                            else
                                baseReason

                        let usage = tryField "usage" doc |> Option.bind parseUsage

                        Ok {
                            Model = tryStr "model" doc
                            Content = blocks
                            StopReason = stopReason
                            Usage = usage
                            ModelOutcome = None
                        }
        | _ -> Error(ProviderError.MalformedResponse "OpenAI Chat Completions response root must be a JSON object.")

    /// Parse a non-streaming OpenAI `/v1/chat/completions` JSON text body into a `CallResponse`.
    let readResponseJson (json: string) : Result<CallResponse, ProviderError> =
        readDoc "OpenAI Chat response" json |> Result.bind readResponse

    /// Immutable state threaded across OpenAI Chat Completions SSE frames.
    type StreamState = private {
        Model: string option
        NextBlockIndex: int
        ReasoningBlockIndex: int option
        TextBlockIndex: int option
        ToolBlockIndices: Map<int, int>
        StartedTools: Set<int>
        HasToolUse: bool
        HasRefusal: bool
        PendingStopReason: StopReason option
        Stopped: bool
    }

    /// Initial immutable state before the first OpenAI Chat SSE frame.
    let initialStreamState: StreamState = {
        Model = None
        NextBlockIndex = 0
        ReasoningBlockIndex = None
        TextBlockIndex = None
        ToolBlockIndices = Map.empty
        StartedTools = Set.empty
        HasToolUse = false
        HasRefusal = false
        PendingStopReason = None
        Stopped = false
    }

    /// Model identifier captured from OpenAI Chat SSE chunks, when received.
    let streamModel (state: StreamState) : string option = state.Model

    let private effectiveStopReason (state: StreamState) (baseReason: StopReason) : StopReason =
        if state.HasRefusal && not state.HasToolUse && baseReason = StopReason.EndTurn then
            StopReason.ContentFilter
        else
            baseReason

    /// Emit the terminal `MessageStop` if the stream closed after `finish_reason` without a `[DONE]` sentinel frame.
    let finalizeStream (state: StreamState) : StreamState * StreamEvent list =
        if state.Stopped then
            state, []
        else
            match state.PendingStopReason with
            | Some reason ->
                { state with Stopped = true }, [ StreamEvent.MessageStop(effectiveStopReason state reason) ]
            | None -> state, []

    /// Pure single-frame SSE transition for OpenAI Chat Completions streams.
    let stepStream (state: StreamState) (frame: EventFrame) : StreamState * StreamEvent list =
        let rawData = frame.Data.Trim()

        if String.IsNullOrEmpty rawData then
            state, []
        elif rawData = "[DONE]" then
            if state.Stopped then
                state, []
            else
                let baseReason =
                    match state.PendingStopReason with
                    | Some r -> r
                    | None ->
                        if state.HasToolUse then
                            StopReason.ToolUse
                        else
                            StopReason.EndTurn

                let reason = effectiveStopReason state baseReason

                { state with Stopped = true }, [ StreamEvent.MessageStop reason ]
        else
            match readDoc "OpenAI Chat SSE chunk" rawData with
            | Error err -> state, [ StreamEvent.StreamError err ]
            | Ok doc ->
                match tryField "error" doc with
                | Some errVal when errVal <> DNull ->
                    let msg =
                        tryVendorErrorMessage doc
                        |> Option.defaultValue "OpenAI Chat stream emitted an error object."

                    state, [ StreamEvent.StreamError(ProviderError.PermanentClient(400, msg)) ]
                | _ ->
                    let modelOpt = tryStr "model" doc |> Option.orElse state.Model
                    let mutable cur = { state with Model = modelOpt }
                    let emitted = ResizeArray<StreamEvent>()

                    match tryField "choices" doc |> Option.bind asArray with
                    | Some(choice :: _) ->
                        match tryField "delta" choice with
                        | Some delta ->
                            match
                                tryStr "reasoning_content" delta
                                |> Option.orElseWith (fun () -> tryStr "reasoning" delta)
                            with
                            | Some rText when rText <> "" ->
                                let idx =
                                    match cur.ReasoningBlockIndex with
                                    | Some existing -> existing
                                    | None ->
                                        let allocated = cur.NextBlockIndex

                                        cur <- {
                                            cur with
                                                ReasoningBlockIndex = Some allocated
                                                NextBlockIndex = allocated + 1
                                        }

                                        allocated

                                emitted.Add(StreamEvent.ThinkingDelta(idx, rText, None))
                            | _ -> ()

                            match tryStr "content" delta with
                            | Some text when text <> "" ->
                                let idx =
                                    match cur.TextBlockIndex with
                                    | Some existing -> existing
                                    | None ->
                                        let allocated = cur.NextBlockIndex

                                        cur <- {
                                            cur with
                                                TextBlockIndex = Some allocated
                                                NextBlockIndex = allocated + 1
                                        }

                                        allocated

                                emitted.Add(StreamEvent.TextDelta(idx, text))
                            | _ -> ()

                            match tryStr "refusal" delta with
                            | Some rText when rText <> "" ->
                                let idx =
                                    match cur.TextBlockIndex with
                                    | Some existing -> existing
                                    | None ->
                                        let allocated = cur.NextBlockIndex

                                        cur <- {
                                            cur with
                                                TextBlockIndex = Some allocated
                                                NextBlockIndex = allocated + 1
                                        }

                                        allocated

                                cur <- { cur with HasRefusal = true }
                                emitted.Add(StreamEvent.TextDelta(idx, rText))
                            | _ -> ()

                            match tryField "tool_calls" delta |> Option.bind asArray with
                            | Some tcDeltas ->
                                for tc in tcDeltas do
                                    let tcIndex = tryInt "index" tc |> Option.defaultValue 0

                                    let blockIdx =
                                        match Map.tryFind tcIndex cur.ToolBlockIndices with
                                        | Some existing -> existing
                                        | None ->
                                            let allocated = cur.NextBlockIndex

                                            cur <- {
                                                cur with
                                                    ToolBlockIndices = Map.add tcIndex allocated cur.ToolBlockIndices
                                                    NextBlockIndex = allocated + 1
                                                    HasToolUse = true
                                            }

                                            allocated

                                    let idOpt = tryStr "id" tc
                                    let fnOpt = tryField "function" tc
                                    let nameOpt = fnOpt |> Option.bind (tryStr "name")
                                    let argsOpt = fnOpt |> Option.bind (tryStr "arguments")

                                    if
                                        not (Set.contains tcIndex cur.StartedTools) && (idOpt.IsSome || nameOpt.IsSome)
                                    then
                                        cur <- {
                                            cur with
                                                StartedTools = Set.add tcIndex cur.StartedTools
                                        }

                                        emitted.Add(
                                            StreamEvent.ToolUseStart(
                                                blockIdx,
                                                Option.defaultValue "" idOpt,
                                                Option.defaultValue "" nameOpt
                                            )
                                        )

                                    match argsOpt with
                                    | Some partial when partial <> "" ->
                                        emitted.Add(StreamEvent.ToolInputDelta(blockIdx, partial))
                                    | _ -> ()
                            | None -> ()
                        | None -> ()

                        match tryStr "finish_reason" choice with
                        | Some rawFinish ->
                            cur <- {
                                cur with
                                    PendingStopReason = Some(mapFinishReason cur.HasToolUse (Some rawFinish))
                            }
                        | None -> ()
                    | _ -> ()

                    match tryField "usage" doc |> Option.bind parseUsage with
                    | Some usage -> emitted.Add(StreamEvent.UsageDelta usage)
                    | None -> ()

                    cur, List.ofSeq emitted

    /// Build an OpenAI `/v1/embeddings` JSON request payload from an `EmbeddingRequest`.
    let buildEmbeddingRequest (request: EmbeddingRequest) : Result<JDoc, ProviderError> =
        if String.IsNullOrWhiteSpace request.Model then
            Error(ProviderError.Configuration "EmbeddingRequest.Model must be non-empty.")
        elif request.Inputs.IsEmpty then
            Error(ProviderError.Configuration "EmbeddingRequest.Inputs must contain at least one string.")
        else
            match request.Dimensions with
            | Some d when d <= 0 ->
                Error(
                    ProviderError.Configuration(
                        sprintf "EmbeddingRequest.Dimensions must be positive when specified (got %d)." d
                    )
                )
            | _ ->
                Ok(
                    DObj(
                        [
                            "model", DStr(request.Model.Trim())
                            "input", DArr(request.Inputs |> List.map DStr)
                            "encoding_format", DStr "float"
                        ]
                        @ optField "dimensions" encodeInt request.Dimensions
                    )
                )

    let private parseEmbeddingItem (itemDoc: JDoc) : Result<EmbeddingVector, ProviderError> =
        let index = tryInt "index" itemDoc |> Option.defaultValue 0

        match tryField "embedding" itemDoc |> Option.bind asArray with
        | None ->
            Error(ProviderError.MalformedResponse "OpenAI embedding entry is missing numeric array field 'embedding'.")
        | Some rawFloats ->
            match
                mapResultList
                    (fun v ->
                        match asFloat v with
                        | Some f -> Ok(float32 f)
                        | None ->
                            Error(
                                ProviderError.MalformedResponse
                                    "OpenAI embedding array contains a non-numeric element."
                            ))
                    rawFloats
            with
            | Error err -> Error err
            | Ok values when values.IsEmpty ->
                Error(ProviderError.MalformedResponse "OpenAI embedding entry returned an empty vector.")
            | Ok values ->
                Ok {
                    Index = index
                    Values = List.toArray values
                }

    /// Parse an OpenAI `/v1/embeddings` JSON response document into an `EmbeddingResponse`.
    let readEmbeddingResponse
        (providerId: string)
        (fallbackModel: string)
        (doc: JDoc)
        : Result<EmbeddingResponse, ProviderError> =
        match tryField "error" doc with
        | Some errVal when errVal <> DNull ->
            let msg =
                tryVendorErrorMessage doc
                |> Option.defaultValue "OpenAI Embeddings API returned an error response."

            Error(ProviderError.PermanentClient(400, msg))
        | _ ->
            match tryField "data" doc |> Option.bind asArray with
            | None -> Error(ProviderError.MalformedResponse "OpenAI Embeddings response is missing array field 'data'.")
            | Some [] -> Error(ProviderError.MalformedResponse "OpenAI Embeddings response returned zero vectors.")
            | Some rawItems ->
                match mapResultList parseEmbeddingItem rawItems with
                | Error err -> Error err
                | Ok parsedVectors ->
                    let ordered = parsedVectors |> List.sortBy _.Index
                    let dims = ordered.Head.Values.Length

                    let allSameDims = ordered |> List.forall (fun v -> v.Values.Length = dims)

                    if not allSameDims then
                        Error(
                            ProviderError.MalformedResponse
                                "OpenAI Embeddings response contained vectors with inconsistent dimensions."
                        )
                    else
                        let modelId =
                            match tryStr "model" doc with
                            | Some m when not (String.IsNullOrWhiteSpace m) -> m
                            | _ -> fallbackModel

                        let usage =
                            tryField "usage" doc
                            |> Option.bind (tryInt "prompt_tokens")
                            |> Option.map (fun pt -> Usage.create pt 0)

                        let normProvider =
                            if String.IsNullOrWhiteSpace providerId then
                                "openai"
                            else
                                providerId.Trim()

                        Ok {
                            Version = {
                                ProviderId = normProvider
                                ModelId = modelId
                                Dimensions = dims
                            }
                            Vectors = ordered
                            Usage = usage
                        }

    /// Parse an OpenAI `/v1/embeddings` JSON text body into an `EmbeddingResponse`.
    let readEmbeddingResponseJson
        (providerId: string)
        (fallbackModel: string)
        (json: string)
        : Result<EmbeddingResponse, ProviderError> =
        readDoc "OpenAI Embeddings response" json
        |> Result.bind (readEmbeddingResponse providerId fallbackModel)
