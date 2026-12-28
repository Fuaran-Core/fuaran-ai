// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

namespace Fuaran.AI

open System
open Fuaran.Core
open Fuaran.AI.AiWireHelpers

/// Pure, immutable wire and SSE streaming mappings for the OpenAI Responses API (`POST /v1/responses`).
[<RequireQualifiedAccess>]
module OpenAIResponses =

    [<Literal>]
    let DefaultBaseUrl = "https://api.openai.com"

    [<Literal>]
    let ResponsesPath = "/v1/responses"

    /// Resolve the Responses API endpoint URL against a configurable `baseUrl`.
    let responsesUrl (baseUrl: string) : string =
        joinV1Url DefaultBaseUrl baseUrl ResponsesPath

    let private encodeInputImage (source: ImageSource) : JDoc =
        match source with
        | ImageSource.Url(_, url) -> DObj [ "type", DStr "input_image"; "image_url", DStr url ]
        | ImageSource.Base64(mediaType, data) ->
            let dataUrl = sprintf "data:%s;base64,%s" mediaType data
            DObj [ "type", DStr "input_image"; "image_url", DStr dataUrl ]
        | ImageSource.Unknown raw -> raw

    let private encodeUserContentPart (block: ContentBlock) : JDoc option =
        match block with
        | ContentBlock.Text text -> Some(DObj [ "type", DStr "input_text"; "text", DStr text ])
        | ContentBlock.Image source -> Some(encodeInputImage source)
        | ContentBlock.GovernedBlock(summary, _payload, provenance) ->
            Some(DObj [ "type", DStr "input_text"; "text", DStr(governedSafeText summary provenance) ])
        | _ -> None

    let private encodeInstructions (systemBlocks: ContentBlock list) : string option =
        let texts =
            systemBlocks
            |> List.choose (function
                | ContentBlock.Text t when not (String.IsNullOrWhiteSpace t) -> Some t
                | ContentBlock.GovernedBlock(summary, _payload, provenance) -> Some(governedSafeText summary provenance)
                | _ -> None)

        if texts.IsEmpty then
            None
        else
            Some(String.concat "\n\n" texts)

    let private encodeUserItems (roleWire: string) (blocks: ContentBlock list) : JDoc list =
        let items = ResizeArray<JDoc>()
        let pendingParts = ResizeArray<JDoc>()

        let flushPending () =
            if pendingParts.Count > 0 then
                let content = List.ofSeq pendingParts
                pendingParts.Clear()
                items.Add(DObj [ "type", DStr "message"; "role", DStr roleWire; "content", DArr content ])

        for block in blocks do
            match block with
            | ContentBlock.ToolResult(toolUseId, _, content, _) ->
                flushPending ()

                items.Add(
                    DObj [
                        "type", DStr "function_call_output"
                        "call_id", DStr toolUseId
                        "output", DStr(toolResultText content)
                    ]
                )
            | ContentBlock.Unknown raw ->
                flushPending ()
                items.Add raw
            | other ->
                match encodeUserContentPart other with
                | Some part -> pendingParts.Add part
                | None -> ()

        flushPending ()
        List.ofSeq items

    let private encodeAssistantItems (blocks: ContentBlock list) : JDoc list =
        let items = ResizeArray<JDoc>()
        let pendingTextParts = ResizeArray<JDoc>()

        let flushText () =
            if pendingTextParts.Count > 0 then
                let parts = List.ofSeq pendingTextParts
                pendingTextParts.Clear()
                items.Add(DObj [ "type", DStr "message"; "role", DStr "assistant"; "content", DArr parts ])

        for block in blocks do
            match block with
            | ContentBlock.Text text -> pendingTextParts.Add(DObj [ "type", DStr "output_text"; "text", DStr text ])
            | ContentBlock.GovernedBlock(summary, _payload, provenance) ->
                pendingTextParts.Add(
                    DObj [
                        "type", DStr "output_text"
                        "text", DStr(governedSafeText summary provenance)
                    ]
                )
            | ContentBlock.Thinking(text, sigOpt) ->
                flushText ()

                let summaryArr =
                    if String.IsNullOrEmpty text then
                        []
                    else
                        [ DObj [ "type", DStr "summary_text"; "text", DStr text ] ]

                items.Add(
                    DObj(
                        [ "type", DStr "reasoning"; "summary", DArr summaryArr ]
                        @ optField "encrypted_content" DStr sigOpt
                    )
                )
            | ContentBlock.RedactedThinking data ->
                flushText ()

                items.Add(DObj [ "type", DStr "reasoning"; "summary", DArr []; "encrypted_content", DStr data ])
            | ContentBlock.ToolUse(id, name, input) ->
                flushText ()

                items.Add(
                    DObj [
                        "type", DStr "function_call"
                        "call_id", DStr id
                        "name", DStr name
                        "arguments", DStr(writeCompact input)
                    ]
                )
            | ContentBlock.Unknown raw ->
                flushText ()
                items.Add raw
            | ContentBlock.Image _
            | ContentBlock.ToolResult _ -> ()

        flushText ()
        List.ofSeq items

    let private encodeMessageItems (msg: Message) : JDoc list =
        match msg.Role with
        | MessageRole.Assistant -> encodeAssistantItems msg.Content
        | MessageRole.User -> encodeUserItems "user" msg.Content
        | MessageRole.Unknown other -> encodeUserItems other msg.Content

    let private encodeToolDefinition (tool: ToolDefinition) : JDoc =
        DObj(
            [
                "type", DStr "function"
                "name", DStr tool.Name
                "description", DStr tool.Description
                "parameters", tool.InputSchema
            ]
            @ optField "strict" DBool tool.Strict
        )

    let private encodeToolChoice (choice: ToolChoice) : JDoc =
        match choice with
        | ToolChoice.Auto -> DStr "auto"
        | ToolChoice.Any -> DStr "required"
        | ToolChoice.None -> DStr "none"
        | ToolChoice.Specific toolName -> DObj [ "type", DStr "function"; "name", DStr toolName ]
        | ToolChoice.Unknown raw -> raw

    let private encodeTextFormat (constraintSpec: OutputConstraint) : Result<JDoc, ProviderError> =
        let formatResult =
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
                toOpenAIStrictSchemaDoc maxDepth schema
                |> Result.map (fun schemaDoc ->
                    DObj [
                        "type", DStr "json_schema"
                        "name", DStr schemaName
                        "schema", schemaDoc
                        "strict", DBool true
                    ])
            | OutputConstraint.Grammar(syntax, definition) ->
                Ok(DObj [ "type", DStr "grammar"; "syntax", DStr syntax; "definition", DStr definition ])
            | OutputConstraint.LlGuidance grammar ->
                if String.IsNullOrWhiteSpace grammar then
                    Error(
                        ProviderError.Configuration
                            "OutputConstraint.LlGuidance requires a non-empty grammar definition."
                    )
                else
                    Ok(
                        DObj [
                            "type", DStr "grammar"
                            "syntax", DStr "lark"
                            "definition", DStr(extractLlGuidanceLark grammar)
                        ]
                    )
            | OutputConstraint.GbnfGrammar _ ->
                Error(
                    ProviderError.SchemaUnsupported(
                        "grammar:gbnf",
                        "OpenAI Responses API does not support GBNF grammar output constraints."
                    )
                )
            | OutputConstraint.XGrammar _ ->
                Error(
                    ProviderError.SchemaUnsupported(
                        "grammar:xgrammar",
                        "OpenAI Responses API does not support XGrammar output constraints."
                    )
                )
            | OutputConstraint.StructuralTag _ ->
                Error(
                    ProviderError.SchemaUnsupported(
                        "structural_tag",
                        "OpenAI Responses API does not support structural_tag output constraints."
                    )
                )
            | OutputConstraint.Unknown raw -> Ok raw

        formatResult |> Result.map (fun formatDoc -> DObj [ "format", formatDoc ])

    let private encodeReasoningConfig
        (effortOpt: EffortLevel option)
        (thinkingOpt: ThinkingMode option)
        : Result<JDoc option, ProviderError> =
        match thinkingOpt with
        | Some(ThinkingMode.Budgeted budget) when budget <= 0 ->
            Error(
                ProviderError.Configuration(
                    sprintf "OpenAI Responses ThinkingMode.Budgeted requires a positive budget (got %d)." budget
                )
            )
        | Some(ThinkingMode.Unknown raw) -> Ok(Some raw)
        | _ ->
            let effortField =
                match effortOpt with
                | Some e -> [ "effort", DStr(EffortLevel.toWire e) ]
                | None -> []

            let summaryField =
                match thinkingOpt with
                | Some ThinkingMode.Adaptive
                | Some(ThinkingMode.Budgeted _) -> [ "summary", DStr "auto" ]
                | Some ThinkingMode.Disabled -> []
                | Some(ThinkingMode.Unknown _)
                | None -> []

            let combined = effortField @ summaryField

            if combined.IsEmpty then
                Ok None
            else
                Ok(Some(DObj combined))

    /// Build an OpenAI `/v1/responses` request payload with an optional fallback `defaultModel` and `stream` toggle.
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
                        sprintf "OpenAI Responses max_output_tokens must be positive (got %d)." maxTok
                    )
                )
            | _ ->
                let textFormatResult =
                    match request.Options.ResponseSchema with
                    | None -> Ok None
                    | Some spec -> encodeTextFormat spec |> Result.map Some

                match encodeReasoningConfig request.Options.Effort request.Options.Thinking, textFormatResult with
                | Error err, _ -> Error err
                | _, Error err -> Error err
                | Ok reasoningOpt, Ok textFormatOpt ->
                    let instructionsOpt = encodeInstructions request.System
                    let inputItems = request.Messages |> List.collect encodeMessageItems

                    let toolsField =
                        if request.Tools.IsEmpty then
                            []
                        else
                            [ "tools", DArr(request.Tools |> List.map encodeToolDefinition) ]

                    let streamField = if stream then [ "stream", DBool true ] else []

                    Ok(
                        DObj(
                            [ "model", DStr model ]
                            @ optField "instructions" DStr instructionsOpt
                            @ [ "input", DArr inputItems ]
                            @ toolsField
                            @ optField "tool_choice" encodeToolChoice request.Options.ToolChoice
                            @ optField "max_output_tokens" encodeInt request.Options.MaxTokens
                            @ optField "temperature" encodeFloat request.Options.Temperature
                            @ optField "reasoning" id reasoningOpt
                            @ optField "text" id textFormatOpt
                            @ streamField
                        )
                    )

    /// Build a non-streaming OpenAI `/v1/responses` request payload.
    let buildRequest (request: CallRequest) : Result<JDoc, ProviderError> = buildRequestWith None false request

    /// Build a streaming OpenAI `/v1/responses` request payload (`"stream": true`).
    let buildStreamRequest (request: CallRequest) : Result<JDoc, ProviderError> = buildRequestWith None true request

    let private decodeRequestInputImage (partDoc: JDoc) : ImageSource =
        match tryField "image_url" partDoc with
        | Some(DStr rawUrl) ->
            match tryParseDataUrl rawUrl with
            | Some base64Src -> base64Src
            | None -> ImageSource.Url(None, rawUrl)
        | Some(DObj _ as imgObj) ->
            match tryStr "url" imgObj with
            | Some rawUrl ->
                match tryParseDataUrl rawUrl with
                | Some base64Src -> base64Src
                | None -> ImageSource.Url(None, rawUrl)
            | None -> ImageSource.Unknown partDoc
        | _ -> ImageSource.Unknown partDoc

    let private decodeRequestMessageContent (contentOpt: JDoc option) : Result<ContentBlock list, ProviderError> =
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
                    | Some("input_text" | "output_text" | "text") ->
                        match tryStr "text" part with
                        | Some t -> Ok(ContentBlock.Text t)
                        | None ->
                            Error(
                                ProviderError.PermanentClient(
                                    400,
                                    "OpenAI Responses text content part is missing string field 'text'."
                                )
                            )
                    | Some "refusal" -> Ok(ContentBlock.Text(tryStr "refusal" part |> Option.defaultValue ""))
                    | Some "input_image" -> Ok(ContentBlock.Image(decodeRequestInputImage part))
                    | _ -> Ok(ContentBlock.Unknown part)
                | _ ->
                    Error(
                        ProviderError.PermanentClient(
                            400,
                            "OpenAI Responses message content array entries must be JSON objects."
                        )
                    ))
        | Some _ ->
            Error(
                ProviderError.PermanentClient(
                    400,
                    "OpenAI Responses message 'content' must be a string, null, or array of content parts."
                )
            )

    let private decodeRequestToolOutput (outputOpt: JDoc option) : Result<ToolResultContent, ProviderError> =
        match outputOpt with
        | None
        | Some DNull -> Ok(ToolResultContent.Text "")
        | Some(DStr s) -> Ok(ToolResultContent.Text s)
        | Some(DArr parts as rawArr) ->
            let texts =
                parts
                |> List.choose (fun p ->
                    match tryStr "type" p with
                    | Some("input_text" | "text") -> tryStr "text" p
                    | _ -> None)

            if not parts.IsEmpty && texts.Length = parts.Length then
                Ok(ToolResultContent.Text(String.concat "\n" texts))
            else
                Ok(ToolResultContent.Json rawArr)
        | Some(DObj _ as objDoc) -> Ok(ToolResultContent.Json objDoc)
        | Some other -> Ok(ToolResultContent.Unknown other)

    let private decodeRequestToolDefinition (toolDoc: JDoc) : Result<ToolDefinition, ProviderError> =
        match tryStr "type" toolDoc with
        | Some "function" ->
            let targetObj = tryField "function" toolDoc |> Option.defaultValue toolDoc

            match tryStr "name" targetObj with
            | Some name when not (String.IsNullOrWhiteSpace name) ->
                let schema = tryField "parameters" targetObj |> Option.defaultValue (DObj [])

                Ok {
                    Name = name
                    Description = tryStr "description" targetObj |> Option.defaultValue ""
                    InputSchema = schema
                    Strict = tryBool "strict" targetObj
                }
            | _ ->
                Error(
                    ProviderError.PermanentClient(
                        400,
                        "OpenAI Responses function tool definition requires non-empty 'name'."
                    )
                )
        | _ -> Error(ProviderError.PermanentClient(400, "OpenAI Responses tool definition requires 'type = function'."))

    let private decodeRequestToolChoice (choiceDoc: JDoc) : ToolChoice =
        match choiceDoc with
        | DStr "auto" -> ToolChoice.Auto
        | DStr "required" -> ToolChoice.Any
        | DStr "none" -> ToolChoice.None
        | DObj _ when tryStr "type" choiceDoc = Some "function" ->
            let nameOpt =
                tryStr "name" choiceDoc
                |> Option.orElseWith (fun () -> tryField "function" choiceDoc |> Option.bind (tryStr "name"))

            match nameOpt with
            | Some name when not (String.IsNullOrWhiteSpace name) -> ToolChoice.Specific name
            | _ -> ToolChoice.Unknown choiceDoc
        | _ -> ToolChoice.Unknown choiceDoc

    let private decodeRequestTextFormat (textDoc: JDoc) : OutputConstraint option =
        match tryField "format" textDoc with
        | None
        | Some DNull -> None
        | Some fmtDoc ->
            match tryStr "type" fmtDoc with
            | Some "json_object" -> Some OutputConstraint.JsonObject
            | Some "json_schema" ->
                match tryStr "name" fmtDoc, tryField "schema" fmtDoc with
                | Some name, Some schema when not (String.IsNullOrWhiteSpace name) ->
                    let descOpt = tryStr "description" fmtDoc
                    let strict = tryBool "strict" fmtDoc |> Option.defaultValue false
                    Some(OutputConstraint.JsonSchema(name, descOpt, schema, strict))
                | _ -> Some(OutputConstraint.Unknown fmtDoc)
            | Some "grammar" ->
                match tryStr "syntax" fmtDoc, tryStr "definition" fmtDoc with
                | Some syn, Some def -> Some(OutputConstraint.Grammar(syn, def))
                | _ -> Some(OutputConstraint.Unknown fmtDoc)
            | _ -> Some(OutputConstraint.Unknown fmtDoc)

    let private decodeRequestReasoning (reasoningDoc: JDoc) : EffortLevel option * ThinkingMode option =
        match reasoningDoc with
        | DObj fields ->
            let effortOpt = tryStr "effort" reasoningDoc |> Option.map EffortLevel.ofWire

            let thinkingOpt =
                match tryStr "summary" reasoningDoc with
                | Some _ -> Some ThinkingMode.Adaptive
                | None ->
                    let unknownKeys =
                        fields |> List.exists (fun (k, _) -> k <> "effort" && k <> "summary")

                    if unknownKeys then
                        Some(ThinkingMode.Unknown reasoningDoc)
                    else
                        None

            effortOpt, thinkingOpt
        | _ -> None, Some(ThinkingMode.Unknown reasoningDoc)

    /// Decode an outbound OpenAI `/v1/responses` request payload back into a typed `CallRequest`.
    let readRequest (doc: JDoc) : Result<CallRequest, ProviderError> =
        match doc with
        | DObj _ ->
            match tryStr "model" doc with
            | None ->
                Error(
                    ProviderError.PermanentClient(400, "OpenAI Responses request is missing required 'model' string.")
                )
            | Some rawModel when String.IsNullOrWhiteSpace rawModel ->
                Error(ProviderError.PermanentClient(400, "OpenAI Responses request 'model' must be non-empty."))
            | Some rawModel ->
                let systemBlocks = ResizeArray<ContentBlock>()

                match tryStr "instructions" doc with
                | Some instr when not (String.IsNullOrWhiteSpace instr) -> systemBlocks.Add(ContentBlock.Text instr)
                | _ -> ()

                let inputRes =
                    match tryField "input" doc with
                    | Some(DStr singleText) -> Ok [ Message.userText singleText ]
                    | Some(DArr rawItems) ->
                        let emitted = ResizeArray<Message>()
                        let mutable seenTurn = systemBlocks.Count > 0
                        let mutable toolNames = Map.empty<string, string>

                        let appendRoleBlocks (role: MessageRole) (blocks: ContentBlock list) =
                            if emitted.Count > 0 && emitted[emitted.Count - 1].Role = role then
                                let lastIdx = emitted.Count - 1
                                let prev = emitted[lastIdx]

                                emitted[lastIdx] <- {
                                    prev with
                                        Content = prev.Content @ blocks
                                }
                            else
                                emitted.Add { Role = role; Content = blocks }

                        let rec loopItems rem =
                            match rem with
                            | [] -> Ok(List.ofSeq emitted)
                            | itemDoc :: rest ->
                                match itemDoc with
                                | DObj _ ->
                                    match tryStr "type" itemDoc, tryStr "role" itemDoc with
                                    | (Some "message" | None), Some roleWire ->
                                        match decodeRequestMessageContent (tryField "content" itemDoc) with
                                        | Error err -> Error err
                                        | Ok blocks ->
                                            if roleWire = "system" && not seenTurn then
                                                for b in blocks do
                                                    systemBlocks.Add b
                                            else
                                                seenTurn <- true
                                                appendRoleBlocks (MessageRole.ofWire roleWire) blocks

                                            loopItems rest
                                    | Some "reasoning", _ ->
                                        seenTurn <- true

                                        let summaryText =
                                            match tryField "summary" itemDoc |> Option.bind asArray with
                                            | Some sArr -> sArr |> List.choose (tryStr "text") |> String.concat "\n"
                                            | None -> ""

                                        let encOpt = tryStr "encrypted_content" itemDoc

                                        let thinkBlock =
                                            match summaryText, encOpt with
                                            | "", Some enc when not (String.IsNullOrEmpty enc) ->
                                                ContentBlock.RedactedThinking enc
                                            | txt, eOpt -> ContentBlock.Thinking(txt, eOpt)

                                        appendRoleBlocks MessageRole.Assistant [ thinkBlock ]
                                        loopItems rest
                                    | Some "function_call", _ ->
                                        seenTurn <- true

                                        let callIdOpt =
                                            tryStr "call_id" itemDoc
                                            |> Option.orElseWith (fun () -> tryStr "id" itemDoc)

                                        match callIdOpt, tryStr "name" itemDoc with
                                        | Some callId, Some name when
                                            not (String.IsNullOrWhiteSpace callId)
                                            && not (String.IsNullOrWhiteSpace name)
                                            ->
                                            let rawArgs = tryStr "arguments" itemDoc |> Option.defaultValue "{}"

                                            match
                                                parseJsonArguments "OpenAI Responses request function_call" rawArgs
                                            with
                                            | Error err -> Error err
                                            | Ok argsDoc ->
                                                toolNames <- Map.add callId name toolNames

                                                appendRoleBlocks MessageRole.Assistant [
                                                    ContentBlock.ToolUse(callId, name, argsDoc)
                                                ]

                                                loopItems rest
                                        | _ ->
                                            Error(
                                                ProviderError.PermanentClient(
                                                    400,
                                                    "OpenAI Responses 'function_call' item requires non-empty 'call_id' and 'name'."
                                                )
                                            )
                                    | Some "function_call_output", _ ->
                                        seenTurn <- true

                                        match tryStr "call_id" itemDoc with
                                        | Some callId when not (String.IsNullOrWhiteSpace callId) ->
                                            match decodeRequestToolOutput (tryField "output" itemDoc) with
                                            | Error err -> Error err
                                            | Ok resContent ->
                                                let isErr = tryBool "is_error" itemDoc |> Option.defaultValue false
                                                let resolvedName = Map.tryFind callId toolNames

                                                appendRoleBlocks MessageRole.User [
                                                    ContentBlock.ToolResult(callId, resolvedName, resContent, isErr)
                                                ]

                                                loopItems rest
                                        | _ ->
                                            Error(
                                                ProviderError.PermanentClient(
                                                    400,
                                                    "OpenAI Responses 'function_call_output' item requires non-empty 'call_id'."
                                                )
                                            )
                                    | _ ->
                                        seenTurn <- true

                                        let targetRole =
                                            if emitted.Count > 0 then
                                                emitted[emitted.Count - 1].Role
                                            else
                                                MessageRole.User

                                        appendRoleBlocks targetRole [ ContentBlock.Unknown itemDoc ]
                                        loopItems rest
                                | _ ->
                                    Error(
                                        ProviderError.PermanentClient(
                                            400,
                                            "OpenAI Responses 'input' array items must be JSON objects."
                                        )
                                    )

                        loopItems rawItems
                    | _ ->
                        Error(
                            ProviderError.PermanentClient(
                                400,
                                "OpenAI Responses request requires 'input' as a string or array of items."
                            )
                        )

                let toolsRes =
                    match tryField "tools" doc with
                    | None
                    | Some DNull -> Ok []
                    | Some(DArr rawTools) -> mapResultList decodeRequestToolDefinition rawTools
                    | Some _ ->
                        Error(
                            ProviderError.PermanentClient(400, "OpenAI Responses request 'tools' must be a JSON array.")
                        )

                let maxTokRes =
                    match tryField "max_output_tokens" doc with
                    | None
                    | Some DNull -> Ok None
                    | Some mtDoc ->
                        match asInt mtDoc with
                        | Some n when n > 0 -> Ok(Some n)
                        | _ ->
                            Error(
                                ProviderError.PermanentClient(
                                    400,
                                    "OpenAI Responses 'max_output_tokens' must be a positive integer."
                                )
                            )

                match inputRes, toolsRes, maxTokRes with
                | Error err, _, _ -> Error err
                | _, Error err, _ -> Error err
                | _, _, Error err -> Error err
                | Ok msgs, Ok tools, Ok maxTokOpt ->
                    let effortOpt, thinkingOpt =
                        match tryField "reasoning" doc with
                        | None
                        | Some DNull -> None, None
                        | Some rDoc -> decodeRequestReasoning rDoc

                    let responseSchemaOpt = tryField "text" doc |> Option.bind decodeRequestTextFormat

                    let options: CallOptions = {
                        Model = Some(rawModel.Trim())
                        MaxTokens = maxTokOpt
                        Temperature = tryFloat "temperature" doc
                        Effort = effortOpt
                        Thinking = thinkingOpt
                        CacheHints = []
                        ToolChoice = tryField "tool_choice" doc |> Option.map decodeRequestToolChoice
                        ResponseSchema = responseSchemaOpt
                        StopSequences = []
                    }

                    Ok {
                        System = List.ofSeq systemBlocks
                        Messages = msgs
                        Tools = tools
                        Options = options
                    }
        | _ -> Error(ProviderError.PermanentClient(400, "OpenAI Responses request payload must be a JSON object."))

    /// Parse an outbound OpenAI `/v1/responses` JSON text body into a typed `CallRequest`.
    let readRequestJson (json: string) : Result<CallRequest, ProviderError> =
        readDoc "OpenAI Responses request" json |> Result.bind readRequest

    let private parseUsage (usageDoc: JDoc) : Usage option =
        match tryInt "input_tokens" usageDoc, tryInt "output_tokens" usageDoc with
        | Some inputTokens, Some outputTokens ->
            let cachedOpt =
                tryField "input_tokens_details" usageDoc |> Option.bind (tryInt "cached_tokens")

            let reasoningOpt =
                tryField "output_tokens_details" usageDoc
                |> Option.bind (tryInt "reasoning_tokens")

            let uncachedInput = max 0 (inputTokens - Option.defaultValue 0 cachedOpt)

            let baseUsage =
                Usage.create uncachedInput outputTokens |> Usage.withCache cachedOpt None

            match reasoningOpt with
            | Some r -> Some(Usage.withReasoning ReasoningSplitSource.ProviderDetail r baseUsage)
            | None -> Some baseUsage
        | _ -> None

    let private outputItemsHaveRefusal (items: JDoc list) : bool =
        items
        |> List.exists (fun itemDoc ->
            tryStr "type" itemDoc = Some "message"
            && (tryField "content" itemDoc
                |> Option.bind asArray
                |> Option.defaultValue []
                |> List.exists (fun part ->
                    tryStr "type" part = Some "refusal"
                    && (tryStr "refusal" part
                        |> Option.orElseWith (fun () -> tryStr "text" part)
                        |> Option.exists (fun r -> r <> "")))))

    let private mapResponseStatus (hasToolUse: bool) (hasRefusal: bool) (doc: JDoc) : StopReason =
        if hasToolUse then
            StopReason.ToolUse
        else
            match tryStr "status" doc with
            | Some "completed"
            | None ->
                if hasRefusal then
                    StopReason.ContentFilter
                else
                    StopReason.EndTurn
            | Some "incomplete" ->
                match tryField "incomplete_details" doc |> Option.bind (tryStr "reason") with
                | Some "max_output_tokens" -> StopReason.MaxTokens
                | Some "content_filter" -> StopReason.ContentFilter
                | Some other -> StopReason.Unknown other
                | None -> StopReason.Unknown "incomplete"
            | Some other -> StopReason.Unknown other

    let private parseOutputItem (itemDoc: JDoc) : Result<ContentBlock list, ProviderError> =
        match tryStr "type" itemDoc with
        | Some "reasoning" ->
            let summaryText =
                tryField "summary" itemDoc
                |> Option.bind asArray
                |> Option.defaultValue []
                |> List.choose (fun part ->
                    match tryStr "type" part with
                    | Some "summary_text" -> tryStr "text" part
                    | _ -> None)
                |> String.concat ""

            let sigOpt = tryStr "encrypted_content" itemDoc

            if summaryText = "" && sigOpt.IsNone then
                Ok []
            else
                Ok [ ContentBlock.Thinking(summaryText, sigOpt) ]

        | Some "message" ->
            let parts =
                tryField "content" itemDoc |> Option.bind asArray |> Option.defaultValue []

            let blocks =
                parts
                |> List.map (fun part ->
                    match tryStr "type" part with
                    | Some "output_text" ->
                        match tryStr "text" part with
                        | Some text -> ContentBlock.Text text
                        | None -> ContentBlock.Unknown part
                    | Some "refusal" ->
                        match tryStr "refusal" part |> Option.orElseWith (fun () -> tryStr "text" part) with
                        | Some refusal -> ContentBlock.Text refusal
                        | None -> ContentBlock.Unknown part
                    | _ -> ContentBlock.Unknown part)

            Ok blocks

        | Some "function_call" ->
            let callIdOpt =
                tryStr "call_id" itemDoc |> Option.orElseWith (fun () -> tryStr "id" itemDoc)

            match callIdOpt, tryStr "name" itemDoc with
            | Some callId, Some name ->
                let rawArgs = tryStr "arguments" itemDoc |> Option.defaultValue "{}"

                let argsResult =
                    if String.IsNullOrWhiteSpace rawArgs then
                        Ok(DObj [])
                    else
                        readDoc (sprintf "OpenAI Responses function_call '%s' arguments" name) rawArgs

                match argsResult with
                | Ok argsDoc -> Ok [ ContentBlock.ToolUse(callId, name, argsDoc) ]
                | Error err -> Error err
            | _ ->
                Error(
                    ProviderError.MalformedResponse
                        "OpenAI Responses function_call item is missing required 'call_id' or 'name'."
                )

        | _ -> Ok [ ContentBlock.Unknown itemDoc ]

    let private classifyResponsesError (errObj: JDoc) : ProviderError =
        let code =
            tryStr "code" errObj |> Option.orElseWith (fun () -> tryStr "type" errObj)

        let msg =
            tryStr "message" errObj
            |> Option.defaultValue "OpenAI Responses API reported an error."

        match code with
        | Some "rate_limit_exceeded" -> ProviderError.RateLimited(Some 429, None, msg)
        | Some "server_error" -> ProviderError.TransientServer(500, None, msg)
        | _ -> ProviderError.PermanentClient(400, msg)

    /// Parse a non-streaming OpenAI `/v1/responses` JSON response document into a `CallResponse`.
    let readResponse (doc: JDoc) : Result<CallResponse, ProviderError> =
        match doc with
        | DObj _ ->
            match tryField "error" doc with
            | Some errObj when errObj <> DNull -> Error(classifyResponsesError errObj)
            | _ ->
                if tryStr "status" doc = Some "failed" then
                    Error(ProviderError.PermanentClient(400, "OpenAI Responses execution status was 'failed'."))
                else
                    match tryField "output" doc |> Option.bind asArray with
                    | None ->
                        Error(
                            ProviderError.MalformedResponse "OpenAI Responses payload is missing array field 'output'."
                        )
                    | Some rawItems ->
                        match mapResultList parseOutputItem rawItems with
                        | Error err -> Error err
                        | Ok blockLists ->
                            let blocks = List.concat blockLists

                            let hasToolUse =
                                blocks
                                |> List.exists (function
                                    | ContentBlock.ToolUse _ -> true
                                    | _ -> false)

                            let hasRefusal = outputItemsHaveRefusal rawItems
                            let stopReason = mapResponseStatus hasToolUse hasRefusal doc
                            let usage = tryField "usage" doc |> Option.bind parseUsage

                            Ok {
                                Model = tryStr "model" doc
                                Content = blocks
                                StopReason = stopReason
                                Usage = usage
                                ModelOutcome = None
                            }
        | _ -> Error(ProviderError.MalformedResponse "OpenAI Responses root must be a JSON object.")

    /// Parse a non-streaming OpenAI `/v1/responses` JSON text body into a `CallResponse`.
    let readResponseJson (json: string) : Result<CallResponse, ProviderError> =
        readDoc "OpenAI Responses payload" json |> Result.bind readResponse

    /// Immutable state threaded across OpenAI Responses API SSE frames.
    type StreamState = private {
        Model: string option
        HasToolUse: bool
        HasRefusal: bool
        Stopped: bool
    }

    /// Initial immutable state before the first OpenAI Responses SSE frame.
    let initialStreamState: StreamState = {
        Model = None
        HasToolUse = false
        HasRefusal = false
        Stopped = false
    }

    /// Model identifier captured from OpenAI Responses SSE events, when received.
    let streamModel (state: StreamState) : string option = state.Model

    /// Pure single-frame SSE transition for OpenAI Responses API streams.
    let stepStream (state: StreamState) (frame: EventFrame) : StreamState * StreamEvent list =
        let rawData = frame.Data.Trim()

        if String.IsNullOrEmpty rawData then
            state, []
        elif rawData = "[DONE]" then
            if state.Stopped then
                state, []
            else
                let reason =
                    if state.HasToolUse then StopReason.ToolUse
                    elif state.HasRefusal then StopReason.ContentFilter
                    else StopReason.EndTurn

                { state with Stopped = true }, [ StreamEvent.MessageStop reason ]
        else
            match readDoc "OpenAI Responses SSE frame" rawData with
            | Error err -> state, [ StreamEvent.StreamError err ]
            | Ok doc ->
                let eventType =
                    match frame.Event with
                    | Some e when not (String.IsNullOrWhiteSpace e) && e <> "message" -> Some(e.Trim())
                    | _ -> tryStr "type" doc

                match eventType with
                | Some "response.created"
                | Some "response.in_progress" ->
                    let modelOpt =
                        tryField "response" doc
                        |> Option.bind (tryStr "model")
                        |> Option.orElse state.Model

                    { state with Model = modelOpt }, []

                | Some "response.reasoning_summary_text.delta"
                | Some "response.reasoning_text.delta" ->
                    let outIdx = tryInt "output_index" doc |> Option.defaultValue 0
                    let delta = tryStr "delta" doc |> Option.defaultValue ""

                    if delta = "" then
                        state, []
                    else
                        state, [ StreamEvent.ThinkingDelta(outIdx, delta, None) ]

                | Some "response.output_text.delta" ->
                    let outIdx = tryInt "output_index" doc |> Option.defaultValue 0
                    let delta = tryStr "delta" doc |> Option.defaultValue ""

                    if delta = "" then
                        state, []
                    else
                        state, [ StreamEvent.TextDelta(outIdx, delta) ]

                | Some "response.refusal.delta" ->
                    let outIdx = tryInt "output_index" doc |> Option.defaultValue 0
                    let delta = tryStr "delta" doc |> Option.defaultValue ""
                    let nextState = { state with HasRefusal = true }

                    if delta = "" then
                        nextState, []
                    else
                        nextState, [ StreamEvent.TextDelta(outIdx, delta) ]

                | Some "response.refusal.done" -> { state with HasRefusal = true }, []

                | Some "response.output_item.added" ->
                    let outIdx = tryInt "output_index" doc |> Option.defaultValue 0

                    match tryField "item" doc with
                    | None -> state, []
                    | Some item ->
                        match tryStr "type" item with
                        | Some "function_call" ->
                            let callId =
                                tryStr "call_id" item
                                |> Option.orElseWith (fun () -> tryStr "id" item)
                                |> Option.defaultValue ""

                            let name = tryStr "name" item |> Option.defaultValue ""
                            let rawArgs = tryStr "arguments" item |> Option.defaultValue ""
                            let startEvt = StreamEvent.ToolUseStart(outIdx, callId, name)

                            let argEvts =
                                if rawArgs <> "" then
                                    [ StreamEvent.ToolInputDelta(outIdx, rawArgs) ]
                                else
                                    []

                            { state with HasToolUse = true }, startEvt :: argEvts
                        | Some "reasoning" ->
                            match tryStr "encrypted_content" item with
                            | Some enc when enc <> "" -> state, [ StreamEvent.ThinkingDelta(outIdx, "", Some enc) ]
                            | _ -> state, []
                        | _ -> state, []

                | Some "response.function_call_arguments.delta" ->
                    let outIdx = tryInt "output_index" doc |> Option.defaultValue 0
                    let delta = tryStr "delta" doc |> Option.defaultValue ""

                    if delta = "" then
                        state, []
                    else
                        { state with HasToolUse = true }, [ StreamEvent.ToolInputDelta(outIdx, delta) ]

                | Some "response.completed"
                | Some "response.incomplete" ->
                    let respDoc = tryField "response" doc |> Option.defaultValue doc
                    let modelOpt = tryStr "model" respDoc |> Option.orElse state.Model

                    let outputItems =
                        tryField "output" respDoc |> Option.bind asArray |> Option.defaultValue []

                    let outputHasCall =
                        outputItems
                        |> List.exists (fun item -> tryStr "type" item = Some "function_call")

                    let hasToolUse = state.HasToolUse || outputHasCall
                    let hasRefusal = state.HasRefusal || outputItemsHaveRefusal outputItems
                    let usageOpt = tryField "usage" respDoc |> Option.bind parseUsage
                    let stopReason = mapResponseStatus hasToolUse hasRefusal respDoc

                    let usageEvts =
                        match usageOpt with
                        | Some u -> [ StreamEvent.UsageDelta u ]
                        | None -> []

                    let stopEvts =
                        if state.Stopped then
                            []
                        else
                            [ StreamEvent.MessageStop stopReason ]

                    {
                        state with
                            Model = modelOpt
                            HasToolUse = hasToolUse
                            Stopped = true
                    },
                    usageEvts @ stopEvts

                | Some "response.failed" ->
                    let respDoc = tryField "response" doc |> Option.defaultValue doc

                    let err =
                        match tryField "error" respDoc with
                        | Some errObj when errObj <> DNull -> classifyResponsesError errObj
                        | _ -> ProviderError.PermanentClient(400, "OpenAI Responses stream failed.")

                    { state with Stopped = true }, [ StreamEvent.StreamError err ]

                | Some "error" ->
                    let errObj = tryField "error" doc |> Option.defaultValue doc
                    { state with Stopped = true }, [ StreamEvent.StreamError(classifyResponsesError errObj) ]

                | _ -> state, []
