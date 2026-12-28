// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

namespace Fuaran.AI

open System
open Fuaran.Core
open Fuaran.AI.AiWireHelpers

/// Pure, immutable wire and SSE streaming mappings for Google Gemini (`generateContent`, `streamGenerateContent`, and `batchEmbedContents`).
[<RequireQualifiedAccess>]
module Gemini =

    [<Literal>]
    let DefaultBaseUrl = "https://generativelanguage.googleapis.com"

    [<Literal>]
    let private CallIdPrefix = "gemini_call_"

    [<Literal>]
    let private SignatureMarker = "#sig="

    /// Normalise a Gemini model identifier to its `"models/<id>"` resource path segment.
    let normaliseModelResource (model: string) : string =
        let trimmed = if isNull model then "" else model.Trim()

        if trimmed.StartsWith("models/", StringComparison.OrdinalIgnoreCase) then
            "models/" + trimmed.Substring 7
        else
            "models/" + trimmed

    let private normalizeOrigin (baseUrl: string) : string =
        let raw =
            if String.IsNullOrWhiteSpace baseUrl then
                DefaultBaseUrl
            else
                baseUrl

        let trimmed = raw.Trim().TrimEnd('/')

        if trimmed.EndsWith("/v1beta", StringComparison.OrdinalIgnoreCase) then
            trimmed
        else
            trimmed + "/v1beta"

    /// Resolve the `generateContent` endpoint URL for `model` against a configurable `baseUrl`.
    let generateContentUrl (baseUrl: string) (model: string) : string =
        sprintf "%s/%s:generateContent" (normalizeOrigin baseUrl) (normaliseModelResource model)

    /// Resolve the SSE `streamGenerateContent?alt=sse` endpoint URL for `model` against a configurable `baseUrl`.
    let streamGenerateContentUrl (baseUrl: string) (model: string) : string =
        sprintf "%s/%s:streamGenerateContent?alt=sse" (normalizeOrigin baseUrl) (normaliseModelResource model)

    /// Resolve the `batchEmbedContents` endpoint URL for `model` against a configurable `baseUrl`.
    let batchEmbedContentsUrl (baseUrl: string) (model: string) : string =
        sprintf "%s/%s:batchEmbedContents" (normalizeOrigin baseUrl) (normaliseModelResource model)

    /// Mint a deterministic Gemini tool-call identifier carrying any opaque `thoughtSignature` across turns.
    let toolIdWithThoughtSignature (index: int) (toolName: string) (thoughtSignature: string option) : string =
        let baseId = sprintf "%s%d:%s" CallIdPrefix index toolName

        match thoughtSignature with
        | Some s when not (String.IsNullOrEmpty s) -> baseId + SignatureMarker + s
        | _ -> baseId

    /// Extract a preserved Gemini `thoughtSignature` from a `ToolUse` call identifier when present.
    let tryThoughtSignatureOfToolId (toolUseId: string) : string option =
        if
            isNull toolUseId
            || not (toolUseId.StartsWith(CallIdPrefix, StringComparison.Ordinal))
        then
            None
        else
            let idx = toolUseId.IndexOf(SignatureMarker, StringComparison.Ordinal)

            if idx > 0 && idx + SignatureMarker.Length < toolUseId.Length then
                Some(toolUseId.Substring(idx + SignatureMarker.Length))
            else
                None

    let private encodeImagePart (source: ImageSource) : JDoc =
        match source with
        | ImageSource.Base64(mediaType, data) ->
            DObj [ "inlineData", DObj [ "mimeType", DStr mediaType; "data", DStr data ] ]
        | ImageSource.Url(mediaTypeOpt, url) ->
            let mt = Option.defaultValue "application/octet-stream" mediaTypeOpt
            DObj [ "fileData", DObj [ "mimeType", DStr mt; "fileUri", DStr url ] ]
        | ImageSource.Unknown raw -> raw

    let private encodeToolResultResponseObject (content: ToolResultContent) (isError: bool) : JDoc =
        let errorFields = if isError then [ "is_error", DBool true ] else []

        match content with
        | ToolResultContent.Json(DObj fields) ->
            let hasIsError = fields |> List.exists (fun (k, _) -> k = "is_error")

            if isError && not hasIsError then
                DObj(fields @ errorFields)
            else
                DObj fields
        | ToolResultContent.Json value -> DObj([ "result", value ] @ errorFields)
        | ToolResultContent.Text text ->
            let key = if isError then "error" else "output"
            DObj([ key, DStr text ] @ errorFields)
        | ToolResultContent.Unknown(DObj fields) -> DObj fields
        | ToolResultContent.Unknown raw -> DObj([ "result", raw ] @ errorFields)

    let private encodePart (toolIndex: Map<string, string>) (block: ContentBlock) : Result<JDoc, ProviderError> =
        match block with
        | ContentBlock.Text text -> Ok(DObj [ "text", DStr text ])
        | ContentBlock.Image source -> Ok(encodeImagePart source)
        | ContentBlock.Thinking(text, sigOpt) ->
            Ok(
                DObj(
                    [ "text", DStr text; "thought", DBool true ]
                    @ optField "thoughtSignature" DStr sigOpt
                )
            )
        | ContentBlock.RedactedThinking data ->
            Ok(DObj [ "text", DStr ""; "thought", DBool true; "thoughtSignature", DStr data ])
        | ContentBlock.ToolUse(id, name, input) ->
            let callObj = DObj [ "name", DStr name; "args", input ]
            let sigOpt = tryThoughtSignatureOfToolId id
            Ok(DObj([ "functionCall", callObj ] @ optField "thoughtSignature" DStr sigOpt))
        | ContentBlock.ToolResult(toolUseId, toolName, content, isError) ->
            match resolveToolResultName toolIndex toolUseId toolName with
            | Error err -> Error err
            | Ok resolvedName ->
                let responseObj = encodeToolResultResponseObject content isError

                Ok(
                    DObj [
                        "functionResponse", DObj [ "name", DStr resolvedName; "response", responseObj ]
                    ]
                )
        | ContentBlock.GovernedBlock(summary, _payload, provenance) ->
            Ok(DObj [ "text", DStr(governedSafeText summary provenance) ])
        | ContentBlock.Unknown raw -> Ok raw

    let private encodeRole (role: MessageRole) : string =
        match role with
        | MessageRole.User -> "user"
        | MessageRole.Assistant -> "model"
        | MessageRole.Unknown "assistant" -> "model"
        | MessageRole.Unknown other -> other

    let private encodeMessage (toolIndex: Map<string, string>) (msg: Message) : Result<JDoc, ProviderError> =
        match mapResultList (encodePart toolIndex) msg.Content with
        | Error err -> Error err
        | Ok parts -> Ok(DObj [ "role", DStr(encodeRole msg.Role); "parts", DArr parts ])

    let private encodeFunctionDeclaration (tool: ToolDefinition) : JDoc =
        DObj [
            "name", DStr tool.Name
            "description", DStr tool.Description
            "parameters", tool.InputSchema
        ]

    let private encodeToolConfig (choice: ToolChoice) : JDoc =
        match choice with
        | ToolChoice.Auto -> DObj [ "functionCallingConfig", DObj [ "mode", DStr "AUTO" ] ]
        | ToolChoice.Any -> DObj [ "functionCallingConfig", DObj [ "mode", DStr "ANY" ] ]
        | ToolChoice.None -> DObj [ "functionCallingConfig", DObj [ "mode", DStr "NONE" ] ]
        | ToolChoice.Specific toolName ->
            DObj [
                "functionCallingConfig", DObj [ "mode", DStr "ANY"; "allowedFunctionNames", DArr [ DStr toolName ] ]
            ]
        | ToolChoice.Unknown raw -> raw

    let private encodeThinkingConfig (mode: ThinkingMode) : Result<JDoc, ProviderError> =
        match mode with
        | ThinkingMode.Disabled -> Ok(DObj [ "thinkingBudget", encodeInt 0; "includeThoughts", DBool false ])
        | ThinkingMode.Adaptive -> Ok(DObj [ "includeThoughts", DBool true ])
        | ThinkingMode.Budgeted budget when budget > 0 ->
            Ok(DObj [ "thinkingBudget", encodeInt budget; "includeThoughts", DBool true ])
        | ThinkingMode.Budgeted budget ->
            Error(
                ProviderError.Configuration(
                    sprintf "Gemini ThinkingMode.Budgeted requires a positive budget (got %d)." budget
                )
            )
        | ThinkingMode.Unknown raw -> Ok raw

    let private encodeResponseSchemaFields
        (constraintSpec: OutputConstraint)
        : Result<(string * JDoc) list, ProviderError> =
        match constraintSpec with
        | OutputConstraint.JsonObject -> Ok [ "responseMimeType", DStr "application/json" ]
        | OutputConstraint.JsonSchema(_name, _descOpt, schema, _strict) ->
            Ok [ "responseMimeType", DStr "application/json"; "responseSchema", schema ]
        | OutputConstraint.StrictJsonSchema(_schemaName, maxDepth, schema) ->
            toGeminiResponseSchemaDoc maxDepth schema
            |> Result.map (fun schemaDoc -> [
                "responseMimeType", DStr "application/json"
                "responseSchema", schemaDoc
            ])
        | OutputConstraint.Grammar(syntax, _) ->
            Error(
                ProviderError.SchemaUnsupported(
                    "grammar:" + syntax,
                    "Gemini generateContent does not support formal grammar output constraints."
                )
            )
        | OutputConstraint.GbnfGrammar _ ->
            Error(
                ProviderError.SchemaUnsupported(
                    "grammar:gbnf",
                    "Gemini generateContent does not support GBNF grammar output constraints."
                )
            )
        | OutputConstraint.XGrammar _ ->
            Error(
                ProviderError.SchemaUnsupported(
                    "grammar:xgrammar",
                    "Gemini generateContent does not support XGrammar output constraints."
                )
            )
        | OutputConstraint.LlGuidance _ ->
            Error(
                ProviderError.SchemaUnsupported(
                    "grammar:llguidance",
                    "Gemini generateContent does not support LLGuidance output constraints."
                )
            )
        | OutputConstraint.StructuralTag _ ->
            Error(
                ProviderError.SchemaUnsupported(
                    "structural_tag",
                    "Gemini generateContent does not support structural_tag output constraints."
                )
            )
        | OutputConstraint.Unknown raw -> Ok [ "responseSchema", raw ]

    /// Build a Gemini `generateContent` / `streamGenerateContent` request payload.
    /// (`stream` does not alter the Gemini JSON body, as streaming is selected by the `:streamGenerateContent?alt=sse` endpoint.)
    let buildRequestWith
        (defaultModel: string option)
        (_stream: bool)
        (request: CallRequest)
        : Result<JDoc, ProviderError> =
        match resolveModel defaultModel request.Options with
        | Error err -> Error err
        | Ok _resolvedModel ->
            match request.Options.MaxTokens with
            | Some maxTok when maxTok <= 0 ->
                Error(ProviderError.Configuration(sprintf "Gemini maxOutputTokens must be positive (got %d)." maxTok))
            | _ ->
                let toolIndex = buildToolNameIndex request.Messages

                let systemResult =
                    if request.System.IsEmpty then
                        Ok []
                    else
                        match mapResultList (encodePart toolIndex) request.System with
                        | Error err -> Error err
                        | Ok parts -> Ok [ "systemInstruction", DObj [ "parts", DArr parts ] ]

                let contentsResult = mapResultList (encodeMessage toolIndex) request.Messages

                let thinkingResult =
                    match request.Options.Thinking with
                    | None -> Ok None
                    | Some mode -> encodeThinkingConfig mode |> Result.map Some

                let schemaFieldsResult =
                    match request.Options.ResponseSchema with
                    | None -> Ok []
                    | Some spec -> encodeResponseSchemaFields spec

                match systemResult, contentsResult, thinkingResult, schemaFieldsResult with
                | Error err, _, _, _ -> Error err
                | _, Error err, _, _ -> Error err
                | _, _, Error err, _ -> Error err
                | _, _, _, Error err -> Error err
                | Ok systemField, Ok contentsJson, Ok thinkingOpt, Ok schemaFields ->
                    let toolsField =
                        if request.Tools.IsEmpty then
                            []
                        else
                            let decls = request.Tools |> List.map encodeFunctionDeclaration
                            [ "tools", DArr [ DObj [ "functionDeclarations", DArr decls ] ] ]

                    let stopField =
                        if request.Options.StopSequences.IsEmpty then
                            []
                        else
                            [ "stopSequences", DArr(request.Options.StopSequences |> List.map DStr) ]

                    let generationConfigMembers =
                        optField "maxOutputTokens" encodeInt request.Options.MaxTokens
                        @ optField "temperature" encodeFloat request.Options.Temperature
                        @ stopField
                        @ optField "thinkingConfig" id thinkingOpt
                        @ schemaFields

                    let genConfigField =
                        if generationConfigMembers.IsEmpty then
                            []
                        else
                            [ "generationConfig", DObj generationConfigMembers ]

                    Ok(
                        DObj(
                            systemField
                            @ [ "contents", DArr contentsJson ]
                            @ toolsField
                            @ optField "toolConfig" encodeToolConfig request.Options.ToolChoice
                            @ genConfigField
                        )
                    )

    /// Build a Gemini `generateContent` JSON request payload.
    let buildRequest (request: CallRequest) : Result<JDoc, ProviderError> = buildRequestWith None false request

    /// Build a Gemini `streamGenerateContent` JSON request payload.
    let buildStreamRequest (request: CallRequest) : Result<JDoc, ProviderError> = buildRequestWith None true request

    let private decodeRequestRole (roleOpt: string option) : MessageRole =
        match roleOpt with
        | None
        | Some "user" -> MessageRole.User
        | Some "model" -> MessageRole.Assistant
        | Some other -> MessageRole.Unknown other

    let private decodeRequestToolResultResponse (respOpt: JDoc option) : ToolResultContent * bool =
        match respOpt with
        | None
        | Some DNull -> ToolResultContent.Text "", false
        | Some(DObj fields as objDoc) ->
            let isError = tryBool "is_error" objDoc |> Option.defaultValue false

            let nonErrFields =
                if isError then
                    fields |> List.filter (fun (k, _) -> k <> "is_error")
                else
                    fields

            match nonErrFields with
            | [ ("output", DStr text) ] when not isError -> ToolResultContent.Text text, false
            | [ ("error", DStr text) ] when isError -> ToolResultContent.Text text, true
            | [ ("result", innerVal) ] when
                (match innerVal with
                 | DObj _ -> false
                 | _ -> true)
                ->
                ToolResultContent.Json innerVal, isError
            | _ -> ToolResultContent.Json(DObj nonErrFields), isError
        | Some other -> ToolResultContent.Unknown other, false

    let private decodeRequestToolConfig (toolCfgDoc: JDoc) : ToolChoice =
        match tryField "functionCallingConfig" toolCfgDoc with
        | Some fcObj ->
            match tryStr "mode" fcObj with
            | Some "AUTO" -> ToolChoice.Auto
            | Some "NONE" -> ToolChoice.None
            | Some "ANY" ->
                match tryField "allowedFunctionNames" fcObj |> Option.bind asArray with
                | Some [ DStr singleName ] when not (String.IsNullOrWhiteSpace singleName) ->
                    ToolChoice.Specific singleName
                | Some _ -> ToolChoice.Unknown toolCfgDoc
                | None -> ToolChoice.Any
            | _ -> ToolChoice.Unknown toolCfgDoc
        | None -> ToolChoice.Unknown toolCfgDoc

    let private decodeRequestThinkingConfig (thinkDoc: JDoc) : Result<ThinkingMode, ProviderError> =
        match tryField "thinkingBudget" thinkDoc, tryBool "includeThoughts" thinkDoc with
        | Some bDoc, Some false ->
            match asInt bDoc with
            | Some 0 -> Ok ThinkingMode.Disabled
            | Some n when n > 0 -> Ok(ThinkingMode.Budgeted n)
            | _ ->
                Error(
                    ProviderError.PermanentClient(
                        400,
                        "Gemini 'thinkingConfig.thinkingBudget' must be a non-negative integer."
                    )
                )
        | Some bDoc, _ ->
            match asInt bDoc with
            | Some 0 -> Ok ThinkingMode.Disabled
            | Some n when n > 0 -> Ok(ThinkingMode.Budgeted n)
            | _ ->
                Error(
                    ProviderError.PermanentClient(
                        400,
                        "Gemini 'thinkingConfig.thinkingBudget' must be a non-negative integer."
                    )
                )
        | None, Some true -> Ok ThinkingMode.Adaptive
        | None, Some false -> Ok ThinkingMode.Disabled
        | None, None -> Ok(ThinkingMode.Unknown thinkDoc)

    let private decodeRequestTools (toolsDoc: JDoc) : Result<ToolDefinition list, ProviderError> =
        match toolsDoc with
        | DArr toolGroups ->
            let decls = ResizeArray<ToolDefinition>()

            let rec loopGroups rem =
                match rem with
                | [] -> Ok(List.ofSeq decls)
                | grp :: rest ->
                    match tryField "functionDeclarations" grp with
                    | None
                    | Some DNull -> loopGroups rest
                    | Some(DArr rawDecls) ->
                        let rec loopDecls remDecls =
                            match remDecls with
                            | [] -> loopGroups rest
                            | d :: dRest ->
                                match tryStr "name" d with
                                | Some name when not (String.IsNullOrWhiteSpace name) ->
                                    decls.Add {
                                        Name = name
                                        Description = tryStr "description" d |> Option.defaultValue ""
                                        InputSchema = tryField "parameters" d |> Option.defaultValue (DObj [])
                                        Strict = None
                                    }

                                    loopDecls dRest
                                | _ ->
                                    Error(
                                        ProviderError.PermanentClient(
                                            400,
                                            "Gemini functionDeclaration requires non-empty 'name'."
                                        )
                                    )

                        loopDecls rawDecls
                    | Some _ ->
                        Error(
                            ProviderError.PermanentClient(400, "Gemini tool 'functionDeclarations' must be an array.")
                        )

            loopGroups toolGroups
        | _ -> Error(ProviderError.PermanentClient(400, "Gemini request 'tools' must be a JSON array."))

    /// Decode an outbound Gemini `generateContent` / `streamGenerateContent` request payload back into a typed `CallRequest`,
    /// accepting an optional `endpointModel` extracted from the `/v1beta/models/<model>:generateContent` URL path.
    let readRequestWith (endpointModel: string option) (doc: JDoc) : Result<CallRequest, ProviderError> =
        match doc with
        | DObj _ ->
            let mutable nextCallOrdinal = 0
            let mutable pendingCallsByName = Map.empty<string, string list>

            let decodeParts (rawParts: JDoc list) : Result<ContentBlock list, ProviderError> =
                let acc = ResizeArray<ContentBlock>()

                let rec loop rem =
                    match rem with
                    | [] -> Ok(List.ofSeq acc)
                    | part :: rest ->
                        match part with
                        | DObj _ ->
                            match tryField "functionCall" part with
                            | Some fcObj ->
                                match tryStr "name" fcObj with
                                | Some fnName when not (String.IsNullOrWhiteSpace fnName) ->
                                    let argsDoc = tryField "args" fcObj |> Option.defaultValue (DObj [])
                                    let sigOpt = tryStr "thoughtSignature" part

                                    let callId =
                                        match tryStr "id" fcObj with
                                        | Some explicitId when not (String.IsNullOrWhiteSpace explicitId) -> explicitId
                                        | _ ->
                                            let minted = toolIdWithThoughtSignature nextCallOrdinal fnName sigOpt
                                            nextCallOrdinal <- nextCallOrdinal + 1
                                            minted

                                    let existingQueue = Map.tryFind fnName pendingCallsByName |> Option.defaultValue []

                                    pendingCallsByName <- Map.add fnName (existingQueue @ [ callId ]) pendingCallsByName
                                    acc.Add(ContentBlock.ToolUse(callId, fnName, argsDoc))
                                    loop rest
                                | _ ->
                                    Error(
                                        ProviderError.PermanentClient(
                                            400,
                                            "Gemini 'functionCall' part requires non-empty 'name'."
                                        )
                                    )
                            | None ->
                                match tryField "functionResponse" part with
                                | Some frObj ->
                                    match tryStr "name" frObj with
                                    | Some fnName when not (String.IsNullOrWhiteSpace fnName) ->
                                        let callId =
                                            match tryStr "id" frObj with
                                            | Some explicitId when not (String.IsNullOrWhiteSpace explicitId) ->
                                                explicitId
                                            | _ ->
                                                match Map.tryFind fnName pendingCallsByName with
                                                | Some(headId :: tailIds) ->
                                                    pendingCallsByName <- Map.add fnName tailIds pendingCallsByName
                                                    headId
                                                | _ -> sprintf "gemini_response_%s" fnName

                                        let content, isErr = decodeRequestToolResultResponse (tryField "response" frObj)

                                        acc.Add(ContentBlock.ToolResult(callId, Some fnName, content, isErr))
                                        loop rest
                                    | _ ->
                                        Error(
                                            ProviderError.PermanentClient(
                                                400,
                                                "Gemini 'functionResponse' part requires non-empty 'name'."
                                            )
                                        )
                                | None ->
                                    if tryBool "thought" part = Some true then
                                        let txt = tryStr "text" part |> Option.defaultValue ""
                                        let sigOpt = tryStr "thoughtSignature" part

                                        let thinkBlk =
                                            match txt, sigOpt with
                                            | "", Some s when not (String.IsNullOrEmpty s) ->
                                                ContentBlock.RedactedThinking s
                                            | t, sOpt -> ContentBlock.Thinking(t, sOpt)

                                        acc.Add thinkBlk
                                        loop rest
                                    else
                                        match tryField "inlineData" part with
                                        | Some inObj ->
                                            match tryStr "mimeType" inObj, tryStr "data" inObj with
                                            | Some mt, Some d ->
                                                acc.Add(ContentBlock.Image(ImageSource.Base64(mt, d)))
                                                loop rest
                                            | _ ->
                                                acc.Add(ContentBlock.Image(ImageSource.Unknown part))
                                                loop rest
                                        | None ->
                                            match tryField "fileData" part with
                                            | Some fdObj ->
                                                match tryStr "fileUri" fdObj with
                                                | Some uri ->
                                                    let mtOpt = tryStr "mimeType" fdObj
                                                    acc.Add(ContentBlock.Image(ImageSource.Url(mtOpt, uri)))
                                                    loop rest
                                                | None ->
                                                    acc.Add(ContentBlock.Image(ImageSource.Unknown part))
                                                    loop rest
                                            | None ->
                                                match tryField "text" part with
                                                | Some(DStr t) ->
                                                    acc.Add(ContentBlock.Text t)
                                                    loop rest
                                                | _ ->
                                                    acc.Add(ContentBlock.Unknown part)
                                                    loop rest
                        | _ ->
                            Error(
                                ProviderError.PermanentClient(
                                    400,
                                    "Gemini request 'parts' array entries must be JSON objects."
                                )
                            )

                loop rawParts

            let systemRes =
                match tryField "systemInstruction" doc with
                | None
                | Some DNull -> Ok []
                | Some(DStr s) -> Ok [ ContentBlock.Text s ]
                | Some sysObj ->
                    match tryField "parts" sysObj with
                    | Some(DArr sysParts) -> decodeParts sysParts
                    | _ ->
                        Error(
                            ProviderError.PermanentClient(400, "Gemini 'systemInstruction' requires a 'parts' array.")
                        )

            let contentsRes =
                match tryField "contents" doc with
                | Some(DArr rawMsgs) ->
                    rawMsgs
                    |> mapResultList (fun msgDoc ->
                        match tryField "parts" msgDoc with
                        | Some(DArr rawParts) ->
                            decodeParts rawParts
                            |> Result.map (fun blocks -> {
                                Role = decodeRequestRole (tryStr "role" msgDoc)
                                Content = blocks
                            })
                        | _ ->
                            Error(
                                ProviderError.PermanentClient(
                                    400,
                                    "Gemini 'contents' message requires a 'parts' array."
                                )
                            ))
                | _ -> Error(ProviderError.PermanentClient(400, "Gemini request is missing required 'contents' array."))

            let toolsRes =
                match tryField "tools" doc with
                | None
                | Some DNull -> Ok []
                | Some tDoc -> decodeRequestTools tDoc

            let genCfgOpt = tryField "generationConfig" doc

            let maxTokRes =
                match genCfgOpt |> Option.bind (tryField "maxOutputTokens") with
                | None
                | Some DNull -> Ok None
                | Some mtDoc ->
                    match asInt mtDoc with
                    | Some n when n > 0 -> Ok(Some n)
                    | _ ->
                        Error(
                            ProviderError.PermanentClient(
                                400,
                                "Gemini 'generationConfig.maxOutputTokens' must be a positive integer."
                            )
                        )

            let thinkingRes =
                match genCfgOpt |> Option.bind (tryField "thinkingConfig") with
                | None
                | Some DNull -> Ok None
                | Some tDoc -> decodeRequestThinkingConfig tDoc |> Result.map Some

            let stopRes =
                match genCfgOpt |> Option.bind (tryField "stopSequences") with
                | None
                | Some DNull -> Ok []
                | Some(DArr items) ->
                    if items |> List.forall (fun x -> Option.isSome (asString x)) then
                        Ok(items |> List.choose asString)
                    else
                        Error(
                            ProviderError.PermanentClient(
                                400,
                                "Gemini 'generationConfig.stopSequences' entries must be strings."
                            )
                        )
                | Some _ ->
                    Error(
                        ProviderError.PermanentClient(
                            400,
                            "Gemini 'generationConfig.stopSequences' must be an array of strings."
                        )
                    )

            match systemRes, contentsRes, toolsRes, maxTokRes, thinkingRes, stopRes with
            | Error err, _, _, _, _, _ -> Error err
            | _, Error err, _, _, _, _ -> Error err
            | _, _, Error err, _, _, _ -> Error err
            | _, _, _, Error err, _, _ -> Error err
            | _, _, _, _, Error err, _ -> Error err
            | _, _, _, _, _, Error err -> Error err
            | Ok sysBlocks, Ok msgs, Ok tools, Ok maxTokOpt, Ok thinkingOpt, Ok stopSeqs ->
                let resolvedModelOpt =
                    let candidate =
                        tryStr "model" doc
                        |> Option.filter (fun s -> not (String.IsNullOrWhiteSpace s))
                        |> Option.orElse (endpointModel |> Option.filter (fun s -> not (String.IsNullOrWhiteSpace s)))

                    candidate
                    |> Option.map (fun raw ->
                        let trimmed = raw.Trim()

                        if trimmed.StartsWith("models/", StringComparison.OrdinalIgnoreCase) then
                            trimmed.Substring 7
                        else
                            trimmed)

                let responseSchemaOpt =
                    match genCfgOpt with
                    | None -> None
                    | Some gc ->
                        match tryStr "responseMimeType" gc, tryField "responseSchema" gc with
                        | Some "application/json", Some schemaDoc ->
                            Some(OutputConstraint.JsonSchema("response_schema", None, schemaDoc, false))
                        | Some "application/json", None -> Some OutputConstraint.JsonObject
                        | None, Some schemaDoc -> Some(OutputConstraint.Unknown schemaDoc)
                        | _ -> None

                let options: CallOptions = {
                    Model = resolvedModelOpt
                    MaxTokens = maxTokOpt
                    Temperature = genCfgOpt |> Option.bind (tryFloat "temperature")
                    Effort = None
                    Thinking = thinkingOpt
                    CacheHints = []
                    ToolChoice = tryField "toolConfig" doc |> Option.map decodeRequestToolConfig
                    ResponseSchema = responseSchemaOpt
                    StopSequences = stopSeqs
                }

                Ok {
                    System = sysBlocks
                    Messages = msgs
                    Tools = tools
                    Options = options
                }
        | _ -> Error(ProviderError.PermanentClient(400, "Gemini request payload must be a JSON object."))

    /// Decode an outbound Gemini `generateContent` / `streamGenerateContent` request payload back into a typed `CallRequest`.
    let readRequest (doc: JDoc) : Result<CallRequest, ProviderError> = readRequestWith None doc

    /// Parse an outbound Gemini `generateContent` JSON text body with an optional URL-extracted `endpointModel`.
    let readRequestJsonWith (endpointModel: string option) (json: string) : Result<CallRequest, ProviderError> =
        readDoc "Gemini request" json |> Result.bind (readRequestWith endpointModel)

    /// Parse an outbound Gemini `generateContent` JSON text body into a typed `CallRequest`.
    let readRequestJson (json: string) : Result<CallRequest, ProviderError> = readRequestJsonWith None json

    let private mapFinishReason (hasToolUse: bool) (rawOpt: string option) : StopReason =
        if hasToolUse then
            StopReason.ToolUse
        else
            match rawOpt with
            | Some "STOP"
            | None -> StopReason.EndTurn
            | Some "MAX_TOKENS" -> StopReason.MaxTokens
            | Some "SAFETY"
            | Some "RECITATION"
            | Some "BLOCKLIST"
            | Some "PROHIBITED_CONTENT"
            | Some "SPII"
            | Some "IMAGE_SAFETY" -> StopReason.ContentFilter
            | Some other -> StopReason.Unknown other

    let private parseUsageMetadata (usageDoc: JDoc) : Usage option =
        match tryInt "promptTokenCount" usageDoc with
        | None -> None
        | Some promptTokens ->
            let candidatesTokens =
                tryInt "candidatesTokenCount" usageDoc |> Option.defaultValue 0

            let cachedOpt = tryInt "cachedContentTokenCount" usageDoc
            let thoughtsOpt = tryInt "thoughtsTokenCount" usageDoc
            let uncachedInput = max 0 (promptTokens - Option.defaultValue 0 cachedOpt)
            let totalOutput = candidatesTokens + Option.defaultValue 0 thoughtsOpt

            let baseUsage =
                Usage.create uncachedInput totalOutput |> Usage.withCache cachedOpt None

            match thoughtsOpt with
            | Some t -> Some(Usage.withReasoning ReasoningSplitSource.Native t baseUsage)
            | None -> Some baseUsage

    let private parsePart (partIndex: int) (partDoc: JDoc) : Result<ContentBlock, ProviderError> =
        let isThought = tryBool "thought" partDoc = Some true
        let sigOpt = tryStr "thoughtSignature" partDoc

        if isThought then
            let thoughtText = tryStr "text" partDoc |> Option.defaultValue ""
            Ok(ContentBlock.Thinking(thoughtText, sigOpt))
        else
            match tryField "functionCall" partDoc with
            | Some fcDoc ->
                match tryStr "name" fcDoc with
                | Some name when not (String.IsNullOrWhiteSpace name) ->
                    let args = tryField "args" fcDoc |> Option.defaultValue (DObj [])
                    let callId = toolIdWithThoughtSignature partIndex name sigOpt
                    Ok(ContentBlock.ToolUse(callId, name, args))
                | _ ->
                    Error(
                        ProviderError.MalformedResponse
                            "Gemini functionCall part is missing a non-empty string field 'name'."
                    )
            | None ->
                match tryStr "text" partDoc with
                | Some text -> Ok(ContentBlock.Text text)
                | None ->
                    match tryField "inlineData" partDoc with
                    | Some inlineDoc ->
                        match tryStr "mimeType" inlineDoc, tryStr "data" inlineDoc with
                        | Some mt, Some d -> Ok(ContentBlock.Image(ImageSource.Base64(mt, d)))
                        | _ -> Ok(ContentBlock.Image(ImageSource.Unknown inlineDoc))
                    | None ->
                        match tryField "fileData" partDoc with
                        | Some fileDoc ->
                            match tryStr "fileUri" fileDoc with
                            | Some uri -> Ok(ContentBlock.Image(ImageSource.Url(tryStr "mimeType" fileDoc, uri)))
                            | None -> Ok(ContentBlock.Image(ImageSource.Unknown fileDoc))
                        | None ->
                            match sigOpt with
                            | Some s -> Ok(ContentBlock.Thinking("", Some s))
                            | None -> Ok(ContentBlock.Unknown partDoc)

    let private classifyGeminiError (doc: JDoc) : ProviderError =
        let msg =
            tryVendorErrorMessage doc
            |> Option.defaultValue "Gemini API returned an error response."

        let statusOpt = tryField "error" doc |> Option.bind (tryInt "code")
        let statusStr = tryVendorErrorType doc

        match statusOpt, statusStr with
        | Some 401, _
        | Some 403, _
        | _, Some "UNAUTHENTICATED"
        | _, Some "PERMISSION_DENIED" -> ProviderError.Authentication(statusOpt, msg)
        | Some 429, _
        | _, Some "RESOURCE_EXHAUSTED" -> ProviderError.RateLimited(Some 429, None, msg)
        | Some c, _ when c >= 500 -> ProviderError.TransientServer(c, None, msg)
        | _, Some "UNAVAILABLE"
        | _, Some "INTERNAL" -> ProviderError.TransientServer(503, None, msg)
        | Some c, _ -> ProviderError.PermanentClient(c, msg)
        | None, _ -> ProviderError.PermanentClient(400, msg)

    /// Parse a non-streaming Gemini `generateContent` JSON response document into a `CallResponse`.
    let readResponse (doc: JDoc) : Result<CallResponse, ProviderError> =
        match doc with
        | DObj _ ->
            match tryField "error" doc with
            | Some errVal when errVal <> DNull -> Error(classifyGeminiError doc)
            | _ ->
                let usage = tryField "usageMetadata" doc |> Option.bind parseUsageMetadata
                let model = tryStr "modelVersion" doc

                match tryField "candidates" doc |> Option.bind asArray with
                | Some(firstCandidate :: _) ->
                    let rawParts =
                        tryField "content" firstCandidate
                        |> Option.bind (tryField "parts")
                        |> Option.bind asArray
                        |> Option.defaultValue []

                    let indexedParts = rawParts |> List.mapi (fun idx p -> idx, p)

                    match mapResultList (fun (idx, p) -> parsePart idx p) indexedParts with
                    | Error err -> Error err
                    | Ok blocks ->
                        let hasToolUse =
                            blocks
                            |> List.exists (function
                                | ContentBlock.ToolUse _ -> true
                                | _ -> false)

                        let stopReason = mapFinishReason hasToolUse (tryStr "finishReason" firstCandidate)

                        Ok {
                            Model = model
                            Content = blocks
                            StopReason = stopReason
                            Usage = usage
                            ModelOutcome = None
                        }
                | _ ->
                    let blockReason =
                        tryField "promptFeedback" doc |> Option.bind (tryStr "blockReason")

                    match blockReason with
                    | Some _ ->
                        Ok {
                            Model = model
                            Content = []
                            StopReason = StopReason.ContentFilter
                            Usage = usage
                            ModelOutcome = None
                        }
                    | None ->
                        Error(
                            ProviderError.MalformedResponse
                                "Gemini generateContent response is missing array field 'candidates'."
                        )
        | _ -> Error(ProviderError.MalformedResponse "Gemini generateContent response root must be a JSON object.")

    /// Parse a non-streaming Gemini `generateContent` JSON text body into a `CallResponse`.
    let readResponseJson (json: string) : Result<CallResponse, ProviderError> =
        readDoc "Gemini response" json |> Result.bind readResponse

    type private ActiveStreamSlot =
        | NoActiveSlot
        | ActiveThinkingSlot of index: int
        | ActiveTextSlot of index: int

    /// Immutable state threaded across Gemini `streamGenerateContent` SSE frames.
    type StreamState = private {
        Model: string option
        NextBlockIndex: int
        ActiveSlot: ActiveStreamSlot
        HasToolUse: bool
        Stopped: bool
    }

    /// Initial immutable state before the first Gemini SSE frame.
    let initialStreamState: StreamState = {
        Model = None
        NextBlockIndex = 0
        ActiveSlot = NoActiveSlot
        HasToolUse = false
        Stopped = false
    }

    /// Model identifier captured from Gemini SSE chunks (`modelVersion`), when received.
    let streamModel (state: StreamState) : string option = state.Model

    /// Pure single-frame SSE transition for Gemini `streamGenerateContent?alt=sse` streams.
    /// Guarantees `"thought": true` parts always emit `StreamEvent.ThinkingDelta` and never leak into `StreamEvent.TextDelta`.
    let stepStream (state: StreamState) (frame: EventFrame) : StreamState * StreamEvent list =
        let rawData = frame.Data.Trim()

        if String.IsNullOrEmpty rawData || rawData = "[DONE]" then
            state, []
        else
            match readDoc "Gemini SSE chunk" rawData with
            | Error err -> state, [ StreamEvent.StreamError err ]
            | Ok doc ->
                match tryField "error" doc with
                | Some errVal when errVal <> DNull ->
                    { state with Stopped = true }, [ StreamEvent.StreamError(classifyGeminiError doc) ]
                | _ ->
                    let modelOpt = tryStr "modelVersion" doc |> Option.orElse state.Model
                    let mutable cur = { state with Model = modelOpt }
                    let emitted = ResizeArray<StreamEvent>()

                    let firstCandidateOpt =
                        tryField "candidates" doc |> Option.bind asArray |> Option.bind List.tryHead

                    match firstCandidateOpt with
                    | Some candidate ->
                        let parts =
                            tryField "content" candidate
                            |> Option.bind (tryField "parts")
                            |> Option.bind asArray
                            |> Option.defaultValue []

                        for part in parts do
                            let isThought = tryBool "thought" part = Some true
                            let sigOpt = tryStr "thoughtSignature" part

                            if isThought then
                                let idx =
                                    match cur.ActiveSlot with
                                    | ActiveThinkingSlot existing -> existing
                                    | _ ->
                                        let allocated = cur.NextBlockIndex

                                        cur <- {
                                            cur with
                                                ActiveSlot = ActiveThinkingSlot allocated
                                                NextBlockIndex = allocated + 1
                                        }

                                        allocated

                                let thoughtText = tryStr "text" part |> Option.defaultValue ""

                                if thoughtText <> "" || sigOpt.IsSome then
                                    emitted.Add(StreamEvent.ThinkingDelta(idx, thoughtText, sigOpt))
                            else
                                match tryField "functionCall" part with
                                | Some fcDoc ->
                                    let name = tryStr "name" fcDoc |> Option.defaultValue ""
                                    let args = tryField "args" fcDoc |> Option.defaultValue (DObj [])
                                    let allocated = cur.NextBlockIndex
                                    let callId = toolIdWithThoughtSignature allocated name sigOpt

                                    cur <- {
                                        cur with
                                            ActiveSlot = NoActiveSlot
                                            NextBlockIndex = allocated + 1
                                            HasToolUse = true
                                    }

                                    emitted.Add(StreamEvent.ToolUseStart(allocated, callId, name))
                                    emitted.Add(StreamEvent.ToolInputDelta(allocated, writeCompact args))
                                | None ->
                                    match tryStr "text" part with
                                    | Some text when text <> "" ->
                                        let idx =
                                            match cur.ActiveSlot with
                                            | ActiveTextSlot existing -> existing
                                            | _ ->
                                                let allocated = cur.NextBlockIndex

                                                cur <- {
                                                    cur with
                                                        ActiveSlot = ActiveTextSlot allocated
                                                        NextBlockIndex = allocated + 1
                                                }

                                                allocated

                                        emitted.Add(StreamEvent.TextDelta(idx, text))
                                    | _ ->
                                        match sigOpt with
                                        | Some s ->
                                            let idx =
                                                match cur.ActiveSlot with
                                                | ActiveThinkingSlot existing -> existing
                                                | _ ->
                                                    let allocated = cur.NextBlockIndex

                                                    cur <- {
                                                        cur with
                                                            ActiveSlot = ActiveThinkingSlot allocated
                                                            NextBlockIndex = allocated + 1
                                                    }

                                                    allocated

                                            emitted.Add(StreamEvent.ThinkingDelta(idx, "", Some s))
                                        | None -> ()
                    | None -> ()

                    match tryField "usageMetadata" doc |> Option.bind parseUsageMetadata with
                    | Some usage -> emitted.Add(StreamEvent.UsageDelta usage)
                    | None -> ()

                    match firstCandidateOpt |> Option.bind (tryStr "finishReason") with
                    | Some rawFinish when not cur.Stopped ->
                        let stopReason = mapFinishReason cur.HasToolUse (Some rawFinish)
                        cur <- { cur with Stopped = true }
                        emitted.Add(StreamEvent.MessageStop stopReason)
                    | _ -> ()

                    cur, List.ofSeq emitted

    /// Build a Gemini `batchEmbedContents` JSON request payload from an `EmbeddingRequest`.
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
                let resource = normaliseModelResource request.Model

                let items =
                    request.Inputs
                    |> List.map (fun text ->
                        DObj(
                            [
                                "model", DStr resource
                                "content", DObj [ "parts", DArr [ DObj [ "text", DStr text ] ] ]
                            ]
                            @ optField "outputDimensionality" encodeInt request.Dimensions
                        ))

                Ok(DObj [ "requests", DArr items ])

    let private parseGeminiVector (index: int) (embDoc: JDoc) : Result<EmbeddingVector, ProviderError> =
        match tryField "values" embDoc |> Option.bind asArray with
        | None ->
            Error(ProviderError.MalformedResponse "Gemini embedding object is missing numeric array field 'values'.")
        | Some rawFloats ->
            match
                mapResultList
                    (fun v ->
                        match asFloat v with
                        | Some f -> Ok(float32 f)
                        | None ->
                            Error(
                                ProviderError.MalformedResponse
                                    "Gemini embedding values array contains a non-numeric element."
                            ))
                    rawFloats
            with
            | Error err -> Error err
            | Ok values when values.IsEmpty ->
                Error(ProviderError.MalformedResponse "Gemini embedding object returned an empty vector.")
            | Ok values ->
                Ok {
                    Index = index
                    Values = List.toArray values
                }

    /// Parse a Gemini `batchEmbedContents` or `embedContent` JSON response document into an `EmbeddingResponse`.
    let readEmbeddingResponse (fallbackModel: string) (doc: JDoc) : Result<EmbeddingResponse, ProviderError> =
        match tryField "error" doc with
        | Some errVal when errVal <> DNull -> Error(classifyGeminiError doc)
        | _ ->
            let rawListOpt =
                match tryField "embeddings" doc |> Option.bind asArray with
                | Some list -> Some list
                | None -> tryField "embedding" doc |> Option.map List.singleton

            match rawListOpt with
            | None ->
                Error(
                    ProviderError.MalformedResponse
                        "Gemini Embeddings response is missing 'embeddings' or 'embedding' field."
                )
            | Some [] -> Error(ProviderError.MalformedResponse "Gemini Embeddings response returned zero vectors.")
            | Some rawList ->
                let indexed = rawList |> List.mapi (fun idx item -> idx, item)

                match mapResultList (fun (idx, item) -> parseGeminiVector idx item) indexed with
                | Error err -> Error err
                | Ok vectors ->
                    let dims = vectors.Head.Values.Length
                    let allSame = vectors |> List.forall (fun v -> v.Values.Length = dims)

                    if not allSame then
                        Error(
                            ProviderError.MalformedResponse
                                "Gemini Embeddings response contained vectors with inconsistent dimensions."
                        )
                    else
                        let cleanModel =
                            let trimmed = if isNull fallbackModel then "" else fallbackModel.Trim()

                            if trimmed.StartsWith("models/", StringComparison.OrdinalIgnoreCase) then
                                trimmed.Substring 7
                            else
                                trimmed

                        Ok {
                            Version = {
                                ProviderId = "google"
                                ModelId = cleanModel
                                Dimensions = dims
                            }
                            Vectors = vectors
                            Usage = None
                        }

    /// Parse a Gemini `batchEmbedContents` or `embedContent` JSON text body into an `EmbeddingResponse`.
    let readEmbeddingResponseJson (fallbackModel: string) (json: string) : Result<EmbeddingResponse, ProviderError> =
        readDoc "Gemini Embeddings response" json
        |> Result.bind (readEmbeddingResponse fallbackModel)
