// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

namespace Fuaran.AI

open System
open Fuaran.Core

/// Package-internal total helpers over `Fuaran.Core.JDoc` and conversation transcripts.
/// Named uniquely so Fable source compilation never shadows consumer helper modules.
module internal AiWireHelpers =

    let encodeInt (value: int) : JDoc = DNum(string value)

    let encodeFloat (value: float) : JDoc =
        match JDoc.ofJVal (JFloat value) with
        | Ok doc -> doc
        | Error _ -> DNum "0"

    let optField (name: string) (encode: 'T -> JDoc) (value: 'T option) : (string * JDoc) list =
        match value with
        | Some v -> [ name, encode v ]
        | None -> []

    let tryField (name: string) (doc: JDoc) : JDoc option =
        match doc with
        | DObj fields -> fields |> List.tryFind (fun (k, _) -> k = name) |> Option.map snd
        | _ -> None

    let asString (doc: JDoc) : string option =
        match doc with
        | DStr s -> Some s
        | _ -> None

    let asBool (doc: JDoc) : bool option =
        match doc with
        | DBool b -> Some b
        | _ -> None

    let asInt (doc: JDoc) : int option =
        match JDocDecoder.int doc with
        | Ok n -> Some n
        | Error _ -> None

    let asFloat (doc: JDoc) : float option =
        match JDocDecoder.float doc with
        | Ok x -> Some x
        | Error _ -> None

    let asArray (doc: JDoc) : JDoc list option =
        match doc with
        | DArr items -> Some items
        | _ -> None

    let asObject (doc: JDoc) : (string * JDoc) list option =
        match doc with
        | DObj fields -> Some fields
        | _ -> None

    let tryStr (name: string) (doc: JDoc) : string option =
        tryField name doc |> Option.bind asString

    let tryBool (name: string) (doc: JDoc) : bool option = tryField name doc |> Option.bind asBool

    let tryInt (name: string) (doc: JDoc) : int option = tryField name doc |> Option.bind asInt

    let tryFloat (name: string) (doc: JDoc) : float option =
        tryField name doc |> Option.bind asFloat

    let stripField (name: string) (doc: JDoc) : JDoc =
        match doc with
        | DObj fields -> DObj(fields |> List.filter (fun (k, _) -> k <> name))
        | other -> other

    let tryParseDataUrl (rawUrl: string) : ImageSource option =
        if
            isNull rawUrl
            || not (rawUrl.StartsWith("data:", StringComparison.OrdinalIgnoreCase))
        then
            None
        else
            let marker = ";base64,"
            let idx = rawUrl.IndexOf(marker, StringComparison.OrdinalIgnoreCase)

            if idx > 5 then
                let mediaType = rawUrl.Substring(5, idx - 5)
                let data = rawUrl.Substring(idx + marker.Length)

                if String.IsNullOrWhiteSpace mediaType then
                    None
                else
                    Some(ImageSource.Base64(mediaType, data))
            else
                None

    let parseJsonArguments (context: string) (rawArgs: string) : Result<JDoc, ProviderError> =
        if String.IsNullOrWhiteSpace rawArgs then
            Ok(DObj [])
        else
            match JDoc.read Codec.defaultLimits rawArgs with
            | Ok parsed -> Ok parsed
            | Error _ ->
                Error(ProviderError.PermanentClient(400, context + ": tool-call arguments must be valid JSON text."))

    let writeCompact (doc: JDoc) : string =
        match JDoc.tryWrite doc with
        | Ok text -> text
        | Error _ -> "{}"

    let readDoc (context: string) (json: string) : Result<JDoc, ProviderError> =
        match JDoc.read Codec.defaultLimits json with
        | Ok doc -> Ok doc
        | Error _ -> Error(ProviderError.MalformedResponse(context + ": payload is not valid JSON."))

    let resolveModel (defaultModel: string option) (options: CallOptions) : Result<string, ProviderError> =
        let candidate =
            match options.Model with
            | Some m when not (String.IsNullOrWhiteSpace m) -> Some(m.Trim())
            | _ ->
                match defaultModel with
                | Some d when not (String.IsNullOrWhiteSpace d) -> Some(d.Trim())
                | _ -> None

        match candidate with
        | Some model -> Ok model
        | None ->
            Error(
                ProviderError.Configuration
                    "CallRequest requires a non-empty model identifier in CallOptions.Model or client DefaultModel."
            )

    /// Render a `GovernedBlock` strictly as its provider-safe summary text, never reading or emitting `payload`.
    let governedSafeText (summary: string) (provenance: BlockProvenance) : string =
        ContentBlock.redactedSummary (ContentBlock.GovernedBlock(summary, None, provenance))

    /// Render `ToolResultContent` to a compact string for wire protocols whose tool-output slot is string-valued.
    let toolResultText (content: ToolResultContent) : string =
        match content with
        | ToolResultContent.Text text -> text
        | ToolResultContent.Json value -> writeCompact value
        | ToolResultContent.Unknown raw -> writeCompact raw

    /// Index every `ContentBlock.ToolUse(id, name, _)` across `messages` so name-keyed vendors resolve cross-provider tool results deterministically.
    let buildToolNameIndex (messages: Message list) : Map<string, string> =
        (Map.empty, messages)
        ||> List.fold (fun acc msg ->
            (acc, msg.Content)
            ||> List.fold (fun inner block ->
                match block with
                | ContentBlock.ToolUse(id, name, _) when
                    not (String.IsNullOrWhiteSpace id) && not (String.IsNullOrWhiteSpace name)
                    ->
                    Map.add id name inner
                | _ -> inner))

    /// Resolve the tool name for a `ContentBlock.ToolResult`, preferring `toolName` when non-empty and falling back to conversation history.
    /// Fails closed with `ProviderError.PermanentClient` rather than ever emitting an empty function name.
    let resolveToolResultName
        (toolIndex: Map<string, string>)
        (toolUseId: string)
        (toolName: string option)
        : Result<string, ProviderError> =
        match toolName with
        | Some explicitName when not (String.IsNullOrWhiteSpace explicitName) -> Ok(explicitName.Trim())
        | _ ->
            match Map.tryFind toolUseId toolIndex with
            | Some resolved when not (String.IsNullOrWhiteSpace resolved) -> Ok resolved
            | _ ->
                Error(
                    ProviderError.PermanentClient(
                        400,
                        sprintf
                            "Cannot resolve tool name for toolUseId '%s': neither ToolResult.toolName nor a matching ToolUse block was found in conversation history."
                            toolUseId
                    )
                )

    /// Extract a human-readable vendor error message from `{ "error": { "message": "..." } }`, `{ "error": "..." }`, or `{ "message": "..." }`.
    let tryVendorErrorMessage (doc: JDoc) : string option =
        match tryField "error" doc with
        | Some(DStr s) when not (String.IsNullOrWhiteSpace s) -> Some s
        | Some errObj ->
            match tryStr "message" errObj with
            | Some m when not (String.IsNullOrWhiteSpace m) -> Some m
            | _ -> tryStr "type" errObj
        | None ->
            match tryStr "message" doc with
            | Some m when not (String.IsNullOrWhiteSpace m) -> Some m
            | _ -> None

    /// Extract vendor error type or code string from `{ "error": { "type": ..., "code": ..., "status": ... } }`.
    let tryVendorErrorType (doc: JDoc) : string option =
        match tryField "error" doc with
        | Some errObj ->
            match tryStr "type" errObj with
            | Some t when not (String.IsNullOrWhiteSpace t) -> Some t
            | _ ->
                match tryStr "code" errObj with
                | Some c when not (String.IsNullOrWhiteSpace c) -> Some c
                | _ -> tryStr "status" errObj
        | None -> None

    /// Join a configurable `baseUrl` with a `/v1/...` suffix without doubling `/v1` when the caller supplied an origin ending in `/v1`.
    let joinV1Url (defaultBaseUrl: string) (baseUrl: string) (v1SubPath: string) : string =
        let origin =
            let raw =
                if String.IsNullOrWhiteSpace baseUrl then
                    defaultBaseUrl
                else
                    baseUrl

            raw.Trim().TrimEnd('/')

        let suffix =
            if v1SubPath.StartsWith("/v1/", StringComparison.Ordinal) then
                v1SubPath.Substring 3
            else
                v1SubPath

        if origin.EndsWith("/v1", StringComparison.OrdinalIgnoreCase) then
            origin + suffix
        else
            origin + "/v1" + suffix

    let mapResultList (f: 'A -> Result<'B, 'E>) (items: 'A list) : Result<'B list, 'E> =
        let rec loop acc remaining =
            match remaining with
            | [] -> Ok(List.rev acc)
            | head :: tail ->
                match f head with
                | Ok mapped -> loop (mapped :: acc) tail
                | Error err -> Error err

        loop [] items

    let validateBoundedDepth (maxDepth: int) : Result<unit, ProviderError> =
        if maxDepth < 1 || maxDepth > 24 then
            Error(
                ProviderError.SchemaUnsupported(
                    "max_depth",
                    sprintf "Constrained JSON Schema requires 1 <= maxDepth <= 24 (got %d)." maxDepth
                )
            )
        else
            Ok()

    let jdocOfJVal (context: string) (value: JVal) : Result<JDoc, ProviderError> =
        match JDoc.ofJVal value with
        | Ok doc -> Ok doc
        | Error err -> Error(ProviderError.SchemaUnsupported(context, DecodeError.render err))

    let toAnthropicStrictSchemaDoc (maxDepth: int) (schema: JVal) : Result<JDoc, ProviderError> =
        match validateBoundedDepth maxDepth with
        | Error err -> Error err
        | Ok() ->
            match jdocOfJVal "anthropic_schema" schema with
            | Error err -> Error err
            | Ok(DObj fields) -> Ok(DObj(fields |> List.filter (fun (k, _) -> k <> "$schema")))
            | Ok other -> Ok other

    let rec private transformOpenAISchemaNode (doc: JDoc) : Result<JDoc, ProviderError> =
        match doc with
        | DObj fields ->
            let nonMeta = fields |> List.filter (fun (k, _) -> k <> "$schema" && k <> "$defs")

            let defsResult =
                match fields |> List.tryFind (fun (k, _) -> k = "$defs") with
                | Some(_, DObj defPairs) ->
                    defPairs
                    |> mapResultList (fun (dName, dBody) ->
                        transformOpenAISchemaNode dBody |> Result.map (fun tb -> dName, tb))
                    |> Result.map (fun pairs -> [ "$defs", DObj pairs ])
                | _ -> Ok []

            match defsResult with
            | Error err -> Error err
            | Ok defsField ->
                let isObjectType =
                    match nonMeta |> List.tryFind (fun (k, _) -> k = "type") with
                    | Some(_, DStr "object") -> true
                    | _ -> nonMeta |> List.exists (fun (k, _) -> k = "properties")

                let hasIllegalAdditionalProps =
                    match nonMeta |> List.tryFind (fun (k, _) -> k = "additionalProperties") with
                    | Some(_, DBool false)
                    | None -> false
                    | Some _ -> true

                if hasIllegalAdditionalProps then
                    Error(
                        ProviderError.SchemaUnsupported(
                            "additionalProperties",
                            "OpenAI strict JSON Schema forbids open-key map objects; additionalProperties must be false."
                        )
                    )
                elif isObjectType then
                    let rawProps =
                        match nonMeta |> List.tryFind (fun (k, _) -> k = "properties") with
                        | Some(_, DObj ps) -> ps
                        | _ -> []

                    let reqSet =
                        match nonMeta |> List.tryFind (fun (k, _) -> k = "required") with
                        | Some(_, DArr items) -> items |> List.choose asString |> Set.ofList
                        | _ -> Set.empty

                    let propsRes =
                        rawProps
                        |> mapResultList (fun (pName, pSchema) ->
                            transformOpenAISchemaNode pSchema |> Result.map (fun ts -> pName, ts))

                    match propsRes with
                    | Error err -> Error err
                    | Ok transformedProps ->
                        let optionalNames =
                            transformedProps
                            |> List.map fst
                            |> List.filter (fun name -> not (reqSet.Contains name))

                        if optionalNames.IsEmpty then
                            let allReq = transformedProps |> List.map (fst >> DStr)

                            Ok(
                                DObj(
                                    [
                                        "type", DStr "object"
                                        "properties", DObj transformedProps
                                        "required", DArr allReq
                                        "additionalProperties", DBool false
                                    ]
                                    @ defsField
                                )
                            )
                        elif optionalNames.Length <= 4 then
                            let optArr = List.toArray optionalNames
                            let branchCount = 1 <<< optArr.Length

                            let branches = [
                                for mask in 0 .. branchCount - 1 do
                                    let activeOpt =
                                        [
                                            for bit in 0 .. optArr.Length - 1 do
                                                if (mask &&& (1 <<< bit)) <> 0 then
                                                    yield optArr[bit]
                                        ]
                                        |> Set.ofList

                                    let branchProps =
                                        transformedProps
                                        |> List.filter (fun (n, _) -> reqSet.Contains n || activeOpt.Contains n)

                                    let branchReq = branchProps |> List.map (fst >> DStr)

                                    yield
                                        DObj [
                                            "type", DStr "object"
                                            "properties", DObj branchProps
                                            "required", DArr branchReq
                                            "additionalProperties", DBool false
                                        ]
                            ]

                            Ok(DObj([ "anyOf", DArr branches ] @ defsField))
                        else
                            let nullableProps =
                                transformedProps
                                |> List.map (fun (n, s) ->
                                    if reqSet.Contains n then
                                        n, s
                                    else
                                        n, DObj [ "anyOf", DArr [ s; DObj [ "type", DStr "null" ] ] ])

                            let allReq = nullableProps |> List.map (fst >> DStr)

                            Ok(
                                DObj(
                                    [
                                        "type", DStr "object"
                                        "properties", DObj nullableProps
                                        "required", DArr allReq
                                        "additionalProperties", DBool false
                                    ]
                                    @ defsField
                                )
                            )
                else
                    let transformedFieldsRes =
                        nonMeta
                        |> mapResultList (fun (k, v) ->
                            match k, v with
                            | "items", itemDoc -> transformOpenAISchemaNode itemDoc |> Result.map (fun t -> k, t)
                            | "prefixItems", DArr items ->
                                mapResultList transformOpenAISchemaNode items
                                |> Result.map (fun ts -> k, DArr ts)
                            | ("anyOf" | "oneOf" | "allOf"), DArr branches ->
                                mapResultList transformOpenAISchemaNode branches
                                |> Result.map (fun ts -> k, DArr ts)
                            | _ -> Ok(k, v))

                    match transformedFieldsRes with
                    | Error err -> Error err
                    | Ok tf -> Ok(DObj(tf @ defsField))
        | DArr items -> mapResultList transformOpenAISchemaNode items |> Result.map DArr
        | other -> Ok other

    let toOpenAIStrictSchemaDoc (maxDepth: int) (schema: JVal) : Result<JDoc, ProviderError> =
        match validateBoundedDepth maxDepth with
        | Error err -> Error err
        | Ok() ->
            jdocOfJVal "openai_strict_schema" schema
            |> Result.bind transformOpenAISchemaNode

    let toGeminiResponseSchemaDoc (maxDepth: int) (schema: JVal) : Result<JDoc, ProviderError> =
        match validateBoundedDepth maxDepth with
        | Error err -> Error err
        | Ok() ->
            match jdocOfJVal "gemini_response_schema" schema with
            | Error err -> Error err
            | Ok rootDoc ->
                let defsMap =
                    match tryField "$defs" rootDoc with
                    | Some(DObj pairs) -> Map.ofList pairs
                    | _ -> Map.empty

                let rec inlineNode (visiting: Set<string>) (stepsLeft: int) (node: JDoc) : Result<JDoc, ProviderError> =
                    if stepsLeft <= 0 then
                        Error(
                            ProviderError.SchemaUnsupported(
                                "max_depth",
                                "Gemini responseSchema exceeded bounded acyclic expansion limit."
                            )
                        )
                    else
                        match node with
                        | DObj fields ->
                            match fields |> List.tryFind (fun (k, _) -> k = "$ref") with
                            | Some(_, DStr refTarget) ->
                                let prefix = "#/$defs/"

                                if refTarget.StartsWith(prefix, StringComparison.Ordinal) then
                                    let defName = refTarget.Substring prefix.Length

                                    if visiting.Contains defName then
                                        Error(
                                            ProviderError.SchemaUnsupported(
                                                "$ref",
                                                sprintf
                                                    "Gemini responseSchema forbids cyclic $ref '%s'; compile a bounded acyclic schema first."
                                                    refTarget
                                            )
                                        )
                                    else
                                        match Map.tryFind defName defsMap with
                                        | Some targetDoc -> inlineNode (visiting.Add defName) (stepsLeft - 1) targetDoc
                                        | None ->
                                            Error(
                                                ProviderError.SchemaUnsupported(
                                                    "$ref",
                                                    sprintf "Unresolved $ref '%s' in Gemini responseSchema." refTarget
                                                )
                                            )
                                else
                                    Error(
                                        ProviderError.SchemaUnsupported(
                                            "$ref",
                                            sprintf "Unsupported external $ref '%s' in Gemini responseSchema." refTarget
                                        )
                                    )
                            | _ ->
                                let cleaned = fields |> List.filter (fun (k, _) -> k <> "$schema" && k <> "$defs")

                                let constNormalized =
                                    match
                                        cleaned |> List.tryFind (fun (k, _) -> k = "const"),
                                        cleaned |> List.tryFind (fun (k, _) -> k = "type")
                                    with
                                    | Some(_, DStr lit), Some(_, DStr "string") ->
                                        (cleaned |> List.filter (fun (k, _) -> k <> "const"))
                                        @ [ "enum", DArr [ DStr lit ] ]
                                    | Some(_, DStr lit), None ->
                                        (cleaned |> List.filter (fun (k, _) -> k <> "const"))
                                        @ [ "type", DStr "string"; "enum", DArr [ DStr lit ] ]
                                    | _ -> cleaned

                                constNormalized
                                |> mapResultList (fun (k, v) ->
                                    match k, v with
                                    | "properties", DObj propPairs ->
                                        propPairs
                                        |> mapResultList (fun (pn, pv) ->
                                            inlineNode visiting (stepsLeft - 1) pv |> Result.map (fun ipv -> pn, ipv))
                                        |> Result.map (fun ps -> k, DObj ps)
                                    | _ -> inlineNode visiting (stepsLeft - 1) v |> Result.map (fun iv -> k, iv))
                                |> Result.map DObj
                        | DArr items -> items |> mapResultList (inlineNode visiting (stepsLeft - 1)) |> Result.map DArr
                        | other -> Ok other

                inlineNode Set.empty (maxDepth + 48) rootDoc

    let extractLlGuidanceLark (grammar: string) : string =
        let trimmed = if isNull grammar then "" else grammar.Trim()

        if trimmed.StartsWith("{", StringComparison.Ordinal) then
            match JDoc.read Codec.defaultLimits trimmed with
            | Ok doc ->
                match tryField "grammars" doc |> Option.bind asArray with
                | Some(first :: _) -> tryStr "lark_grammar" first |> Option.defaultValue grammar
                | _ -> grammar
            | Error _ -> grammar
        else
            grammar
