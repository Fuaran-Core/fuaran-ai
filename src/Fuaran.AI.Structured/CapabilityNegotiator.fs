// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

namespace Fuaran.AI.Structured

open System
open Fuaran.Core
open Fuaran.AI

/// Pure, fail-closed capability negotiation and vendor wire builder for constrained decoding.
[<RequireQualifiedAccess>]
module CapabilityNegotiator =

    let private validateDepthRange (maxDepth: int) : Result<unit, StructuredError> =
        if maxDepth < 1 || maxDepth > 24 then
            Error(StructuredError.InvalidMaxDepth(maxDepth, 24))
        else
            Ok()

    let private isCompletionSurface (surface: ApiSurface) : bool =
        match surface with
        | ApiSurface.AnthropicMessages
        | ApiSurface.OpenAIChatCompletions
        | ApiSurface.OpenAIResponses
        | ApiSurface.GeminiGenerateContent -> true
        | ApiSurface.OpenAIEmbeddings
        | ApiSurface.GeminiEmbeddings
        | ApiSurface.Unknown _ -> false

    let private maxDeclaredSchemaDepth (caps: ModelCapabilities) : int option =
        let depths =
            caps.GrammarSupport
            |> List.choose (function
                | GrammarSupport.StrictJsonSchema d -> Some d
                | _ -> None)

        if depths.IsEmpty then None else Some(List.max depths)

    let private formatName (fmt: GrammarFormat) : string =
        match fmt with
        | GrammarFormat.StrictJsonSchema -> "strict_json_schema"
        | GrammarFormat.ToolSchema -> "tool_schema"
        | GrammarFormat.Gbnf -> "gbnf_grammar"
        | GrammarFormat.XGrammar -> "xgrammar"
        | GrammarFormat.LlGuidance -> "llguidance"

    let private supportsFormat
        (requestedDepthOpt: int option)
        (fmt: GrammarFormat)
        (caps: ModelCapabilities)
        : Result<unit, StructuredError> =
        let depthCheck =
            match requestedDepthOpt with
            | Some d -> validateDepthRange d
            | None -> Ok()

        match depthCheck with
        | Error err -> Error err
        | Ok() ->
            let refuse reason =
                Error(StructuredError.CapabilityRefused(caps.ModelId, caps.ApiSurface, formatName fmt, reason))

            if not (isCompletionSurface caps.ApiSurface) then
                refuse "Target ApiSurface does not support assistant text or structured generation."
            else
                match fmt with
                | GrammarFormat.Gbnf ->
                    if caps.ApiSurface <> ApiSurface.OpenAIChatCompletions then
                        refuse "GBNF grammar constraints are supported only on OpenAI-compatible chat surfaces."
                    elif not (List.contains GrammarSupport.GbnfGrammar caps.GrammarSupport) then
                        refuse "ModelCapabilities does not declare GrammarSupport.GbnfGrammar."
                    else
                        Ok()

                | GrammarFormat.XGrammar ->
                    if caps.ApiSurface <> ApiSurface.OpenAIChatCompletions then
                        refuse "XGrammar constraints are supported only on OpenAI-compatible chat surfaces."
                    elif not (List.contains GrammarSupport.XGrammar caps.GrammarSupport) then
                        refuse "ModelCapabilities does not declare GrammarSupport.XGrammar."
                    else
                        Ok()

                | GrammarFormat.LlGuidance ->
                    match caps.ApiSurface with
                    | ApiSurface.OpenAIChatCompletions
                    | ApiSurface.OpenAIResponses ->
                        if List.contains GrammarSupport.LlGuidance caps.GrammarSupport then
                            Ok()
                        else
                            refuse "ModelCapabilities does not declare GrammarSupport.LlGuidance."
                    | _ ->
                        refuse
                            "LLGuidance grammar constraints require OpenAI Responses or an OpenAI-compatible chat surface."

                | GrammarFormat.StrictJsonSchema ->
                    match caps.StructuredOutput with
                    | StructuredOutputSupport.Unsupported
                    | StructuredOutputSupport.JsonModeOnly ->
                        refuse
                            "Endpoint StructuredOutput is Unsupported or JsonModeOnly; refusing silent downgrade from strict schema."
                    | _ ->
                        let reqDepth = Option.defaultValue 1 requestedDepthOpt

                        match maxDeclaredSchemaDepth caps with
                        | None -> refuse "ModelCapabilities does not declare GrammarSupport.StrictJsonSchema."
                        | Some capDepth when reqDepth > capDepth ->
                            refuse (
                                sprintf
                                    "Requested maxDepth %d exceeds endpoint GrammarSupport.StrictJsonSchema cap %d."
                                    reqDepth
                                    capDepth
                            )
                        | Some _ -> Ok()

                | GrammarFormat.ToolSchema ->
                    let reqDepth = Option.defaultValue 1 requestedDepthOpt

                    let hasExplicitToolSchema =
                        List.contains GrammarSupport.ToolSchemaOnly caps.GrammarSupport

                    match maxDeclaredSchemaDepth caps with
                    | Some capDepth when reqDepth > capDepth ->
                        refuse (sprintf "Requested maxDepth %d exceeds endpoint schema depth cap %d." reqDepth capDepth)
                    | _ ->
                        if not caps.SupportsToolUse || not hasExplicitToolSchema then
                            refuse "Endpoint does not declare GrammarSupport.ToolSchemaOnly with SupportsToolUse."
                        else
                            Ok()

    let private selectAutoFormat (maxDepth: int) (caps: ModelCapabilities) : Result<GrammarFormat, StructuredError> =
        match validateDepthRange maxDepth with
        | Error err -> Error err
        | Ok() ->
            let priorityOrder =
                match caps.ApiSurface with
                | ApiSurface.OpenAIChatCompletions -> [
                    GrammarFormat.Gbnf
                    GrammarFormat.XGrammar
                    GrammarFormat.LlGuidance
                    GrammarFormat.StrictJsonSchema
                    GrammarFormat.ToolSchema
                  ]
                | ApiSurface.OpenAIResponses -> [
                    GrammarFormat.StrictJsonSchema
                    GrammarFormat.LlGuidance
                    GrammarFormat.ToolSchema
                  ]
                | ApiSurface.AnthropicMessages
                | ApiSurface.GeminiGenerateContent -> [ GrammarFormat.StrictJsonSchema; GrammarFormat.ToolSchema ]
                | ApiSurface.OpenAIEmbeddings
                | ApiSurface.GeminiEmbeddings
                | ApiSurface.Unknown _ -> []

            match
                priorityOrder
                |> List.tryFind (fun candidate ->
                    match supportsFormat (Some maxDepth) candidate caps with
                    | Ok() -> true
                    | Error _ -> false)
            with
            | Some chosen -> Ok chosen
            | None ->
                Error(
                    StructuredError.CapabilityRefused(
                        caps.ModelId,
                        caps.ApiSurface,
                        sprintf "auto_negotiate(maxDepth=%d)" maxDepth,
                        "Endpoint declares no compatible constrained-decoding grammar or strict schema support; refusing to downgrade to unconstrained text."
                    )
                )

    let private emitVendorWireDoc
        (stream: bool)
        (caps: ModelCapabilities)
        (negotiated: NegotiatedConstraint)
        : Result<JDoc, StructuredError> =
        let baseRes =
            match caps.ApiSurface with
            | ApiSurface.AnthropicMessages ->
                Anthropic.buildRequestWith (Some caps.ModelId) stream negotiated.Request
                |> Result.mapError StructuredError.WireBuildFailed
            | ApiSurface.OpenAIChatCompletions ->
                OpenAIChat.buildRequestWith (Some caps.ModelId) stream negotiated.Request
                |> Result.mapError StructuredError.WireBuildFailed
                |> Result.map (fun doc ->
                    match negotiated.GuidedJsonSchema, doc with
                    | Some guidedSchema, DObj fields -> DObj(fields @ [ "guided_json", guidedSchema ])
                    | _ -> doc)
            | ApiSurface.OpenAIResponses ->
                OpenAIResponses.buildRequestWith (Some caps.ModelId) stream negotiated.Request
                |> Result.mapError StructuredError.WireBuildFailed
            | ApiSurface.GeminiGenerateContent ->
                Gemini.buildRequestWith (Some caps.ModelId) stream negotiated.Request
                |> Result.mapError StructuredError.WireBuildFailed
            | other ->
                Error(
                    StructuredError.CapabilityRefused(
                        caps.ModelId,
                        other,
                        formatName negotiated.SelectedFormat,
                        "Unsupported ApiSurface for constrained generation."
                    )
                )

        baseRes

    let private projectToolInputSchema
        (caps: ModelCapabilities)
        (schemaName: string)
        (maxDepth: int)
        (schema: JVal)
        : Result<JDoc, StructuredError> =
        // Re-use each vendor's own strict JSON Schema dialect validator by probing a minimal request with StrictJsonSchema.
        let probeReq: CallRequest = {
            System = []
            Messages = [ Message.userText "probe" ]
            Tools = []
            Options =
                CallOptions.empty
                |> CallOptions.withModel caps.ModelId
                |> CallOptions.withMaxTokens 16
                |> CallOptions.withResponseSchema (OutputConstraint.StrictJsonSchema(schemaName, maxDepth, schema))
        }

        match caps.ApiSurface with
        | ApiSurface.AnthropicMessages ->
            Anthropic.buildRequest probeReq
            |> Result.mapError StructuredError.WireBuildFailed
            |> Result.bind (fun doc ->
                match
                    JDoc.tryMembers doc
                    |> Option.bind (List.tryFind (fun (k, _) -> k = "output_config"))
                    |> Option.bind (fun (_, cfg) -> JDoc.tryMembers cfg)
                    |> Option.bind (List.tryFind (fun (k, _) -> k = "format"))
                    |> Option.bind (fun (_, fmt) -> JDoc.tryMembers fmt)
                    |> Option.bind (List.tryFind (fun (k, _) -> k = "schema"))
                with
                | Some(_, sDoc) -> Ok sDoc
                | None ->
                    Error(
                        StructuredError.WireBuildFailed(
                            ProviderError.SchemaUnsupported("tool_schema", "Failed to project Anthropic tool schema.")
                        )
                    ))
        | ApiSurface.OpenAIChatCompletions
        | ApiSurface.OpenAIResponses ->
            OpenAIResponses.buildRequest probeReq
            |> Result.mapError StructuredError.WireBuildFailed
            |> Result.bind (fun doc ->
                match
                    JDoc.tryMembers doc
                    |> Option.bind (List.tryFind (fun (k, _) -> k = "text"))
                    |> Option.bind (fun (_, tDoc) -> JDoc.tryMembers tDoc)
                    |> Option.bind (List.tryFind (fun (k, _) -> k = "format"))
                    |> Option.bind (fun (_, fmt) -> JDoc.tryMembers fmt)
                    |> Option.bind (List.tryFind (fun (k, _) -> k = "schema"))
                with
                | Some(_, sDoc) -> Ok sDoc
                | None ->
                    Error(
                        StructuredError.WireBuildFailed(
                            ProviderError.SchemaUnsupported("tool_schema", "Failed to project OpenAI tool schema.")
                        )
                    ))
        | ApiSurface.GeminiGenerateContent ->
            Gemini.buildRequest probeReq
            |> Result.mapError StructuredError.WireBuildFailed
            |> Result.bind (fun doc ->
                match
                    JDoc.tryMembers doc
                    |> Option.bind (List.tryFind (fun (k, _) -> k = "generationConfig"))
                    |> Option.bind (fun (_, gc) -> JDoc.tryMembers gc)
                    |> Option.bind (List.tryFind (fun (k, _) -> k = "responseSchema"))
                with
                | Some(_, sDoc) -> Ok sDoc
                | None ->
                    Error(
                        StructuredError.WireBuildFailed(
                            ProviderError.SchemaUnsupported("tool_schema", "Failed to project Gemini tool schema.")
                        )
                    ))
        | other ->
            Error(
                StructuredError.CapabilityRefused(
                    caps.ModelId,
                    other,
                    "tool_schema",
                    "Target ApiSurface does not support tool schemas."
                )
            )

    let private negotiateIdlSpec
        (caps: ModelCapabilities)
        (spec: IdlConstraintSpec)
        (request: CallRequest)
        : Result<NegotiatedConstraint, StructuredError> =
        if String.IsNullOrWhiteSpace spec.SchemaName then
            Error(
                StructuredError.WireBuildFailed(
                    ProviderError.Configuration "IdlConstraintSpec.SchemaName must be non-empty."
                )
            )
        else
            let formatRes =
                match spec.RequiredFormat with
                | Some explicitFmt ->
                    supportsFormat (Some spec.MaxDepth) explicitFmt caps
                    |> Result.map (fun () -> explicitFmt)
                | None -> selectAutoFormat spec.MaxDepth caps

            match formatRes with
            | Error err -> Error err
            | Ok chosenFormat ->
                match chosenFormat with
                | GrammarFormat.Gbnf ->
                    IdlCompiler.compileGbnf spec
                    |> Result.map (fun gbnf ->
                        let oc = OutputConstraint.GbnfGrammar gbnf

                        {
                            SelectedFormat = GrammarFormat.Gbnf
                            AppliedConstraint = Some oc
                            ForcedToolName = None
                            GuidedJsonSchema = None
                            Request = {
                                request with
                                    Options = request.Options |> CallOptions.withResponseSchema oc
                            }
                        })

                | GrammarFormat.XGrammar ->
                    IdlCompiler.compileXGrammar spec
                    |> Result.map (fun xg ->
                        let oc = OutputConstraint.XGrammar xg

                        {
                            SelectedFormat = GrammarFormat.XGrammar
                            AppliedConstraint = Some oc
                            ForcedToolName = None
                            GuidedJsonSchema = None
                            Request = {
                                request with
                                    Options = request.Options |> CallOptions.withResponseSchema oc
                            }
                        })

                | GrammarFormat.LlGuidance ->
                    IdlCompiler.compileLlGuidance spec
                    |> Result.map (fun llg ->
                        let oc = OutputConstraint.LlGuidance llg

                        {
                            SelectedFormat = GrammarFormat.LlGuidance
                            AppliedConstraint = Some oc
                            ForcedToolName = None
                            GuidedJsonSchema = None
                            Request = {
                                request with
                                    Options = request.Options |> CallOptions.withResponseSchema oc
                            }
                        })

                | GrammarFormat.StrictJsonSchema ->
                    IdlCompiler.compileStrictJsonSchema spec
                    |> Result.map (fun schemaJVal ->
                        let oc =
                            OutputConstraint.StrictJsonSchema(spec.SchemaName, spec.MaxDepth, schemaJVal)

                        {
                            SelectedFormat = GrammarFormat.StrictJsonSchema
                            AppliedConstraint = Some oc
                            ForcedToolName = None
                            GuidedJsonSchema = None
                            Request = {
                                request with
                                    Options = request.Options |> CallOptions.withResponseSchema oc
                            }
                        })

                | GrammarFormat.ToolSchema ->
                    IdlCompiler.compileStrictJsonSchema spec
                    |> Result.bind (fun schemaJVal ->
                        projectToolInputSchema caps spec.SchemaName spec.MaxDepth schemaJVal
                        |> Result.map (fun toolSchemaDoc ->
                            let synthTool: ToolDefinition = {
                                Name = spec.SchemaName
                                Description =
                                    "Emit structured output conforming strictly to the declared parameter schema."
                                InputSchema = toolSchemaDoc
                                Strict = Some true
                            }

                            let otherTools = request.Tools |> List.filter (fun t -> t.Name <> spec.SchemaName)

                            let updatedOptions = {
                                request.Options with
                                    ToolChoice = Some(ToolChoice.Specific spec.SchemaName)
                                    ResponseSchema = Option.None
                            }

                            {
                                SelectedFormat = GrammarFormat.ToolSchema
                                AppliedConstraint = None
                                ForcedToolName = Some spec.SchemaName
                                GuidedJsonSchema = None
                                Request = {
                                    request with
                                        Tools = otherTools @ [ synthTool ]
                                        Options = updatedOptions
                                }
                            }))

    /// Negotiate `constraintSpec` against `capabilities`, failing closed prior to network egress when unsupported.
    let negotiate
        (capabilities: ModelCapabilities)
        (constraintSpec: StructuredConstraint)
        (request: CallRequest)
        : Result<NegotiatedConstraint, StructuredError> =
        let candidateRes =
            match constraintSpec with
            | StructuredConstraint.FromIdl spec -> negotiateIdlSpec capabilities spec request
            | StructuredConstraint.FromRawIdl(schemaName, rawIdl, root, symbols, maxDepth, reqFmt) ->
                IdlCompiler.checkIdl rawIdl
                |> Result.bind (fun checkedIdl ->
                    let spec = {
                        SchemaName = schemaName
                        Idl = checkedIdl
                        Root = root
                        Symbols = symbols
                        MaxDepth = maxDepth
                        Whitespace = WhitespaceMode.StandardJson
                        RequiredFormat = reqFmt
                    }

                    negotiateIdlSpec capabilities spec request)

            | StructuredConstraint.Precompiled artifact ->
                let fmt = CompiledConstraint.format artifact

                let depthOpt =
                    match artifact with
                    | CompiledConstraint.StrictJsonSchema(_, d, _) -> Some d
                    | _ -> None

                supportsFormat depthOpt fmt capabilities
                |> Result.map (fun () ->
                    let oc = CompiledConstraint.toOutputConstraint artifact

                    {
                        SelectedFormat = fmt
                        AppliedConstraint = Some oc
                        ForcedToolName = None
                        GuidedJsonSchema = None
                        Request = {
                            request with
                                Options = request.Options |> CallOptions.withResponseSchema oc
                        }
                    })

            | StructuredConstraint.GuidedJson(schemaName, maxDepth, schema) ->
                if String.IsNullOrWhiteSpace schemaName then
                    Error(
                        StructuredError.WireBuildFailed(
                            ProviderError.Configuration "GuidedJson schemaName must be non-empty."
                        )
                    )
                else
                    let isOpenAICompat =
                        match capabilities.Provider, capabilities.ApiSurface with
                        | ProviderFamily.OpenAICompatible _, ApiSurface.OpenAIChatCompletions -> true
                        | _ -> false

                    if not isOpenAICompat then
                        Error(
                            StructuredError.CapabilityRefused(
                                capabilities.ModelId,
                                capabilities.ApiSurface,
                                "guided_json",
                                "Top-level guided_json requires an OpenAI-compatible self-hosted chat surface."
                            )
                        )
                    else
                        supportsFormat (Some maxDepth) GrammarFormat.StrictJsonSchema capabilities
                        |> Result.bind (fun () ->
                            match JDoc.ofJVal schema with
                            | Error err ->
                                Error(
                                    StructuredError.WireBuildFailed(
                                        ProviderError.SchemaUnsupported("guided_json", DecodeError.render err)
                                    )
                                )
                            | Ok rawDoc ->
                                let stripped =
                                    match rawDoc with
                                    | DObj fs -> DObj(fs |> List.filter (fun (k, _) -> k <> "$schema"))
                                    | other -> other

                                Ok {
                                    SelectedFormat = GrammarFormat.StrictJsonSchema
                                    AppliedConstraint = None
                                    ForcedToolName = None
                                    GuidedJsonSchema = Some stripped
                                    Request = {
                                        request with
                                            Options = {
                                                request.Options with
                                                    ResponseSchema = Option.None
                                            }
                                    }
                                })

            | StructuredConstraint.StructuralTag(beginTag, endTag, maxDepth, schema) ->
                match validateDepthRange maxDepth with
                | Error err -> Error err
                | Ok() ->
                    let hasCfgBackend =
                        capabilities.ApiSurface = ApiSurface.OpenAIChatCompletions
                        && (capabilities.GrammarSupport
                            |> List.exists (function
                                | GrammarSupport.XGrammar
                                | GrammarSupport.LlGuidance -> true
                                | _ -> false))

                    if not hasCfgBackend then
                        Error(
                            StructuredError.CapabilityRefused(
                                capabilities.ModelId,
                                capabilities.ApiSurface,
                                "structural_tag",
                                "structural_tag requires an OpenAI-compatible chat endpoint declaring XGrammar or LlGuidance support."
                            )
                        )
                    else
                        let oc = OutputConstraint.StructuralTag(beginTag, endTag, schema)

                        Ok {
                            SelectedFormat = GrammarFormat.XGrammar
                            AppliedConstraint = Some oc
                            ForcedToolName = None
                            GuidedJsonSchema = None
                            Request = {
                                request with
                                    Options = request.Options |> CallOptions.withResponseSchema oc
                            }
                        }

        // Dry-run target wire projection so incompatible schema constructs fail closed prior to network egress.
        candidateRes
        |> Result.bind (fun negotiated ->
            emitVendorWireDoc false capabilities negotiated
            |> Result.map (fun _ -> negotiated))

    /// Negotiate `constraintSpec` and emit the target vendor's JSON wire request document.
    let buildVendorRequestWith
        (stream: bool)
        (capabilities: ModelCapabilities)
        (constraintSpec: StructuredConstraint)
        (request: CallRequest)
        : Result<NegotiatedConstraint * JDoc, StructuredError> =
        negotiate capabilities constraintSpec request
        |> Result.bind (fun negotiated ->
            emitVendorWireDoc stream capabilities negotiated
            |> Result.map (fun wireDoc -> negotiated, wireDoc))

    /// Negotiate `constraintSpec` and emit a non-streaming vendor JSON wire request document.
    let buildVendorRequest
        (capabilities: ModelCapabilities)
        (constraintSpec: StructuredConstraint)
        (request: CallRequest)
        : Result<NegotiatedConstraint * JDoc, StructuredError> =
        buildVendorRequestWith false capabilities constraintSpec request

    /// Negotiate `constraintSpec` and emit a streaming vendor JSON wire request document.
    let buildVendorStreamRequest
        (capabilities: ModelCapabilities)
        (constraintSpec: StructuredConstraint)
        (request: CallRequest)
        : Result<NegotiatedConstraint * JDoc, StructuredError> =
        buildVendorRequestWith true capabilities constraintSpec request
