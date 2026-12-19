// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

/// Cross-host (.NET 10 + Fable 5 / Node 22) tests for `Fuaran.AI.Structured` constrained-decoding capability
/// negotiation, bounded-depth `Fuaran.Core.Idl` + `SymbolTable` lowering, cloud and self-hosted wire mappings,
/// and total `StructuredCallOutcome` response and stream decoding.
module Fuaran.AI.Tests.StructuredTests

open Fuaran.Core
open Fuaran.Core.Idl
open Fuaran.AI
open Fuaran.AI.Structured
open Fuaran.AI.Tests.Check

type MetricOp = {
    Table: string
    Column: string
    Agg: string
    Limit: int option
}

let private decodeMetricOp: JDocDecoder<MetricOp> =
    JDocDecoder.field "table" JDocDecoder.str
    |> JDocDecoder.bind (fun table ->
        JDocDecoder.field "column" JDocDecoder.str
        |> JDocDecoder.bind (fun column ->
            JDocDecoder.field "agg" JDocDecoder.str
            |> JDocDecoder.bind (fun agg ->
                JDocDecoder.optField "limit" JDocDecoder.int
                |> JDocDecoder.map (fun limit -> {
                    Table = table
                    Column = column
                    Agg = agg
                    Limit = limit
                }))))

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

let private queryDomainRawIdl: Idl = {
    Kinds = [
        {
            Tag = "metric_card"
            Category = "view"
            Fields = [ reqField "title" TStr; reqField "op" (TRecord("MetricOp", [])) ]
            Annotations = Annotations.Empty
        }
    ]
    Ops = [
        {
            Tag = "set_metric"
            Category = "mutation"
            Fields = [ reqField "targetId" TStr; reqField "metric" (TRecord("MetricOp", [])) ]
            Annotations = Annotations.Empty
        }
        {
            Tag = "clear_metric"
            Category = "mutation"
            Fields = [ reqField "targetId" TStr ]
            Annotations = Annotations.Empty
        }
    ]
    NodeFields = []
    Defaults = []
    Wire = {
        Discriminator = "$type"
        NodeEnvelope = NodeEnvelopeShape.NestedKind
        KeyOrder = KeyOrder.Declared
    }
    Harden = HardenPolicy.Undeclared
    Enums = [ Declare.enumOf "AggFn" [ "avg"; "count"; "max"; "sum" ] ]
    Records = [
        {
            Name = "MetricOp"
            Params = []
            Fields = [
                reqField "table" TStr
                reqField "column" TStr
                reqField "agg" (TEnum "AggFn")
                optField "limit" TInt
            ]
            Annotations = Annotations.Empty
            Inline = false
        }
    ]
    Unions = [
        {
            Name = "FilterExpr"
            Params = []
            Cases = [
                {
                    Tag = "eq_col"
                    Fields = [ reqField "column" TStr; reqField "literal" TStr ]
                    Annotations = Annotations.Empty
                    Hosted = Option.None
                }
                {
                    Tag = "and_expr"
                    Fields = [ reqField "items" (TList(TUnion("FilterExpr", []))) ]
                    Annotations = Annotations.Empty
                    Hosted = Option.None
                }
            ]
            Annotations = Annotations.Empty
            TagRule = UnionTagRule.CaseName
            Discrimination = UnionDiscrimination.Tagged
        }
    ]
    Contracts = []
}

let private checkedQueryIdl () : CheckedIdl =
    ok "check queryDomainRawIdl" (IdlCompiler.checkIdl queryDomainRawIdl)

let private activeSymbols () : Map<string, string list> =
    Map.ofList [
        "table", [ "orders"; "sessions" ]
        "column", [ "amount_cents"; "duration_ms" ]
        "AggFn", [ "count"; "sum" ]
    ]

let private parseJson (label: string) (raw: string) : JDoc =
    ok label (JDoc.read Codec.defaultLimits raw)

let private compactJson (label: string) (doc: JDoc) : string = ok label (JDoc.tryWrite doc)

let private basePromptRequest (model: string) : CallRequest = {
    System = []
    Messages = [ Message.userText "Sum order amounts." ]
    Tools = []
    Options =
        CallOptions.empty
        |> CallOptions.withModel model
        |> CallOptions.withMaxTokens 512
}

/// Recursively verifies that every `"type": "object"` schema node inside an OpenAI strict JSON Schema has
/// `"additionalProperties": false` and `"required"` equal to the exact set of `"properties"` keys.
let rec private assertOpenAIStrictObjectInvariants (expect: string -> bool -> unit) (path: string) (doc: JDoc) : unit =
    match doc with
    | DObj fields ->
        let isObj =
            fields
            |> List.exists (fun (k, v) -> (k = "type" && v = DStr "object") || k = "properties")

        if isObj then
            let addProps =
                fields
                |> List.tryFind (fun (k, _) -> k = "additionalProperties")
                |> Option.map snd

            equal expect (path + " additionalProperties = false") (Some(DBool false)) addProps

            let propKeys =
                match fields |> List.tryFind (fun (k, _) -> k = "properties") with
                | Some(_, DObj ps) -> ps |> List.map fst |> Set.ofList
                | _ -> Set.empty

            let reqKeys =
                match fields |> List.tryFind (fun (k, _) -> k = "required") with
                | Some(_, DArr items) ->
                    items
                    |> List.choose (function
                        | DStr s -> Some s
                        | _ -> None)
                    |> Set.ofList
                | _ -> Set.empty

            equal expect (path + " required equals all properties") propKeys reqKeys

        for (k, v) in fields do
            assertOpenAIStrictObjectInvariants expect (path + "." + k) v
    | DArr items ->
        items
        |> List.iteri (fun idx item -> assertOpenAIStrictObjectInvariants expect (sprintf "%s[%d]" path idx) item)
    | _ -> ()

/// Recursively verifies that a Gemini `responseSchema` contains zero `"$schema"`, `"$defs"`, or `"$ref"` keys.
let rec private assertGeminiAcyclicInlinedSchema (expect: string -> bool -> unit) (path: string) (doc: JDoc) : unit =
    match doc with
    | DObj fields ->
        for forbidden in [ "$schema"; "$defs"; "$ref"; "const" ] do
            expect
                (sprintf "%s must not carry '%s' in Gemini responseSchema" path forbidden)
                (not (fields |> List.exists (fun (k, _) -> k = forbidden)))

        for (k, v) in fields do
            assertGeminiAcyclicInlinedSchema expect (path + "." + k) v
    | DArr items ->
        items
        |> List.iteri (fun idx item -> assertGeminiAcyclicInlinedSchema expect (sprintf "%s[%d]" path idx) item)
    | _ -> ()

let cases (host: RepoHost) : Case list = [
    case
        "Deterministic Idl + SymbolTable lowering matches Anthropic, OpenAI Responses, Gemini, llama.cpp GBNF, and vLLM/SGLang XGrammar request bodies"
        (fun expect ->
            let checkedIdl = checkedQueryIdl ()

            let metricSpec =
                IdlConstraintSpec.create "MetricOp" checkedIdl (StructuredRoot.Record "MetricOp")
                |> IdlConstraintSpec.withSymbolMap (activeSymbols ())
                |> IdlConstraintSpec.withMaxDepth 4

            let constraintSpec = StructuredConstraint.FromIdl metricSpec

            // 1. Anthropic Messages (`claude-sonnet-4-6`): negotiates StrictJsonSchema onto output_config.format.
            let anthCaps = (ModelCatalogue.tryFind "claude-sonnet-4-6").Value

            let anthNeg, anthWire =
                ok
                    "Anthropic structured buildRequest"
                    (StructuredCall.buildRequest anthCaps constraintSpec (basePromptRequest "claude-sonnet-4-6"))

            equal expect "Anthropic selected StrictJsonSchema" GrammarFormat.StrictJsonSchema anthNeg.SelectedFormat

            let expectedAnth =
                parseJson
                    "expected Anthropic structured capture"
                    (host.ReadText "corpus/captures/anthropic/messages-structured-idl.request.json")

            equal
                expect
                "Anthropic structured wire request matches capture byte-for-byte"
                (compactJson "expected Anthropic" expectedAnth)
                (compactJson "actual Anthropic" anthWire)

            // Also verify Anthropic ToolSchemaOnly mode emits tools + tool_choice = { type: "tool", name: "MetricOp" }.
            let anthToolOnlyCaps = {
                anthCaps with
                    GrammarSupport = [ GrammarSupport.ToolSchemaOnly ]
            }

            let anthToolNeg, anthToolWire =
                ok
                    "Anthropic ToolSchemaOnly buildRequest"
                    (StructuredCall.buildRequest
                        anthToolOnlyCaps
                        constraintSpec
                        (basePromptRequest "claude-sonnet-4-6"))

            equal
                expect
                "Anthropic ToolSchemaOnly selected ToolSchema"
                GrammarFormat.ToolSchema
                anthToolNeg.SelectedFormat

            equal expect "Anthropic ToolSchemaOnly ForcedToolName" (Some "MetricOp") anthToolNeg.ForcedToolName
            let anthToolJson = compactJson "Anthropic ToolSchemaOnly wire" anthToolWire

            expect
                "Anthropic ToolSchemaOnly emits tool_choice specific tool"
                (anthToolJson.Contains "\"tool_choice\":{\"type\":\"tool\",\"name\":\"MetricOp\"}")

            // 2. OpenAI Responses (`o4-mini`) & OpenAI Chat (`gpt-4o`): strict JSON Schema with additionalProperties=false and all properties required.
            let oaRespCaps = (ModelCatalogue.tryFind "o4-mini").Value

            let oaNeg, oaWire =
                ok
                    "OpenAI Responses structured buildRequest"
                    (StructuredCall.buildRequest oaRespCaps constraintSpec (basePromptRequest "o4-mini"))

            equal
                expect
                "OpenAI Responses selected StrictJsonSchema"
                GrammarFormat.StrictJsonSchema
                oaNeg.SelectedFormat

            let expectedOa =
                parseJson
                    "expected OpenAI Responses structured capture"
                    (host.ReadText "corpus/captures/openai-responses/responses-structured-idl.request.json")

            equal
                expect
                "OpenAI Responses structured wire request matches capture byte-for-byte"
                (compactJson "expected OpenAI Responses" expectedOa)
                (compactJson "actual OpenAI Responses" oaWire)

            let oaSchemaDoc =
                match JDoc.tryMembers oaWire with
                | Some fs ->
                    fs
                    |> List.tryFind (fun (k, _) -> k = "text")
                    |> Option.bind (fun (_, tDoc) -> JDoc.tryMembers tDoc)
                    |> Option.bind (List.tryFind (fun (k, _) -> k = "format"))
                    |> Option.bind (fun (_, fDoc) -> JDoc.tryMembers fDoc)
                    |> Option.bind (List.tryFind (fun (k, _) -> k = "schema"))
                    |> Option.map snd
                | None -> None

            expect "OpenAI Responses wire contains text.format.schema" oaSchemaDoc.IsSome
            assertOpenAIStrictObjectInvariants expect "openai_responses.schema" oaSchemaDoc.Value

            let oaChatCaps = (ModelCatalogue.tryFind "gpt-4o").Value

            let _, oaChatWire =
                ok
                    "OpenAI Chat structured buildRequest"
                    (StructuredCall.buildRequest oaChatCaps constraintSpec (basePromptRequest "gpt-4o"))

            let oaChatJson = compactJson "OpenAI Chat structured" oaChatWire

            expect
                "OpenAI Chat carries response_format json_schema strict"
                (oaChatJson.Contains "\"response_format\":{\"type\":\"json_schema\"")

            expect "OpenAI Chat narrows excluded enum symbol 'avg'" (not (oaChatJson.Contains "\"avg\""))

            // 3. Google Gemini (`gemini-2.5-flash`): generationConfig.responseMimeType = "application/json" + acyclic inlined responseSchema.
            let gemCaps = (ModelCatalogue.tryFind "gemini-2.5-flash").Value

            let gemNeg, gemWire =
                ok
                    "Gemini structured buildRequest"
                    (StructuredCall.buildRequest gemCaps constraintSpec (basePromptRequest "gemini-2.5-flash"))

            equal expect "Gemini selected StrictJsonSchema" GrammarFormat.StrictJsonSchema gemNeg.SelectedFormat

            let expectedGem =
                parseJson
                    "expected Gemini structured capture"
                    (host.ReadText "corpus/captures/gemini/generate-content-structured-idl.request.json")

            equal
                expect
                "Gemini structured wire request matches capture byte-for-byte"
                (compactJson "expected Gemini" expectedGem)
                (compactJson "actual Gemini" gemWire)

            assertGeminiAcyclicInlinedSchema expect "gemini_wire" gemWire

            // 4. llama.cpp (`ModelCatalogue.llamaCpp`): negotiates Gbnf onto top-level `"grammar"` field.
            let llamaCaps = ModelCatalogue.llamaCpp "qwen2.5-coder-7b-instruct" 32_768 4_096

            let llamaNeg, llamaWire =
                ok
                    "llama.cpp GBNF buildRequest"
                    (StructuredCall.buildRequest
                        llamaCaps
                        constraintSpec
                        (basePromptRequest "qwen2.5-coder-7b-instruct"))

            equal expect "llama.cpp selected Gbnf" GrammarFormat.Gbnf llamaNeg.SelectedFormat

            let expectedLlama =
                parseJson
                    "expected llama.cpp GBNF capture"
                    (host.ReadText "corpus/captures/llama-cpp/chat-gbnf-structured-idl.request.json")

            equal
                expect
                "llama.cpp GBNF wire request matches capture byte-for-byte"
                (compactJson "expected llama.cpp" expectedLlama)
                (compactJson "actual llama.cpp" llamaWire)

            let llamaJson = compactJson "llama.cpp wire" llamaWire
            expect "llama.cpp grammar includes narrowed 'orders' symbol" (llamaJson.Contains "orders")
            expect "llama.cpp grammar excludes unnarrowed 'avg' enum case" (not (llamaJson.Contains "\"avg\""))

            // 5. vLLM & SGLang (`ModelCatalogue.vllm` / `ModelCatalogue.sglang`): negotiates XGrammar onto `"guided_grammar"` + `"xgrammar"`.
            let vllmCaps = ModelCatalogue.vllm "qwen2.5-coder-14b-instruct" 32_768 4_096
            let sglangCaps = ModelCatalogue.sglang "qwen2.5-coder-14b-instruct" 32_768 4_096

            let vllmNeg, vllmWire =
                ok
                    "vLLM XGrammar buildRequest"
                    (StructuredCall.buildRequest
                        vllmCaps
                        constraintSpec
                        (basePromptRequest "qwen2.5-coder-14b-instruct"))

            let sglangNeg, sglangWire =
                ok
                    "SGLang XGrammar buildRequest"
                    (StructuredCall.buildRequest
                        sglangCaps
                        constraintSpec
                        (basePromptRequest "qwen2.5-coder-14b-instruct"))

            equal expect "vLLM selected XGrammar" GrammarFormat.XGrammar vllmNeg.SelectedFormat
            equal expect "SGLang selected XGrammar" GrammarFormat.XGrammar sglangNeg.SelectedFormat

            let expectedVllm =
                parseJson
                    "expected vLLM XGrammar capture"
                    (host.ReadText "corpus/captures/vllm/chat-xgrammar-structured-idl.request.json")

            equal
                expect
                "vLLM XGrammar wire request matches capture byte-for-byte"
                (compactJson "expected vLLM" expectedVllm)
                (compactJson "actual vLLM" vllmWire)

            equal
                expect
                "SGLang and vLLM emit identical deterministic XGrammar request payload"
                (compactJson "vLLM" vllmWire)
                (compactJson "SGLang" sglangWire))

    case
        "Pre-compiled CompiledConstraint artifacts (StrictJsonSchema, GbnfGrammar, XGrammar, LlGuidance), GuidedJson, StructuralTag, and recursive bounded-depth (1..24) lower deterministically"
        (fun expect ->
            let checkedIdl = checkedQueryIdl ()

            let recSpecDepth3 =
                IdlConstraintSpec.create "FilterExpr" checkedIdl (StructuredRoot.Union "FilterExpr")
                |> IdlConstraintSpec.withSymbolMap (Map.ofList [ "column", [ "status"; "region" ] ])
                |> IdlConstraintSpec.withMaxDepth 3

            let strictJVal =
                ok "compileStrictJsonSchema D=3" (IdlCompiler.compileStrictJsonSchema recSpecDepth3)

            let gbnfText = ok "compileGbnf D=3" (IdlCompiler.compileGbnf recSpecDepth3)

            let xgrammarText =
                ok "compileXGrammar D=3" (IdlCompiler.compileXGrammar recSpecDepth3)

            let llguidanceText =
                ok "compileLlGuidance D=3" (IdlCompiler.compileLlGuidance recSpecDepth3)

            // Pre-compiled artifacts pass into StructuredCall.buildRequest with zero friction.
            let _, anthFromPrecompiled =
                ok
                    "precompiled StrictJsonSchema on Anthropic"
                    (StructuredCall.buildRequest
                        (ModelCatalogue.tryFind "claude-opus-4-6").Value
                        (StructuredConstraint.Precompiled(
                            CompiledConstraint.StrictJsonSchema("FilterExpr", 3, strictJVal)
                        ))
                        (basePromptRequest "claude-opus-4-6"))

            expect
                "Anthropic precompiled carries FilterExpr__d3 bounded unfolding"
                ((compactJson "anth precompiled" anthFromPrecompiled).Contains "FilterExpr__d3")

            let _, llamaFromPrecompiled =
                ok
                    "precompiled GbnfGrammar on llama.cpp"
                    (StructuredCall.buildRequest
                        (ModelCatalogue.llamaCpp "local-7b" 16_384 2_048)
                        (StructuredConstraint.Precompiled(CompiledConstraint.GbnfGrammar gbnfText))
                        (basePromptRequest "local-7b"))

            expect
                "llama.cpp precompiled carries top-level grammar"
                ((compactJson "llama precompiled" llamaFromPrecompiled).Contains "\"grammar\":")

            let vllmCaps = ModelCatalogue.vllm "local-14b" 32_768 4_096

            let _, vllmXGrammar =
                ok
                    "precompiled XGrammar on vLLM"
                    (StructuredCall.buildRequest
                        vllmCaps
                        (StructuredConstraint.Precompiled(CompiledConstraint.XGrammar xgrammarText))
                        (basePromptRequest "local-14b"))

            expect
                "vLLM precompiled XGrammar sets guided_decoding_backend=xgrammar"
                ((compactJson "vllm xgrammar" vllmXGrammar).Contains "\"guided_decoding_backend\":\"xgrammar\"")

            let _, vllmLlGuidance =
                ok
                    "precompiled LlGuidance on vLLM"
                    (StructuredCall.buildRequest
                        vllmCaps
                        (StructuredConstraint.Precompiled(CompiledConstraint.LlGuidance llguidanceText))
                        (basePromptRequest "local-14b"))

            expect
                "vLLM precompiled LlGuidance sets guided_decoding_backend=guidance"
                ((compactJson "vllm llguidance" vllmLlGuidance).Contains "\"guided_decoding_backend\":\"guidance\"")

            let _, gpt41LlGuidance =
                ok
                    "precompiled LlGuidance on gpt-4.1 OpenAI Responses"
                    (StructuredCall.buildRequest
                        (ModelCatalogue.tryFind "gpt-4.1").Value
                        (StructuredConstraint.Precompiled(CompiledConstraint.LlGuidance llguidanceText))
                        (basePromptRequest "gpt-4.1"))

            expect
                "gpt-4.1 OpenAI Responses unwraps LlGuidance Lark grammar"
                ((compactJson "gpt-4.1 llguidance" gpt41LlGuidance).Contains "\"syntax\":\"lark\"")

            let _, vllmGuidedJson =
                ok
                    "GuidedJson on vLLM"
                    (StructuredCall.buildRequest
                        vllmCaps
                        (StructuredConstraint.GuidedJson("FilterExpr", 3, strictJVal))
                        (basePromptRequest "local-14b"))

            expect
                "vLLM GuidedJson emits top-level guided_json"
                ((compactJson "vllm guided_json" vllmGuidedJson).Contains "\"guided_json\":")

            let _, sglangStructuralTag =
                ok
                    "StructuralTag on SGLang"
                    (StructuredCall.buildRequest
                        (ModelCatalogue.sglang "local-14b" 32_768 4_096)
                        (StructuredConstraint.StructuralTag("<op>", "</op>", 3, strictJVal))
                        (basePromptRequest "local-14b"))

            expect
                "SGLang StructuralTag emits structural_tag response_format"
                ((compactJson "sglang structural_tag" sglangStructuralTag).Contains "\"type\":\"structural_tag\""))

    caseAsync
        "Fail-closed capability negotiation refuses unsupported grammars, depth overflows, JsonModeOnly/Unsupported models, and open-key OpenAI maps BEFORE network egress"
        (fun expect -> async {
            let checkedIdl = checkedQueryIdl ()

            let gbnfPrecompiled =
                StructuredConstraint.Precompiled(CompiledConstraint.GbnfGrammar "root ::= \"{}\"")

            let xgrammarPrecompiled =
                StructuredConstraint.Precompiled(CompiledConstraint.XGrammar "root ::= \"{}\"")

            let llguidancePrecompiled =
                StructuredConstraint.Precompiled(CompiledConstraint.LlGuidance "start: root\nroot: \"{}\"")

            let anthCaps = (ModelCatalogue.tryFind "claude-sonnet-4-6").Value
            let oaRespCaps = (ModelCatalogue.tryFind "o4-mini").Value
            let gemCaps = (ModelCatalogue.tryFind "gemini-2.5-pro").Value
            let llamaCaps = ModelCatalogue.llamaCpp "local-7b" 16_384 2_048

            let noGrammarEndpoint: ModelCapabilities = {
                Provider = ProviderFamily.OpenAICompatible "plain-gateway"
                ModelId = "plain-chat-v1"
                ApiSurface = ApiSurface.OpenAIChatCompletions
                ContextWindowTokens = 32_768
                MaxOutputTokens = 4_096
                InputModalities = [ Modality.Text ]
                OutputModalities = [ Modality.Text ]
                SupportsStreaming = true
                SupportsToolUse = false
                SupportsParallelToolCalls = false
                SupportsPromptCaching = false
                SupportsThinking = false
                SupportsEffort = false
                StructuredOutput = StructuredOutputSupport.JsonModeOnly
                GrammarSupport = []
            }

            // 1. GbnfGrammar refused on endpoints without GbnfGrammar support.
            for targetCaps in [ anthCaps; oaRespCaps; gemCaps; noGrammarEndpoint ] do
                match
                    StructuredCall.buildRequest targetCaps gbnfPrecompiled (basePromptRequest targetCaps.ModelId)
                with
                | Error(StructuredError.CapabilityRefused(mId, _, req, _)) ->
                    equal expect ("refused modelId matches " + targetCaps.ModelId) targetCaps.ModelId mId
                    expect "refused capability mentions gbnf" (req.ToLowerInvariant().Contains "gbnf")
                | other ->
                    failwithf "Expected fail-closed CapabilityRefused for GBNF on %s, got %A" targetCaps.ModelId other

            // 2. XGrammar refused on Anthropic, OpenAI Responses, Gemini, and llama.cpp.
            for targetCaps in [ anthCaps; oaRespCaps; gemCaps; llamaCaps; noGrammarEndpoint ] do
                match
                    StructuredCall.buildRequest targetCaps xgrammarPrecompiled (basePromptRequest targetCaps.ModelId)
                with
                | Error(StructuredError.CapabilityRefused _) -> ()
                | other ->
                    failwithf
                        "Expected fail-closed CapabilityRefused for XGrammar on %s, got %A"
                        targetCaps.ModelId
                        other

            // 3. LlGuidance refused on Anthropic, Gemini, o4-mini, and llama.cpp.
            for targetCaps in [ anthCaps; oaRespCaps; gemCaps; llamaCaps ] do
                match
                    StructuredCall.buildRequest targetCaps llguidancePrecompiled (basePromptRequest targetCaps.ModelId)
                with
                | Error(StructuredError.CapabilityRefused _) -> ()
                | other ->
                    failwithf
                        "Expected fail-closed CapabilityRefused for LlGuidance on %s, got %A"
                        targetCaps.ModelId
                        other

            // 4. AutoNegotiate on JsonModeOnly / Unsupported endpoint fails closed rather than dropping to json_object or free text!
            let autoSpec =
                StructuredConstraint.FromIdl(
                    IdlConstraintSpec.create "MetricOp" checkedIdl (StructuredRoot.Record "MetricOp")
                )

            match StructuredCall.buildRequest noGrammarEndpoint autoSpec (basePromptRequest "plain-chat-v1") with
            | Error(StructuredError.CapabilityRefused _) -> ()
            | other -> failwithf "Expected fail-closed CapabilityRefused on JsonModeOnly endpoint, got %A" other

            // 5. Depth bounds: maxDepth < 1, maxDepth > 24, and maxDepth > endpoint's StrictJsonSchema cap all fail closed!
            let shallowEndpoint = {
                anthCaps with
                    GrammarSupport = [ GrammarSupport.StrictJsonSchema 6 ]
            }

            let depth12Spec =
                StructuredConstraint.FromIdl(
                    IdlConstraintSpec.create "FilterExpr" checkedIdl (StructuredRoot.Union "FilterExpr")
                    |> IdlConstraintSpec.withMaxDepth 12
                )

            match StructuredCall.buildRequest shallowEndpoint depth12Spec (basePromptRequest anthCaps.ModelId) with
            | Error(StructuredError.CapabilityRefused _) -> ()
            | other -> failwithf "Expected CapabilityRefused when maxDepth=12 > endpoint cap=6, got %A" other

            for illegalDepth in [ 0; -3; 25; 100 ] do
                let badSpec =
                    StructuredConstraint.FromIdl(
                        IdlConstraintSpec.create "MetricOp" checkedIdl (StructuredRoot.Record "MetricOp")
                        |> IdlConstraintSpec.withMaxDepth illegalDepth
                    )

                match StructuredCall.buildRequest anthCaps badSpec (basePromptRequest anthCaps.ModelId) with
                | Error(StructuredError.InvalidMaxDepth(reqD, 24)) ->
                    equal expect "reported invalid depth" illegalDepth reqD
                | other -> failwithf "Expected InvalidMaxDepth for D=%d, got %A" illegalDepth other

            // 6. Open-key TMap schema on OpenAI strict JSON Schema fails closed with WireBuildFailed(SchemaUnsupported).
            let openMapSpec =
                StructuredConstraint.FromIdl(
                    IdlConstraintSpec.create "OpenAttributes" checkedIdl (StructuredRoot.Type(TMap TStr))
                )

            match StructuredCall.buildRequest oaRespCaps openMapSpec (basePromptRequest "o4-mini") with
            | Error(StructuredError.WireBuildFailed(ProviderError.SchemaUnsupported(feat, _))) ->
                equal expect "OpenAI map refusal feature" "additionalProperties" feat
            | other -> failwithf "Expected OpenAI strict SchemaUnsupported on open-key TMap, got %A" other

            // 7. Async completeAsync & streamAsync fire ZERO transport calls when capability negotiation refuses!
            let transportCalls = ref 0

            let countingComplete (_req: CallRequest) : Async<Result<CallResponse, ProviderError>> = async {
                transportCalls.Value <- transportCalls.Value + 1

                return
                    Ok {
                        Model = Some "plain-chat-v1"
                        Content = [ ContentBlock.Text "{}" ]
                        StopReason = StopReason.EndTurn
                        Usage = None
                        ModelOutcome = None
                    }
            }

            let countingStream
                (_req: CallRequest)
                (_onEvt: StreamEvent -> unit)
                : Async<Result<CallResponse, ProviderError>> =
                async {
                    transportCalls.Value <- transportCalls.Value + 1

                    return
                        Ok {
                            Model = Some "plain-chat-v1"
                            Content = []
                            StopReason = StopReason.EndTurn
                            Usage = None
                            ModelOutcome = None
                        }
                }

            let! completeOutcome =
                StructuredCall.completeAsync
                    countingComplete
                    noGrammarEndpoint
                    gbnfPrecompiled
                    decodeMetricOp
                    (basePromptRequest "plain-chat-v1")

            let! streamOutcome =
                StructuredCall.streamAsync
                    countingStream
                    anthCaps
                    gbnfPrecompiled
                    decodeMetricOp
                    ignore
                    (basePromptRequest "claude-sonnet-4-6")

            equal expect "zero network calls fired on negotiation refusal" 0 transportCalls.Value

            match completeOutcome, streamOutcome with
            | StructuredCallOutcome.TransportOrCapabilityError(StructuredError.CapabilityRefused _),
              StructuredCallOutcome.TransportOrCapabilityError(StructuredError.CapabilityRefused _) -> ()
            | _ ->
                failwithf
                    "Expected TransportOrCapabilityError(CapabilityRefused), got %A / %A"
                    completeOutcome
                    streamOutcome
        })

    case
        "Typed ProviderRefusal and TruncatedAtMaxTokens outcomes surface cleanly across constrained responses and SSE streams without throwing or repairing partial JSON"
        (fun expect ->
            // 1. OpenAI Chat structured refusal capture -> StopReason.ContentFilter -> StructuredCallOutcome.ProviderRefusal.
            let oaRefusalResp =
                ok
                    "read OpenAI Chat refusal capture"
                    (OpenAIChat.readResponseJson (
                        host.ReadText "corpus/captures/openai-chat/chat-structured-refusal.response.json"
                    ))

            equal
                expect
                "OpenAI Chat refusal maps to StopReason.ContentFilter"
                StopReason.ContentFilter
                oaRefusalResp.StopReason

            match StructuredCall.decodeResponse decodeMetricOp None oaRefusalResp with
            | StructuredCallOutcome.ProviderRefusal(reason, Some msg, _) ->
                equal expect "ProviderRefusal reason" StopReason.ContentFilter reason
                expect "ProviderRefusal preserves refusal message" (msg.Contains "restricted customer fields")
            | other -> failwithf "Expected ProviderRefusal on OpenAI Chat refusal capture, got %A" other

            // 2. OpenAI Chat & OpenAI Responses streaming refusal deltas -> ProviderRefusal.
            let oaChatRefusalFrames = [
                {
                    Event = None
                    Data =
                        "{\"id\":\"chatcmpl-r1\",\"model\":\"gpt-4o\",\"choices\":[{\"index\":0,\"delta\":{\"role\":\"assistant\",\"refusal\":\"Cannot comply\"},\"finish_reason\":null}]}"
                    Id = None
                    RetryMs = None
                }
                {
                    Event = None
                    Data =
                        "{\"id\":\"chatcmpl-r1\",\"model\":\"gpt-4o\",\"choices\":[{\"index\":0,\"delta\":{},\"finish_reason\":\"stop\"}]}"
                    Id = None
                    RetryMs = None
                }
                {
                    Event = None
                    Data = "[DONE]"
                    Id = None
                    RetryMs = None
                }
            ]

            let _, oaChatStreamEvents =
                ((OpenAIChat.initialStreamState, []), oaChatRefusalFrames)
                ||> List.fold (fun (st, acc) f ->
                    let st2, evs = OpenAIChat.stepStream st f
                    st2, acc @ evs)

            match StructuredCall.decodeStream decodeMetricOp None (Some "gpt-4o") oaChatStreamEvents with
            | StructuredCallOutcome.ProviderRefusal(StopReason.ContentFilter, Some msg, _) ->
                equal expect "OpenAI Chat streamed refusal message" "Cannot comply" msg
            | other -> failwithf "Expected ProviderRefusal on OpenAI Chat stream, got %A" other

            let oaRespRefusalFrames = [
                {
                    Event = Some "response.refusal.delta"
                    Data = "{\"type\":\"response.refusal.delta\",\"output_index\":0,\"delta\":\"Policy blocked.\"}"
                    Id = None
                    RetryMs = None
                }
                {
                    Event = Some "response.completed"
                    Data =
                        "{\"type\":\"response.completed\",\"response\":{\"model\":\"o4-mini\",\"status\":\"completed\",\"output\":[{\"type\":\"message\",\"content\":[{\"type\":\"refusal\",\"refusal\":\"Policy blocked.\"}]}]}}"
                    Id = None
                    RetryMs = None
                }
            ]

            let _, oaRespStreamEvents =
                ((OpenAIResponses.initialStreamState, []), oaRespRefusalFrames)
                ||> List.fold (fun (st, acc) f ->
                    let st2, evs = OpenAIResponses.stepStream st f
                    st2, acc @ evs)

            match StructuredCall.decodeStream decodeMetricOp None (Some "o4-mini") oaRespStreamEvents with
            | StructuredCallOutcome.ProviderRefusal(StopReason.ContentFilter, Some msg, _) ->
                equal expect "OpenAI Responses streamed refusal message" "Policy blocked." msg
            | other -> failwithf "Expected ProviderRefusal on OpenAI Responses stream, got %A" other

            // 3. Anthropic SSE stream truncated at max_tokens (corpus capture) -> TruncatedAtMaxTokens with exact partial JSON.
            let truncDoc =
                parseJson
                    "Anthropic truncated SSE capture"
                    (host.ReadText "corpus/captures/anthropic/messages-structured-truncated.sse.json")

            let truncFrames =
                ok "decode truncated EventFrames" ((JDocDecoder.list Codec.decodeEventFrame) truncDoc)

            let finalAnthState, truncEvents =
                ((Anthropic.initialStreamState, []), truncFrames)
                ||> List.fold (fun (st, acc) f ->
                    let st2, evs = Anthropic.stepStream st f
                    st2, acc @ evs)

            match
                StructuredCall.decodeStream decodeMetricOp None (Anthropic.streamModel finalAnthState) truncEvents
            with
            | StructuredCallOutcome.TruncatedAtMaxTokens(partial, Some usage, _) ->
                equal
                    expect
                    "un-repaired partial JSON preserved verbatim"
                    "{\"table\":\"orders\",\"column\":\"amount_ce"
                    partial

                equal expect "truncated stream output token count preserved" 16 usage.OutputTokens
            | other -> failwithf "Expected TruncatedAtMaxTokens on Anthropic truncated stream, got %A" other

            // 4. Forced-tool-choice stream truncated mid-ToolInputDelta at max_tokens -> TruncatedAtMaxTokens (NOT MalformedResponse!).
            let toolTruncEvents = [
                StreamEvent.ToolUseStart(0, "toolu_01", "MetricOp")
                StreamEvent.ToolInputDelta(0, "{\"table\":\"orders\",\"col")
                StreamEvent.UsageDelta(Usage.create 80 12)
                StreamEvent.MessageStop StopReason.MaxTokens
            ]

            match StructuredCall.decodeStream decodeMetricOp None (Some "claude-sonnet-4-6") toolTruncEvents with
            | StructuredCallOutcome.TruncatedAtMaxTokens(partial, Some u, _) ->
                equal expect "truncated tool-input JSON preserved" "{\"table\":\"orders\",\"col" partial
                equal expect "truncated tool usage preserved" 12 u.OutputTokens
            | other -> failwithf "Expected TruncatedAtMaxTokens on truncated tool stream, got %A" other

            // 5. Valid constrained JSON text, forced ToolUse, and StructuralTag outputs decode totally into StructuredCallOutcome.Decoded!
            let validTextEvents = [
                StreamEvent.TextDelta(0, "{\"table\":\"orders\",")
                StreamEvent.TextDelta(0, "\"column\":\"amount_cents\",\"agg\":\"sum\",\"limit\":10}")
                StreamEvent.UsageDelta(Usage.create 64 18)
                StreamEvent.MessageStop StopReason.EndTurn
            ]

            match
                StructuredCall.decodeStream decodeMetricOp None (Some "qwen2.5-coder-14b-instruct") validTextEvents
            with
            | StructuredCallOutcome.Decoded(opVal, _, _) ->
                equal
                    expect
                    "decoded streamed MetricOp"
                    {
                        Table = "orders"
                        Column = "amount_cents"
                        Agg = "sum"
                        Limit = Some 10
                    }
                    opVal
            | other -> failwithf "Expected Decoded on valid constrained stream, got %A" other

            let checkedIdl = checkedQueryIdl ()

            let anthToolCaps = {
                (ModelCatalogue.tryFind "claude-sonnet-4-6").Value with
                    GrammarSupport = [ GrammarSupport.ToolSchemaOnly ]
            }

            let negotiatedTool =
                ok
                    "negotiate Anthropic ToolSchemaOnly"
                    (StructuredCall.negotiate
                        anthToolCaps
                        (StructuredConstraint.FromIdl(
                            IdlConstraintSpec.create "MetricOp" checkedIdl (StructuredRoot.Record "MetricOp")
                        ))
                        (basePromptRequest "claude-sonnet-4-6"))

            let toolResponse: CallResponse = {
                Model = Some "claude-sonnet-4-6"
                Content = [
                    ContentBlock.Thinking("Selecting sum over orders.amount_cents.", Some "sig_1")
                    ContentBlock.ToolUse(
                        "toolu_metric_1",
                        "MetricOp",
                        DObj [ "table", DStr "orders"; "column", DStr "amount_cents"; "agg", DStr "sum" ]
                    )
                ]
                StopReason = StopReason.ToolUse
                Usage = Some(Usage.create 100 24)
                ModelOutcome = None
            }

            match StructuredCall.decodeResponse decodeMetricOp (Some negotiatedTool) toolResponse with
            | StructuredCallOutcome.Decoded(opVal, _, _) ->
                equal expect "decoded forced-tool MetricOp" None opVal.Limit
                equal expect "decoded forced-tool table" "orders" opVal.Table
            | other -> failwithf "Expected Decoded on forced-tool response, got %A" other

            let structuralNeg =
                ok
                    "negotiate StructuralTag"
                    (StructuredCall.negotiate
                        (ModelCatalogue.sglang "local-14b" 32_768 4_096)
                        (StructuredConstraint.StructuralTag("<metric>", "</metric>", 2, JObj [ "type", JStr "object" ]))
                        (basePromptRequest "local-14b"))

            let taggedResponse: CallResponse = {
                Model = Some "local-14b"
                Content = [
                    ContentBlock.Text
                        "Applying query: <metric>{\"table\":\"sessions\",\"column\":\"duration_ms\",\"agg\":\"count\",\"limit\":25}</metric>"
                ]
                StopReason = StopReason.EndTurn
                Usage = Some(Usage.create 40 20)
                ModelOutcome = None
            }

            match StructuredCall.decodeResponse decodeMetricOp (Some structuralNeg) taggedResponse with
            | StructuredCallOutcome.Decoded(opVal, _, _) ->
                equal expect "decoded StructuralTag table" "sessions" opVal.Table
                equal expect "decoded StructuralTag limit" (Some 25) opVal.Limit
            | other -> failwithf "Expected Decoded on StructuralTag response, got %A" other)

    case
        "Legacy 0.1.0 ModelCapabilities JSON omitting grammarSupport decodes cleanly with empty GrammarSupport"
        (fun expect ->
            let legacyV010Json =
                """{"provider":{"$type":"openai"},"modelId":"gpt-4o","apiSurface":{"$type":"openai_chat_completions"},"contextWindowTokens":128000,"maxOutputTokens":16384,"inputModalities":["text"],"outputModalities":["text"],"supportsStreaming":true,"supportsToolUse":true,"supportsParallelToolCalls":true,"supportsPromptCaching":true,"supportsThinking":false,"supportsEffort":false,"structuredOutput":{"$type":"strict_json_schema"}}"""

            let decoded =
                ok "decode 0.1.0 ModelCapabilities" (Codec.readJsonWith Codec.decodeModelCapabilities legacyV010Json)

            equal expect "omitted grammarSupport defaults to []" [] decoded.GrammarSupport)
]
