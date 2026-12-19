// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

/// Automated trade-secret and protocol boundary checks over `ModelCapabilities` and `ModelCatalogue`.
/// Runs on both .NET and Fable/Node.
module Fuaran.AI.Tests.BoundaryTests

open Fuaran.Core
open Fuaran.AI
open Fuaran.AI.MVU
open Fuaran.AI.Tests.Check

/// Allowed JSON member keys on an encoded `ModelCapabilities` record — strictly static public vendor facts.
let allowedCapabilityKeys: Set<string> =
    Set.ofList [
        "provider"
        "modelId"
        "apiSurface"
        "contextWindowTokens"
        "maxOutputTokens"
        "inputModalities"
        "outputModalities"
        "supportsStreaming"
        "supportsToolUse"
        "supportsParallelToolCalls"
        "supportsPromptCaching"
        "supportsThinking"
        "supportsEffort"
        "structuredOutput"
        "grammarSupport"
    ]

/// Banned substrings that must never appear in `ModelCapabilities` member names or catalogue values:
/// empirical failure-rate curves, routing/fallback/triage model pointers, effort ladders, or prompt templates.
let bannedPolicyTerms: string list = [
    "failurerate"
    "errorrate"
    "empirical"
    "fallback"
    "triage"
    "routing"
    "route"
    "ladder"
    "posture"
    "promptpack"
    "systemprompt"
    "exemplar"
    "price"
    "costper"
    "weight"
    "priority"
    "tier"
]

/// Additional substrings forbidden in `ReferencePrompt` output and `Fuaran.AI.MVU` sources to lock out
/// learned prompt packs, few-shot exemplar seeding, corpus/RAG retrieval, and empirical routing ladders.
let bannedPromptAndMvuTerms: string list =
    bannedPolicyTerms
    @ [ "few-shot"; "fewshot"; "rag"; "retrieval"; "corpus"; "```" ]

let cases (host: RepoHost) : Case list = [
    case
        "ModelCatalogue contains non-empty unique entries across Anthropic, OpenAI (Chat + Responses), and Google"
        (fun expect ->
            expect "ModelCatalogue.known is non-empty" (not ModelCatalogue.known.IsEmpty)

            let pairs =
                ModelCatalogue.known
                |> List.map (fun c -> c.ModelId.ToLowerInvariant(), c.ApiSurface)

            equal expect "unique (modelId, apiSurface) pairs" (List.length (List.distinct pairs)) (List.length pairs)

            expect
                "catalogue covers AnthropicMessages"
                (ModelCatalogue.known
                 |> List.exists (fun c -> c.ApiSurface = ApiSurface.AnthropicMessages))

            expect
                "catalogue covers OpenAIChatCompletions"
                (ModelCatalogue.known
                 |> List.exists (fun c -> c.ApiSurface = ApiSurface.OpenAIChatCompletions))

            expect
                "catalogue covers OpenAIResponses"
                (ModelCatalogue.known
                 |> List.exists (fun c -> c.ApiSurface = ApiSurface.OpenAIResponses))

            expect
                "catalogue covers GeminiGenerateContent"
                (ModelCatalogue.known
                 |> List.exists (fun c -> c.ApiSurface = ApiSurface.GeminiGenerateContent))

            equal
                expect
                "tryFind normalises models/ prefix for Gemini"
                (ModelCatalogue.tryFind "gemini-2.5-pro")
                (ModelCatalogue.tryFind "models/gemini-2.5-pro"))

    case
        "ModelCapabilities carries static public vendor facts only — zero routing ladders, failure curves, or prompts"
        (fun expect ->
            for entry in ModelCatalogue.known do
                expect (sprintf "%s has positive ContextWindowTokens" entry.ModelId) (entry.ContextWindowTokens > 0)

                expect (sprintf "%s has positive MaxOutputTokens" entry.ModelId) (entry.MaxOutputTokens > 0)
                expect (sprintf "%s declares InputModalities" entry.ModelId) (not entry.InputModalities.IsEmpty)
                expect (sprintf "%s declares OutputModalities" entry.ModelId) (not entry.OutputModalities.IsEmpty)

                let doc = Codec.encodeModelCapabilities entry

                match JDoc.tryMembers doc with
                | Option.None -> expect "encoded ModelCapabilities is a JSON object" false
                | Some fields ->
                    let keys = fields |> List.map fst |> Set.ofList
                    equal expect (sprintf "%s exact static-fact member set" entry.ModelId) allowedCapabilityKeys keys

                    for (memberName, _) in fields do
                        let lower = memberName.ToLowerInvariant()

                        for banned in bannedPolicyTerms do
                            expect
                                (sprintf
                                    "ModelCapabilities member '%s' must not contain policy/routing term '%s'"
                                    memberName
                                    banned)
                                (not (lower.Contains banned))

                let json =
                    ok (entry.ModelId + " write") (Codec.writeJsonWith Codec.encodeModelCapabilities entry)

                let roundTripped =
                    ok (entry.ModelId + " read") (Codec.readJsonWith Codec.decodeModelCapabilities json)

                equal expect (entry.ModelId + " round-trip") entry roundTripped)

    case
        "ReferencePrompt and Fuaran.AI.MVU lock out learned prompt packs, exemplars, retrieval, and routing ladders"
        (fun expect ->
            for toolSet in [ []; [ "readSchema"; "applyPlacement"; "presentSummary" ] ] do
                let prompt = ReferencePrompt.build toolSet
                let lines = prompt.Replace("\r\n", "\n").Split('\n')

                expect "ReferencePrompt is non-empty" (prompt.Trim().Length > 0)

                expect
                    (sprintf "ReferencePrompt line count (%d) <= %d" lines.Length ReferencePrompt.MaxLines)
                    (lines.Length <= ReferencePrompt.MaxLines)

                expect
                    (sprintf "ReferencePrompt char count (%d) <= %d" prompt.Length ReferencePrompt.MaxChars)
                    (prompt.Length <= ReferencePrompt.MaxChars)

                let lowerPrompt = prompt.ToLowerInvariant()

                for banned in bannedPromptAndMvuTerms do
                    expect
                        (sprintf "ReferencePrompt output must not contain '%s'" banned)
                        (not (lowerPrompt.Contains banned))

                for entry in ModelCatalogue.known do
                    expect
                        (sprintf "ReferencePrompt must not hard-code vendor model id '%s'" entry.ModelId)
                        (not (lowerPrompt.Contains(entry.ModelId.ToLowerInvariant())))

                equal
                    expect
                    "systemBlocks wraps ReferencePrompt.build in a single Text block"
                    [ ContentBlock.Text prompt ]
                    (ReferencePrompt.systemBlocks toolSet)

            let refPromptSource = host.ReadText "src/Fuaran.AI.MVU/ReferencePrompt.fs"
            let refPromptLines = refPromptSource.Replace("\r\n", "\n").Split('\n')

            expect
                (sprintf "ReferencePrompt.fs source stays compact (%d lines <= 80)" refPromptLines.Length)
                (refPromptLines.Length <= 80)

            let mvuSourceFiles = [
                "src/Fuaran.AI.MVU/ModelCallResource.fs"
                "src/Fuaran.AI.MVU/ReferencePrompt.fs"
                "src/Fuaran.AI.MVU/PlacementLoop.fs"
            ]

            let forbiddenMvuIdentifiers = [
                "fallbackchain"
                "routingladder"
                "modelrouter"
                "posturetable"
                "promptpack"
                "exemplarpack"
                "exemplarseed"
                "corpusretriever"
                "ragretriever"
                "failurerate"
            ]

            for relPath in mvuSourceFiles do
                expect (sprintf "%s exists" relPath) (host.Exists relPath)
                let lowerSrc = (host.ReadText relPath).ToLowerInvariant()

                for token in forbiddenMvuIdentifiers do
                    expect
                        (sprintf "%s must not define trade-secret policy/prompt identifier '%s'" relPath token)
                        (not (lowerSrc.Contains token)))

    case
        "Fuaran.AI.Structured locks out prompt-engineering templates, learned retry/decomposition heuristics, and routing ladders"
        (fun expect ->
            let structuredSourceFiles = [
                "src/Fuaran.AI.Structured/Types.fs"
                "src/Fuaran.AI.Structured/StructuredLexical.fs"
                "src/Fuaran.AI.Structured/IdlCompiler.fs"
                "src/Fuaran.AI.Structured/CapabilityNegotiator.fs"
                "src/Fuaran.AI.Structured/OutcomeDecoder.fs"
                "src/Fuaran.AI.Structured/StructuredCall.fs"
            ]

            let forbiddenStructuredIdentifiers = [
                "fallbackchain"
                "routingladder"
                "modelrouter"
                "posturetable"
                "promptpack"
                "systemprompt"
                "exemplar"
                "fewshot"
                "few-shot"
                "corpusretriever"
                "ragretriever"
                "failurerate"
                "skeletonpatch"
                "opdecomposition"
                "decompositioncurriculum"
                "jsonrepair"
                "repairjson"
                "retryheuristic"
                "distilledweight"
            ]

            for relPath in structuredSourceFiles do
                expect (sprintf "%s exists" relPath) (host.Exists relPath)
                let srcText = host.ReadText relPath
                expect (sprintf "%s is non-empty" relPath) (srcText.Trim().Length > 0)
                let lowerSrc = srcText.ToLowerInvariant()

                for token in forbiddenStructuredIdentifiers do
                    expect
                        (sprintf "%s must not contain prompt/heuristic/routing token '%s'" relPath token)
                        (not (lowerSrc.Contains token))

                for entry in ModelCatalogue.known do
                    expect
                        (sprintf "%s must not hard-code vendor model identifier '%s'" relPath entry.ModelId)
                        (not (lowerSrc.Contains(entry.ModelId.ToLowerInvariant()))))
]
