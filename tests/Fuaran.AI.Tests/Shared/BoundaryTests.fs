// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

/// Automated trade-secret and protocol boundary checks over `ModelCapabilities` and `ModelCatalogue`.
/// Runs on both .NET and Fable/Node.
module Fuaran.AI.Tests.BoundaryTests

open Fuaran.Core
open Fuaran.AI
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

let cases: Case list = [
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
]
