// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

/// Host-neutral unit and round-trip tests over the `Fuaran.AI` contract and lossless `JDoc` codecs.
module Fuaran.AI.Tests.ContractTests

open System
open Fuaran.Core
open Fuaran.AI
open Fuaran.AI.Tests.Check

let private roundTrip
    (expect: string -> bool -> unit)
    (label: string)
    (encode: 'T -> JDoc)
    (decode: JDocDecoder<'T>)
    (value: 'T)
    =
    let json = ok (label + " writeJson") (Codec.writeJsonWith encode value)
    let decoded = ok (label + " readJson") (Codec.readJsonWith decode json)
    equal expect (label + " value round-trip") value decoded

    let reencoded =
        ok (label + " second writeJson") (Codec.writeJsonWith encode decoded)

    equal expect (label + " canonical bytes stability") json reencoded

let cases: Case list = [
    case
        "ordered content blocks preserve exact sequence, opaque thinking signatures, and tool error flags"
        (fun expect ->
            let imgBytes = [| 137uy; 80uy; 78uy; 71uy |]
            let imgSource = ImageSource.ofBytes "image/png" imgBytes
            equal expect "ImageSource.tryBytes recovers bytes" (Some imgBytes) (ImageSource.tryBytes imgSource)

            let provenance: BlockProvenance = {
                Kind = "table"
                Request = DObj [ "dataset", DStr "regional_traffic"; "limit", DNum "25" ]
                FactIds = [ "fact:10"; "fact:11" ]
                Withheld = [
                    {
                        PolicyId = "policy:min-group"
                        Count = 3
                    }
                ]
                Citations = [ "view:traffic@v1" ]
                Attributes = [ "grain", "hourly"; "region", "eu-north" ]
            }

            equal expect "withheldTotal sums across policies" 3 (BlockProvenance.withheldTotal provenance)

            let blocks = [
                ContentBlock.Thinking("Inspecting schema constraints first.", Some "sig_opaque_abc123==")
                ContentBlock.RedactedThinking "redacted_opaque_xyz987=="
                ContentBlock.Text "Let me check the traffic summary."
                ContentBlock.Image imgSource
                ContentBlock.ToolUse(
                    "call_01",
                    "read_traffic",
                    DObj [ "region", DStr "eu-north"; "cursor", DNull; "budget", DNum "412000.00" ]
                )
                ContentBlock.ToolResult("call_01", Some "read_traffic", ToolResultContent.Text "timeout", true)
                ContentBlock.GovernedBlock(
                    "[governed_block: kind=table, facts=2, withheld=3]",
                    Some(DObj [ "secretHostGrid", DArr [ DNum "1" ] ]),
                    provenance
                )
            ]

            let msg = Message.assistant blocks
            roundTrip expect "ordered assistant message" Codec.encodeMessage Codec.decodeMessage msg

            let governedSummary = ContentBlock.redactedSummary blocks[6]
            expect "governed summary omits raw host payload" (not (governedSummary.Contains "secretHostGrid"))
            let imgSummary = ContentBlock.redactedSummary blocks[3]
            expect "image summary omits raw base64 payload" (not (imgSummary.Contains "iVBOR")))

    case
        "Unknown(JDoc) preserves nulls, exact decimal scale, 64-bit numbers, member order, and colliding tags losslessly"
        (fun expect ->
            let foreignVendorBlock =
                DObj [
                    "type", DStr "web_search_tool_result"
                    "tool_use_id", DStr "srvtoolu_99"
                    "metadata", DNull
                    "exactCost", DNum "412000.00"
                    "highPrecisionId", DNum "9007199254740993"
                    "nested", DObj [ "z_first", DBool true; "a_second", DNull ]
                ]

            let rawWire = ok "foreign block write" (JDoc.tryWrite foreignVendorBlock)

            let decodedBlock =
                ok "foreign block decode" (Codec.readJsonWith Codec.decodeContentBlock rawWire)

            equal expect "decoded as ContentBlock.Unknown" (ContentBlock.Unknown foreignVendorBlock) decodedBlock

            let writtenBack =
                ok "foreign block re-encode" (Codec.writeJsonWith Codec.encodeContentBlock decodedBlock)

            equal expect "foreign vendor block round-trips byte-for-byte" rawWire writtenBack

            let collidingRaw = DObj [ "$type", DStr "text"; "unexpectedShape", DNum "42" ]

            roundTrip
                expect
                "Unknown block carrying reserved $type tag"
                Codec.encodeContentBlock
                Codec.decodeContentBlock
                (ContentBlock.Unknown collidingRaw)

            roundTrip
                expect
                "Unknown block carrying scalar DNull"
                Codec.encodeContentBlock
                Codec.decodeContentBlock
                (ContentBlock.Unknown DNull)

            let unknownImage =
                ImageSource.Unknown(DObj [ "file_id", DStr "file-abc"; "extra", DNull ])

            roundTrip expect "ImageSource.Unknown" Codec.encodeImageSource Codec.decodeImageSource unknownImage

            let unknownToolResult =
                ToolResultContent.Unknown(DObj [ "artifactRef", DStr "blob:1"; "meta", DNull ])

            roundTrip
                expect
                "ToolResultContent.Unknown"
                Codec.encodeToolResultContent
                Codec.decodeToolResultContent
                unknownToolResult

            let unknownThinking =
                ThinkingMode.Unknown(DObj [ "mode", DStr "interleaved_v2"; "effortCap", DNull ])

            roundTrip expect "ThinkingMode.Unknown" Codec.encodeThinkingMode Codec.decodeThinkingMode unknownThinking

            let unknownScope =
                CacheScope.Unknown(DObj [ "tier", DStr "dedicated"; "pin", DNull ])

            roundTrip expect "CacheScope.Unknown" Codec.encodeCacheScope Codec.decodeCacheScope unknownScope

            let unknownTarget = CacheTarget.Unknown(DObj [ "prefixHash", DStr "abc" ])
            roundTrip expect "CacheTarget.Unknown" Codec.encodeCacheTarget Codec.decodeCacheTarget unknownTarget

            let unknownChoice =
                ToolChoice.Unknown(DObj [ "type", DStr "allowed_tools"; "tools", DArr [] ])

            roundTrip expect "ToolChoice.Unknown" Codec.encodeToolChoice Codec.decodeToolChoice unknownChoice

            let unknownConstraint =
                OutputConstraint.Unknown(DObj [ "regex", DStr "[A-Z]{3}-[0-9]{4}" ])

            roundTrip
                expect
                "OutputConstraint.Unknown"
                Codec.encodeOutputConstraint
                Codec.decodeOutputConstraint
                unknownConstraint

            let unknownFamily = ProviderFamily.Unknown(DObj [ "vendor", DStr "custom_asic" ])

            roundTrip
                expect
                "ProviderFamily.Unknown"
                Codec.encodeProviderFamily
                Codec.decodeProviderFamily
                unknownFamily

            let unknownSurface = ApiSurface.Unknown(DObj [ "transport", DStr "grpc_v1" ])
            roundTrip expect "ApiSurface.Unknown" Codec.encodeApiSurface Codec.decodeApiSurface unknownSurface

            let unknownStructured =
                StructuredOutputSupport.Unknown(DObj [ "engine", DStr "dfa_mask" ])

            roundTrip
                expect
                "StructuredOutputSupport.Unknown"
                Codec.encodeStructuredOutputSupport
                Codec.decodeStructuredOutputSupport
                unknownStructured)

    case
        "Usage, StopReason, and ProviderError preserve unreported counters, unknown tokens, and RetryAfter delays"
        (fun expect ->
            let bareUsage = Usage.create 120 45
            equal expect "bare usage totalInputTokens" 120 (Usage.totalInputTokens bareUsage)
            equal expect "bare usage visibleOutputTokens" 45 (Usage.visibleOutputTokens bareUsage)
            roundTrip expect "bare Usage omits unreported fields" Codec.encodeUsage Codec.decodeUsage bareUsage

            let fullUsage =
                Usage.create 100 240
                |> Usage.withCache (Some 1024) (Some 512)
                |> Usage.withReasoning ReasoningSplitSource.Native 90

            equal expect "full usage totalInputTokens" 1636 (Usage.totalInputTokens fullUsage)
            equal expect "full usage visibleOutputTokens" 150 (Usage.visibleOutputTokens fullUsage)
            roundTrip expect "full Usage" Codec.encodeUsage Codec.decodeUsage fullUsage

            for reason in
                [
                    StopReason.EndTurn
                    StopReason.ToolUse
                    StopReason.MaxTokens
                    StopReason.StopSequence
                    StopReason.ContentFilter
                    StopReason.PauseTurn
                    StopReason.Unknown "vendor_new_stop_2027"
                ] do
                roundTrip expect "StopReason" Codec.encodeStopReason Codec.decodeStopReason reason

            let delay = RetryAfter.ofSeconds 15
            equal expect "RetryAfter.ofSeconds" 15000L delay.DelayMs
            equal expect "RetryAfter.toTimeSpan" (TimeSpan.FromSeconds 15.0) (RetryAfter.toTimeSpan delay)

            let rateErr = ProviderError.RateLimited(Some 429, Some delay, "Rate limit reached")
            expect "RateLimited is retryable" (ProviderError.isRetryable rateErr)
            equal expect "RateLimited carries RetryAfter" (Some delay) (ProviderError.retryAfter rateErr)
            roundTrip expect "RateLimited error" Codec.encodeProviderError Codec.decodeProviderError rateErr

            let exhausted = ProviderError.RetriesExhausted(4, rateErr)
            expect "RetriesExhausted is terminal" (not (ProviderError.isRetryable exhausted))
            equal expect "RetriesExhausted unwraps inner RetryAfter" (Some delay) (ProviderError.retryAfter exhausted)
            roundTrip expect "RetriesExhausted error" Codec.encodeProviderError Codec.decodeProviderError exhausted

            let unknownErr =
                ProviderError.Unknown(DObj [ "code", DStr "over_capacity"; "meta", DNull ])

            expect "Unknown error defaults non-retryable" (not (ProviderError.isRetryable unknownErr))
            roundTrip expect "ProviderError.Unknown" Codec.encodeProviderError Codec.decodeProviderError unknownErr)

    case
        "CallOptions builders set and append role-projected cache hints and structured output / grammar constraints"
        (fun expect ->
            let schemaDoc =
                DObj [
                    "type", DStr "object"
                    "properties", DObj [ "verdict", DObj [ "type", DStr "string" ] ]
                    "required", DArr [ DStr "verdict" ]
                ]

            let opts =
                CallOptions.empty
                |> CallOptions.withModel "claude-opus-4-6"
                |> CallOptions.withMaxTokens 2048
                |> CallOptions.withTemperature 0.0
                |> CallOptions.withEffort EffortLevel.High
                |> CallOptions.withThinking ThinkingMode.Adaptive
                |> CallOptions.addCacheHint {
                    Target = CacheTarget.Tools
                    Scope = CacheScope.Shared
                    TtlSeconds = Option.None
                }
                |> CallOptions.addCacheHint {
                    Target = CacheTarget.SystemBlock 1
                    Scope = CacheScope.RoleProjected "sha256:abcdef0123456789"
                    TtlSeconds = Some 300
                }
                |> CallOptions.withToolChoice (ToolChoice.Specific "emit_verdict")
                |> CallOptions.withResponseSchema (
                    OutputConstraint.JsonSchema("Verdict", Some "Turn verdict", schemaDoc, true)
                )
                |> CallOptions.addStopSequence "END"

            equal expect "two cache hints appended in order" 2 opts.CacheHints.Length

            let req: CallRequest = {
                System = [
                    ContentBlock.Text "Shared invariant system instructions."
                    ContentBlock.Text "Role-projected schema view."
                ]
                Messages = [ Message.userText "Evaluate the input." ]
                Tools = [
                    {
                        Name = "emit_verdict"
                        Description = "Emit structured verdict."
                        InputSchema = schemaDoc
                        Strict = Some true
                    }
                ]
                Options = opts
            }

            roundTrip
                expect
                "CallRequest with role-projected cache hints"
                Codec.encodeCallRequest
                Codec.decodeCallRequest
                req

            let grammarOpts =
                CallOptions.empty
                |> CallOptions.withResponseSchema (OutputConstraint.Grammar("lark", "start: WORD+"))

            roundTrip
                expect
                "CallOptions with grammar constraint"
                Codec.encodeCallOptions
                Codec.decodeCallOptions
                grammarOpts)

    case "closed StreamEvent round-trips all seven cases and rejects unknown event tags" (fun expect ->
        let events = [
            StreamEvent.ThinkingDelta(0, "Reasoning step.", Some "sig_01")
            StreamEvent.TextDelta(1, "Hello")
            StreamEvent.ToolUseStart(2, "call_1", "lookup")
            StreamEvent.ToolInputDelta(2, "{\"q\":\"test\"}")
            StreamEvent.UsageDelta(Usage.create 50 12)
            StreamEvent.MessageStop StopReason.ToolUse
            StreamEvent.StreamError(ProviderError.TransientNetwork "socket closed")
        ]

        for ev in events do
            roundTrip expect "StreamEvent case" Codec.encodeStreamEvent Codec.decodeStreamEvent ev

        let bogus = "{\"$type\":\"unrecognised_stream_event\",\"index\":0}"

        match Codec.readJsonWith Codec.decodeStreamEvent bogus with
        | Error err -> equal expect "closed StreamEvent rejects unknown tag" DecodeCode.UnknownTag err.Code
        | Ok unexpected -> expect (sprintf "expected UnknownTag failure, got %A" unexpected) false)

    case "Embeddings request, response, and EmbeddingVersion fingerprint round-trip" (fun expect ->
        let ver = {
            ProviderId = "openai"
            ModelId = "text-embedding-3-large"
            Dimensions = 3072
        }

        let fp = EmbeddingVersion.fingerprint ver
        equal expect "canonical embedding fingerprint" "openai:text-embedding-3-large:dim=3072" fp
        equal expect "fingerprint parses back" (Some ver) (EmbeddingVersion.tryParseFingerprint fp)

        equal
            expect
            "malformed fingerprint rejected"
            Option.None
            (EmbeddingVersion.tryParseFingerprint "openai:no-dim")

        let req: EmbeddingRequest = {
            Model = "text-embedding-3-large"
            Inputs = [ "first document"; "second document" ]
            Dimensions = Some 4
        }

        roundTrip expect "EmbeddingRequest" Codec.encodeEmbeddingRequest Codec.decodeEmbeddingRequest req

        let resp: EmbeddingResponse = {
            Version = { ver with Dimensions = 4 }
            Vectors = [
                {
                    Index = 0
                    Values = [| 0.25f; -0.5f; 0.75f; 0.0f |]
                }
                {
                    Index = 1
                    Values = [| -0.125f; 0.5f; -0.25f; 1.0f |]
                }
            ]
            Usage = Some(Usage.create 8 0)
        }

        roundTrip expect "EmbeddingResponse" Codec.encodeEmbeddingResponse Codec.decodeEmbeddingResponse resp)
]
