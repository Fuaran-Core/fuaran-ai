// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

/// Host-neutral verification of `spec/idl.json` and the two-layer `corpus/` (golden vectors + vendor captures)
/// executed identically on .NET and Fable/Node.
module Fuaran.AI.Tests.CorpusTests

open Fuaran.Core
open Fuaran.Core.Idl
open Fuaran.AI
open Fuaran.AI.Client
open Fuaran.AI.Tests.Check

type private GoldenEntry = {
    Id: string
    Kind: string
    File: string
}

type private CaptureEntry = {
    Id: string
    Vendor: string
    Surface: string
    Kind: string
    File: string
}

let private decodeGoldenEntry: JDocDecoder<GoldenEntry> =
    JDocDecoder.field "id" JDocDecoder.str
    |> JDocDecoder.bind (fun id ->
        JDocDecoder.field "kind" JDocDecoder.str
        |> JDocDecoder.bind (fun kind ->
            JDocDecoder.field "file" JDocDecoder.str
            |> JDocDecoder.map (fun file -> { Id = id; Kind = kind; File = file })))

let private decodeCaptureEntry: JDocDecoder<CaptureEntry> =
    JDocDecoder.field "id" JDocDecoder.str
    |> JDocDecoder.bind (fun id ->
        JDocDecoder.field "vendor" JDocDecoder.str
        |> JDocDecoder.bind (fun vendor ->
            JDocDecoder.field "surface" JDocDecoder.str
            |> JDocDecoder.bind (fun surface ->
                JDocDecoder.field "kind" JDocDecoder.str
                |> JDocDecoder.bind (fun kind ->
                    JDocDecoder.field "file" JDocDecoder.str
                    |> JDocDecoder.map (fun file -> {
                        Id = id
                        Vendor = vendor
                        Surface = surface
                        Kind = kind
                        File = file
                    })))))

let private decodeManifest: JDocDecoder<int * GoldenEntry list * CaptureEntry list> =
    JDocDecoder.field "version" JDocDecoder.int
    |> JDocDecoder.bind (fun ver ->
        JDocDecoder.field "golden" (JDocDecoder.list decodeGoldenEntry)
        |> JDocDecoder.bind (fun golden ->
            JDocDecoder.field "captures" (JDocDecoder.list decodeCaptureEntry)
            |> JDocDecoder.map (fun captures -> ver, golden, captures)))

let private normalizeLf (text: string) : string = text.Replace("\r\n", "\n")

let private verifyGoldenRoundTrip
    (expect: string -> bool -> unit)
    (id: string)
    (encode: 'T -> JDoc)
    (decode: JDocDecoder<'T>)
    (rawText: string)
    =
    let originalDoc = ok (id + " JDoc.read") (JDoc.read Codec.defaultLimits rawText)
    let compactOriginal = ok (id + " compact write") (JDoc.tryWrite originalDoc)
    let typedValue = ok (id + " typed decode") (decode originalDoc)
    let encodedDoc = encode typedValue
    let compactEncoded = ok (id + " encoded write") (JDoc.tryWrite encodedDoc)
    equal expect (id + " lossless JDoc round-trip") compactOriginal compactEncoded

    let redecoded =
        ok (id + " second decode") (Codec.readJsonWith decode compactEncoded)

    equal expect (id + " typed value stability") typedValue redecoded

/// Credential prefixes that must never appear in any committed vendor capture fixture.
let private liveSecretPrefixes = [ "sk-ant-"; "sk-proj-"; "sk-live-"; "AIzaSy"; "Bearer sk-"; "x-api-key: sk-" ]

let cases (host: RepoHost) : Case list = [
    case "ContractIdl passes Declare.check and matches committed spec/idl.json byte-for-byte" (fun expect ->
        let checkedIdl =
            match ContractIdl.check () with
            | Ok admitted -> admitted
            | Error faults ->
                let rendered = faults |> List.map VocabularyFault.describe |> String.concat "; "
                failwithf "ContractIdl.check failed: %s" rendered

        equal expect "ContractIdl declares ModelProvider contract" 1 checkedIdl.Idl.Contracts.Length
        expect "spec/idl.json exists" (host.Exists "spec/idl.json")

        let committedIdl = normalizeLf (host.ReadText "spec/idl.json")
        let expectedIdl = normalizeLf (ContractIdl.render ())
        equal expect "spec/idl.json matches ContractIdl.render ()" expectedIdl committedIdl

        let parsedFromDisk = ok "Artifact.parse spec/idl.json" (Artifact.parse committedIdl)

        equal
            expect
            "Artifact.render (Artifact.parse spec/idl.json) is idempotent"
            expectedIdl
            (normalizeLf (Artifact.render parsedFromDisk.Idl)))

    case "corpus/manifest.json golden vectors decode, re-encode, and preserve Unknown(JDoc) losslessly" (fun expect ->
        expect "corpus/manifest.json exists" (host.Exists "corpus/manifest.json")
        let manifestText = host.ReadText "corpus/manifest.json"

        let (ver, golden, _) =
            ok "decode corpus/manifest.json" (Codec.readJsonWith decodeManifest manifestText)

        equal expect "manifest version" 1 ver
        expect "at least 8 golden vectors" (golden.Length >= 8)

        for entry in golden do
            let relPath = "corpus/" + entry.File
            expect (sprintf "golden file %s exists" relPath) (host.Exists relPath)
            let rawText = host.ReadText relPath

            match entry.Kind with
            | "call_request" ->
                verifyGoldenRoundTrip expect entry.Id Codec.encodeCallRequest Codec.decodeCallRequest rawText
            | "call_response" ->
                verifyGoldenRoundTrip expect entry.Id Codec.encodeCallResponse Codec.decodeCallResponse rawText
            | "provider_error_list" ->
                verifyGoldenRoundTrip
                    expect
                    entry.Id
                    (fun xs -> DArr(xs |> List.map Codec.encodeProviderError))
                    (JDocDecoder.list Codec.decodeProviderError)
                    rawText
            | "stream_event_list" ->
                verifyGoldenRoundTrip
                    expect
                    entry.Id
                    (fun xs -> DArr(xs |> List.map Codec.encodeStreamEvent))
                    (JDocDecoder.list Codec.decodeStreamEvent)
                    rawText
            | "embedding_request" ->
                verifyGoldenRoundTrip expect entry.Id Codec.encodeEmbeddingRequest Codec.decodeEmbeddingRequest rawText
            | "embedding_response" ->
                verifyGoldenRoundTrip
                    expect
                    entry.Id
                    Codec.encodeEmbeddingResponse
                    Codec.decodeEmbeddingResponse
                    rawText
            | "model_capabilities_list" ->
                verifyGoldenRoundTrip
                    expect
                    entry.Id
                    (fun xs -> DArr(xs |> List.map Codec.encodeModelCapabilities))
                    (JDocDecoder.list Codec.decodeModelCapabilities)
                    rawText
            | other -> expect (sprintf "unrecognised golden vector kind '%s' on '%s'" other entry.Id) false)

    case
        "corpus/manifest.json vendor captures cover Anthropic, OpenAI Chat & Responses, and Gemini, are secret-scrubbed, and round-trip via JDoc"
        (fun expect ->
            let manifestText = host.ReadText "corpus/manifest.json"

            let (_, _, captures) =
                ok "decode corpus/manifest.json" (Codec.readJsonWith decodeManifest manifestText)

            expect "at least 8 vendor capture fixtures" (captures.Length >= 8)

            let surfaces = captures |> List.map _.Surface |> Set.ofList

            for requiredSurface in
                [
                    "anthropic_messages"
                    "openai_chat_completions"
                    "openai_responses"
                    "gemini_generate_content"
                ] do
                expect
                    (sprintf "vendor captures cover surface '%s'" requiredSurface)
                    (Set.contains requiredSurface surfaces)

            for entry in captures do
                let relPath = "corpus/" + entry.File
                expect (sprintf "capture file %s exists" relPath) (host.Exists relPath)
                let rawText = host.ReadText relPath

                for prefix in liveSecretPrefixes do
                    expect
                        (sprintf "capture '%s' contains no live secret prefix '%s'" entry.Id prefix)
                        (not (rawText.Contains prefix))

                let doc = ok (entry.Id + " JDoc.read") (JDoc.read Codec.defaultLimits rawText)
                let written = ok (entry.Id + " JDoc.tryWrite") (JDoc.tryWrite doc)

                let reread =
                    ok (entry.Id + " JDoc.read round-trip") (JDoc.read Codec.defaultLimits written)

                equal expect (entry.Id + " lossless JDoc capture round-trip") doc reread

                if entry.Kind = "vendor_sse" then
                    let frames =
                        ok (entry.Id + " decode EventFrame list") ((JDocDecoder.list Codec.decodeEventFrame) doc)

                    expect (sprintf "SSE capture '%s' has frames" entry.Id) (not frames.IsEmpty)

                    for frame in frames do
                        if frame.Data <> "[DONE]" then
                            let frameDoc =
                                ok (entry.Id + " SSE frame data JSON") (JDoc.read Codec.defaultLimits frame.Data)

                            let frameWritten = ok (entry.Id + " SSE frame write") (JDoc.tryWrite frameDoc)

                            let frameReread =
                                ok (entry.Id + " SSE frame reread") (JDoc.read Codec.defaultLimits frameWritten)

                            equal expect (entry.Id + " SSE frame payload JDoc stability") frameDoc frameReread

                match entry.Kind, entry.Surface with
                | "vendor_response", "anthropic_messages" ->
                    let resp = ok (entry.Id + " Anthropic.readResponse") (Anthropic.readResponse doc)
                    expect (entry.Id + " non-empty Anthropic blocks") (not resp.Content.IsEmpty)
                | "vendor_response", "openai_chat_completions" ->
                    let resp = ok (entry.Id + " OpenAIChat.readResponse") (OpenAIChat.readResponse doc)
                    expect (entry.Id + " non-empty OpenAI Chat blocks") (not resp.Content.IsEmpty)
                | "vendor_response", "openai_responses" ->
                    let resp =
                        ok (entry.Id + " OpenAIResponses.readResponse") (OpenAIResponses.readResponse doc)

                    expect (entry.Id + " non-empty OpenAI Responses blocks") (not resp.Content.IsEmpty)
                | "vendor_response", "gemini_generate_content" ->
                    let resp = ok (entry.Id + " Gemini.readResponse") (Gemini.readResponse doc)
                    expect (entry.Id + " non-empty Gemini blocks") (not resp.Content.IsEmpty)
                | "vendor_sse", "anthropic_messages" ->
                    let frames =
                        ok (entry.Id + " frames") ((JDocDecoder.list Codec.decodeEventFrame) doc)

                    let finalState, events =
                        ((Anthropic.initialStreamState, []), frames)
                        ||> List.fold (fun (st, acc) f ->
                            let st2, evs = Anthropic.stepStream st f
                            st2, acc @ evs)

                    let resp =
                        StreamAccumulator.fold StreamAccumulator.initial events
                        |> StreamAccumulator.toResponse (Anthropic.streamModel finalState) None
                        |> ok (entry.Id + " Anthropic stream assembly")

                    expect (entry.Id + " assembled Anthropic stream blocks") (not resp.Content.IsEmpty)
                | "vendor_sse", "openai_chat_completions" ->
                    let frames =
                        ok (entry.Id + " frames") ((JDocDecoder.list Codec.decodeEventFrame) doc)

                    let finalState, events =
                        ((OpenAIChat.initialStreamState, []), frames)
                        ||> List.fold (fun (st, acc) f ->
                            let st2, evs = OpenAIChat.stepStream st f
                            st2, acc @ evs)

                    let resp =
                        StreamAccumulator.fold StreamAccumulator.initial events
                        |> StreamAccumulator.toResponse (OpenAIChat.streamModel finalState) None
                        |> ok (entry.Id + " OpenAI Chat stream assembly")

                    expect (entry.Id + " assembled OpenAI Chat stream blocks") (not resp.Content.IsEmpty)
                | "vendor_sse", "openai_responses" ->
                    let frames =
                        ok (entry.Id + " frames") ((JDocDecoder.list Codec.decodeEventFrame) doc)

                    let finalState, events =
                        ((OpenAIResponses.initialStreamState, []), frames)
                        ||> List.fold (fun (st, acc) f ->
                            let st2, evs = OpenAIResponses.stepStream st f
                            st2, acc @ evs)

                    let resp =
                        StreamAccumulator.fold StreamAccumulator.initial events
                        |> StreamAccumulator.toResponse (OpenAIResponses.streamModel finalState) None
                        |> ok (entry.Id + " OpenAI Responses stream assembly")

                    expect (entry.Id + " assembled OpenAI Responses stream blocks") (not resp.Content.IsEmpty)
                | "vendor_sse", "gemini_generate_content" ->
                    let frames =
                        ok (entry.Id + " frames") ((JDocDecoder.list Codec.decodeEventFrame) doc)

                    let finalState, events =
                        ((Gemini.initialStreamState, []), frames)
                        ||> List.fold (fun (st, acc) f ->
                            let st2, evs = Gemini.stepStream st f
                            st2, acc @ evs)

                    let resp =
                        StreamAccumulator.fold StreamAccumulator.initial events
                        |> StreamAccumulator.toResponse (Gemini.streamModel finalState) None
                        |> ok (entry.Id + " Gemini stream assembly")

                    expect (entry.Id + " assembled Gemini stream blocks") (not resp.Content.IsEmpty)
                | "vendor_error", _ ->
                    let status =
                        ok (entry.Id + " status") (JDocDecoder.field "status" JDocDecoder.int doc)

                    let headersDoc =
                        ok (entry.Id + " headers") (JDocDecoder.field "headers" JDocDecoder.json doc)

                    let headers =
                        match headersDoc with
                        | DObj pairs ->
                            pairs
                            |> List.choose (fun (k, v) ->
                                match v with
                                | DStr s -> Some(k, s)
                                | _ -> None)
                        | _ -> []

                    let bodyDoc =
                        ok (entry.Id + " body") (JDocDecoder.field "body" JDocDecoder.json doc)

                    let bodyJson = ok (entry.Id + " body write") (JDoc.tryWrite bodyDoc)
                    let classified = ErrorClassifier.classifyResponse status headers bodyJson
                    expect (entry.Id + " vendor error capture is retryable") (ProviderError.isRetryable classified)

                    expect
                        (entry.Id + " vendor error capture preserves RetryAfter")
                        (ProviderError.retryAfter classified).IsSome
                | "vendor_embedding_response", "openai_embeddings" ->
                    let emb =
                        ok
                            (entry.Id + " OpenAIChat.readEmbeddingResponse")
                            (OpenAIChat.readEmbeddingResponse "openai" "text-embedding-3-small" doc)

                    expect (entry.Id + " non-empty OpenAI embedding vectors") (not emb.Vectors.IsEmpty)
                | "vendor_embedding_response", "gemini_embeddings" ->
                    let emb =
                        ok
                            (entry.Id + " Gemini.readEmbeddingResponse")
                            (Gemini.readEmbeddingResponse "gemini-embedding-001" doc)

                    expect (entry.Id + " non-empty Gemini embedding vectors") (not emb.Vectors.IsEmpty)
                | "vendor_request", "anthropic_messages" ->
                    let decoded = ok (entry.Id + " Anthropic.readRequest") (Anthropic.readRequest doc)

                    let reEncoded =
                        ok (entry.Id + " Anthropic.buildRequest") (Anthropic.buildRequest decoded)

                    let reWritten =
                        ok (entry.Id + " Anthropic re-encode write") (JDoc.tryWrite reEncoded)

                    equal expect (entry.Id + " Anthropic wire request round-trip") written reWritten

                    let decodedAgain =
                        ok (entry.Id + " Anthropic.readRequest second pass") (Anthropic.readRequest reEncoded)

                    equal expect (entry.Id + " Anthropic CallRequest stability") decoded decodedAgain
                | "vendor_request", "openai_chat_completions" ->
                    let decoded = ok (entry.Id + " OpenAIChat.readRequest") (OpenAIChat.readRequest doc)

                    let reEncoded =
                        ok (entry.Id + " OpenAIChat.buildRequest") (OpenAIChat.buildRequest decoded)

                    let reWritten =
                        ok (entry.Id + " OpenAIChat re-encode write") (JDoc.tryWrite reEncoded)

                    equal expect (entry.Id + " OpenAIChat wire request round-trip") written reWritten

                    let decodedAgain =
                        ok (entry.Id + " OpenAIChat.readRequest second pass") (OpenAIChat.readRequest reEncoded)

                    equal expect (entry.Id + " OpenAIChat CallRequest stability") decoded decodedAgain
                | "vendor_request", "openai_responses" ->
                    let decoded =
                        ok (entry.Id + " OpenAIResponses.readRequest") (OpenAIResponses.readRequest doc)

                    let reEncoded =
                        ok (entry.Id + " OpenAIResponses.buildRequest") (OpenAIResponses.buildRequest decoded)

                    let reWritten =
                        ok (entry.Id + " OpenAIResponses re-encode write") (JDoc.tryWrite reEncoded)

                    equal expect (entry.Id + " OpenAIResponses wire request round-trip") written reWritten

                    let decodedAgain =
                        ok
                            (entry.Id + " OpenAIResponses.readRequest second pass")
                            (OpenAIResponses.readRequest reEncoded)

                    equal expect (entry.Id + " OpenAIResponses CallRequest stability") decoded decodedAgain
                | "vendor_request", "gemini_generate_content" ->
                    let decoded =
                        ok (entry.Id + " Gemini.readRequestWith") (Gemini.readRequestWith (Some "gemini-2.5-pro") doc)

                    let reEncoded =
                        ok
                            (entry.Id + " Gemini.buildRequestWith")
                            (Gemini.buildRequestWith (Some "gemini-2.5-pro") false decoded)

                    let reWritten = ok (entry.Id + " Gemini re-encode write") (JDoc.tryWrite reEncoded)
                    equal expect (entry.Id + " Gemini wire request round-trip") written reWritten

                    let decodedAgain =
                        ok
                            (entry.Id + " Gemini.readRequestWith second pass")
                            (Gemini.readRequestWith (Some "gemini-2.5-pro") reEncoded)

                    equal expect (entry.Id + " Gemini CallRequest stability") decoded decodedAgain
                | otherKind, otherSurface ->
                    expect
                        (sprintf "unhandled capture kind '%s' on surface '%s' (%s)" otherKind otherSurface entry.Id)
                        false)
]
