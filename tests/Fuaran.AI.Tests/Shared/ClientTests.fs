// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

/// Host-neutral tests for `Fuaran.AI.Client` over `Fuaran.Transport`: `Retry-After` preservation in `RetryDecision`,
/// multi-chunk UTF-8 SSE line framing, mid-stream failure semantics, and `CancellationToken` propagation.
/// Runs deterministically in zero wall-clock sleep time on both .NET and Fable/Node.
module Fuaran.AI.Tests.ClientTests

open System
open System.Text
open System.Threading
open Fuaran.Core
open Fuaran.AI
open Fuaran.AI.Client
open Fuaran.Transport
open Fuaran.AI.Tests.Check

/// Virtual clock and sleep recorder implementing `Fuaran.Transport.RetryHost` with zero real waiting.
type private VirtualRetryHarness = {
    Sleeps: ResizeArray<TimeSpan>
    CreateHost: CancellationToken -> RetryHost
}

let private makeVirtualRetryHarness (onSleep: (int -> TimeSpan -> unit) option) : VirtualRetryHarness =
    let sleeps = ResizeArray<TimeSpan>()
    let elapsedMs = ref 0L

    let createHost (token: CancellationToken) : RetryHost = {
        Clock = fun () -> TimeSpan.FromMilliseconds(float elapsedMs.Value)
        Sleep =
            fun span -> async {
                if token.IsCancellationRequested then
                    return false
                else
                    sleeps.Add span
                    let stepIndex = sleeps.Count
                    elapsedMs.Value <- elapsedMs.Value + int64 span.TotalMilliseconds

                    match onSleep with
                    | Some hook -> hook stepIndex span
                    | None -> ()

                    return not token.IsCancellationRequested
            }
        Jitter = fun () -> 0.5
        IsCancelled = fun () -> token.IsCancellationRequested
    }

    {
        Sleeps = sleeps
        CreateHost = createHost
    }

let private simpleRequest (prompt: string) : CallRequest = {
    System = [ ContentBlock.Text "Answer concisely." ]
    Messages = [ Message.userText prompt ]
    Tools = []
    Options = CallOptions.empty |> CallOptions.withMaxTokens 256
}

let cases (host: RepoHost) : Case list = [
    caseAsync
        "Regression (c): 429 and 529 Retry-After headers and vendor retryDelay bodies survive classification into Fuaran.Transport RetryDecision"
        (fun expect -> async {
            // 1. HTTP 429 with Retry-After: 12s overrides a 500ms/2s policy cap and succeeds on attempt 2.
            let rateLimitCapture =
                host.ReadText "corpus/captures/anthropic/rate-limit-429.error.json"

            let rateLimitDoc =
                ok "parse 429 capture" (JDoc.read Codec.defaultLimits rateLimitCapture)

            let rateLimitBody =
                ok
                    "429 body"
                    (JDocDecoder.field "body" JDocDecoder.json rateLimitDoc
                     |> Result.bind JDoc.tryWrite)

            let attempts1 = ref 0
            let harness1 = makeVirtualRetryHarness None

            let successBody =
                host.ReadText "corpus/captures/anthropic/messages-thinking-tool-use.response.json"

            let transport1 =
                HttpTransport.ofSend (fun req -> async {
                    attempts1.Value <- attempts1.Value + 1
                    equal expect "Anthropic request URL" "https://api.anthropic.com/v1/messages" req.Url

                    equal
                        expect
                        "Anthropic x-api-key header"
                        (Some "test-key-ephemeral")
                        (Headers.tryFind "x-api-key" req.Headers)

                    if attempts1.Value = 1 then
                        return {
                            StatusCode = 429
                            Headers = [ "retry-after", "12"; "request-id", "req_01ScrubbedRateLimit01" ]
                            Body = rateLimitBody
                        }
                    else
                        return {
                            StatusCode = 200
                            Headers = [ "content-type", "application/json" ]
                            Body = successBody
                        }
                })

            let policy1: RetryPolicy = {
                MaxAttempts = 3
                InitialBackoff = TimeSpan.FromMilliseconds 500.0
                MaxBackoff = TimeSpan.FromSeconds 2.0
                RateLimitFloor = None
            }

            let config1 =
                ClientConfig.create Anthropic.DefaultBaseUrl "claude-sonnet-4-6" (fun () -> Some "test-key-ephemeral")
                |> ClientConfig.withRetryPolicy policy1
                |> ClientConfig.withRetryHost harness1.CreateHost

            let client1 = ModelClient.anthropic transport1 config1
            let! res1 = client1.Complete(simpleRequest "Edinburgh weather?")
            let okResp1 = ok "429 retry eventual success" res1

            equal expect "total attempts after single 429" 2 attempts1.Value

            equal
                expect
                "Fuaran.Transport slept for exact 12s Retry-After (overriding 2s MaxBackoff)"
                [ TimeSpan.FromSeconds 12.0 ]
                (List.ofSeq harness1.Sleeps)

            equal
                expect
                "ModelOutcome records ConfiguredModel"
                (Some(ModelOverrideOutcome.ConfiguredModel "claude-sonnet-4-6"))
                okResp1.ModelOutcome

            // 2. HTTP 529 Anthropic Overloaded with Retry-After: 5s, then retry-after-ms: 7500, then Retry-After: 9s -> RetriesExhausted preserving 9000ms.
            let overloadedCapture =
                host.ReadText "corpus/captures/anthropic/overloaded-529.error.json"

            let overloadedDoc =
                ok "parse 529 capture" (JDoc.read Codec.defaultLimits overloadedCapture)

            let overloadedBody =
                ok
                    "529 body"
                    (JDocDecoder.field "body" JDocDecoder.json overloadedDoc
                     |> Result.bind JDoc.tryWrite)

            let attempts2 = ref 0
            let harness2 = makeVirtualRetryHarness None

            let transport2 =
                HttpTransport.ofSend (fun _ -> async {
                    attempts2.Value <- attempts2.Value + 1

                    let headers =
                        match attempts2.Value with
                        | 1 -> [ "Retry-After", "5" ]
                        | 2 -> [ "retry-after-ms", "7500" ]
                        | _ -> [ "Retry-After", "9" ]

                    return {
                        StatusCode = 529
                        Headers = headers
                        Body = overloadedBody
                    }
                })

            let client2 =
                ModelClient.anthropic transport2 (config1 |> ClientConfig.withRetryHost harness2.CreateHost)

            let! res2 = client2.Complete(simpleRequest "Test 529 exhaustion")

            equal expect "529 exhausted 3 attempts" 3 attempts2.Value

            equal
                expect
                "529 recorded sleeps match 5s and 7.5s Retry-After headers"
                [ TimeSpan.FromSeconds 5.0; TimeSpan.FromMilliseconds 7500.0 ]
                (List.ofSeq harness2.Sleeps)

            match res2 with
            | Error(ProviderError.RetriesExhausted(3, ProviderError.TransientServer(529, Some ra, msg)) as fullErr) ->
                equal expect "terminal 529 RetryAfter preserved" 9000L ra.DelayMs

                equal
                    expect
                    "ProviderError.retryAfter unwraps RetriesExhausted"
                    (Some { DelayMs = 9000L })
                    (ProviderError.retryAfter fullErr)

                expect "529 error message preserved" (msg.Contains "overloaded")
            | other -> failwithf "Expected RetriesExhausted(3, TransientServer(529, ...)), got %A" other

            // 3. Gemini JSON body RetryInfo.retryDelay = "4.5s" when no Retry-After header is present.
            let gemini429Body =
                """{"error":{"code":429,"message":"Resource has been exhausted.","status":"RESOURCE_EXHAUSTED","details":[{"@type":"type.googleapis.com/google.rpc.RetryInfo","retryDelay":"4.5s"}]}}"""

            let attempts3 = ref 0
            let harness3 = makeVirtualRetryHarness None

            let geminiOkBody =
                host.ReadText "corpus/captures/gemini/unknown-part-extension.response.json"

            let transport3 =
                HttpTransport.ofSend (fun _ -> async {
                    attempts3.Value <- attempts3.Value + 1

                    if attempts3.Value = 1 then
                        return {
                            StatusCode = 429
                            Headers = []
                            Body = gemini429Body
                        }
                    else
                        return {
                            StatusCode = 200
                            Headers = []
                            Body = geminiOkBody
                        }
                })

            let geminiClient =
                ModelClient.gemini
                    transport3
                    (ClientConfig.create Gemini.DefaultBaseUrl "gemini-2.5-flash" (fun () -> Some "gem-test-key")
                     |> ClientConfig.withRetryPolicy policy1
                     |> ClientConfig.withRetryHost harness3.CreateHost)

            let! res3 = geminiClient.Complete(simpleRequest "Compute 6 * 7")
            let _ = ok "Gemini 429 retryDelay recovery" res3

            equal
                expect
                "Gemini JSON retryDelay 4.5s honoured by Fuaran.Transport"
                [ TimeSpan.FromMilliseconds 4500.0 ]
                (List.ofSeq harness3.Sleeps)
        })

    caseAsync
        "Non-retryable HTTP statuses (400, 401, 403, 404, 413, invalid_json_schema) stop immediately while 408 retries"
        (fun expect -> async {
            let checkSingleAttemptStatus (status: int) (body: string) (checkErr: ProviderError -> bool) = async {
                let count = ref 0
                let harness = makeVirtualRetryHarness None

                let transport =
                    HttpTransport.ofSend (fun _ -> async {
                        count.Value <- count.Value + 1

                        return {
                            StatusCode = status
                            Headers = []
                            Body = body
                        }
                    })

                let client =
                    ModelClient.openAIChat
                        transport
                        (ClientConfig.create OpenAIChat.DefaultBaseUrl "gpt-4o" (fun () -> Some "oa-test-key")
                         |> ClientConfig.withRetryHost harness.CreateHost)

                let! outcome = client.Complete(simpleRequest "probe")
                equal expect (sprintf "HTTP %d makes exactly 1 attempt" status) 1 count.Value
                equal expect (sprintf "HTTP %d sleeps 0 times" status) 0 harness.Sleeps.Count

                match outcome with
                | Error err -> expect (sprintf "HTTP %d maps to expected ProviderError (%A)" status err) (checkErr err)
                | Ok _ -> expect (sprintf "HTTP %d must not succeed" status) false
            }

            do!
                checkSingleAttemptStatus
                    401
                    """{"error":{"message":"Invalid API key","type":"invalid_request_error"}}"""
                    (function
                     | ProviderError.Authentication(Some 401, _) -> true
                     | _ -> false)

            do!
                checkSingleAttemptStatus
                    403
                    """{"error":{"message":"Forbidden model","type":"permission_error"}}"""
                    (function
                     | ProviderError.Authentication(Some 403, _) -> true
                     | _ -> false)

            do!
                checkSingleAttemptStatus 404 """{"error":{"message":"Model not found"}}""" (function
                    | ProviderError.PermanentClient(404, _) -> true
                    | _ -> false)

            do!
                checkSingleAttemptStatus
                    413
                    """{"error":{"message":"Request payload exceeds context window"}}"""
                    (function
                     | ProviderError.PermanentClient(413, _) -> true
                     | _ -> false)

            do!
                checkSingleAttemptStatus
                    400
                    """{"error":{"message":"Invalid schema: patternProperties","code":"invalid_json_schema"}}"""
                    (function
                     | ProviderError.SchemaUnsupported("json_schema", _) -> true
                     | _ -> false)

            // HTTP 408 Request Timeout IS retryable.
            let timeoutAttempts = ref 0
            let timeoutHarness = makeVirtualRetryHarness None

            let chatOkBody =
                host.ReadText "corpus/captures/openai-chat/chat-tool-calls-cached.response.json"

            let timeoutTransport =
                HttpTransport.ofSend (fun _ -> async {
                    timeoutAttempts.Value <- timeoutAttempts.Value + 1

                    if timeoutAttempts.Value = 1 then
                        return {
                            StatusCode = 408
                            Headers = [ "Retry-After", "3" ]
                            Body = """{"error":{"message":"Upstream request timeout"}}"""
                        }
                    else
                        return {
                            StatusCode = 200
                            Headers = []
                            Body = chatOkBody
                        }
                })

            let timeoutClient =
                ModelClient.openAIChat
                    timeoutTransport
                    (ClientConfig.create OpenAIChat.DefaultBaseUrl "gpt-4o" (fun () -> Some "oa-test-key")
                     |> ClientConfig.withRetryHost timeoutHarness.CreateHost)

            let! timeoutRes = timeoutClient.Complete(simpleRequest "retry 408")
            let _ = ok "408 retries and succeeds" timeoutRes
            equal expect "408 retried to attempt 2" 2 timeoutAttempts.Value
            equal expect "408 honoured 3s Retry-After" [ TimeSpan.FromSeconds 3.0 ] (List.ofSeq timeoutHarness.Sleeps)
        })

    caseAsync
        "Multi-chunk SSE framing reassembles 1-byte-at-a-time split multi-byte UTF-8 streams identically across ByteStream and TextStream"
        (fun expect -> async {
            let unicodeText = "Température à Édimbourg — 14°C 🌤️"

            let rawSseStream =
                ": keepalive heartbeat\r\n"
                + "id: evt-1\r\n"
                + "retry: 2500\r\n"
                + "event: response.created\r\n"
                + "data: {\"type\":\"response.created\",\"response\":{\"id\":\"resp_01\",\"status\":\"in_progress\",\"model\":\"o3-2025-04-16\",\"output\":[]}}\r\n\r\n"
                + "event: response.output_text.delta\r\n"
                + sprintf
                    "data: {\"type\":\"response.output_text.delta\",\"output_index\":0,\"delta\":\"%s\"}\r\n\r\n"
                    unicodeText
                + "event: response.completed\r\n"
                + "data: {\"type\":\"response.completed\",\"response\":{\"id\":\"resp_01\",\"status\":\"completed\",\"model\":\"o3-2025-04-16\",\"usage\":{\"input_tokens\":40,\"output_tokens\":12,\"total_tokens\":52}}}\n\n"

            // Prepend a 3-byte UTF-8 BOM and feed 1 byte per chunk over StreamTransportMode.ByteStream!
            let utf8Payload =
                Array.append [| 0xEFuy; 0xBBuy; 0xBFuy |] (Encoding.UTF8.GetBytes rawSseStream)

            let byteTransport =
                { new IHttpTransport with
                    member _.Send _ = failwith "Send not expected"
                    member _.Stream(_, _) = failwith "Text Stream not expected"
                    member _.SendBytes _ = failwith "SendBytes not expected"

                    member _.StreamBytes _ = async {
                        let cursor = ref 0

                        return {
                            HttpByteStream.StatusCode = 200
                            Headers = [ "content-type", "text/event-stream" ]
                            Next =
                                fun () -> async {
                                    if cursor.Value >= utf8Payload.Length then
                                        return None
                                    else
                                        let b = utf8Payload[cursor.Value]
                                        cursor.Value <- cursor.Value + 1
                                        return Some [| b |]
                                }
                            Abandon = fun () -> cursor.Value <- utf8Payload.Length
                        }
                    }
                }

            let byteEvents = ResizeArray<StreamEvent>()

            let byteClient =
                ModelClient.openAIResponses
                    byteTransport
                    (ClientConfig.create OpenAIResponses.DefaultBaseUrl "o3" (fun () -> Some "oa-test-key")
                     |> ClientConfig.withStreamMode StreamTransportMode.ByteStream)

            let reqWithOverride = {
                simpleRequest "Weather?" with
                    Options = CallOptions.empty |> CallOptions.withModel "o3-2025-04-16"
            }

            let! byteOutcome = byteClient.Stream(reqWithOverride, byteEvents.Add)
            let byteResp = ok "1-byte UTF-8 ByteStream" byteOutcome

            equal expect "reassembled multi-byte UTF-8 text block" [ ContentBlock.Text unicodeText ] byteResp.Content
            equal expect "ByteStream StopReason" StopReason.EndTurn byteResp.StopReason

            equal
                expect
                "ModelOutcome records OverrideHonoured"
                (Some(ModelOverrideOutcome.OverrideHonoured "o3-2025-04-16"))
                byteResp.ModelOutcome

            // Now stream the same SSE payload sliced at odd character boundaries (splitting \r\n) over TextStream.
            let textTransport =
                { new IHttpTransport with
                    member _.Send _ = failwith "Send not expected"
                    member _.SendBytes _ = failwith "SendBytes not expected"
                    member _.StreamBytes _ = failwith "StreamBytes not expected"

                    member _.Stream(_, onChunk) = async {
                        let step = 7
                        let mutable pos = 0

                        while pos < rawSseStream.Length do
                            let take = min step (rawSseStream.Length - pos)
                            onChunk (rawSseStream.Substring(pos, take))
                            pos <- pos + take

                        return {
                            StatusCode = 200
                            Headers = [ "content-type", "text/event-stream" ]
                            Body = ""
                        }
                    }
                }

            let textEvents = ResizeArray<StreamEvent>()

            let textClient =
                ModelClient.openAIResponses
                    textTransport
                    (ClientConfig.create OpenAIResponses.DefaultBaseUrl "o3" (fun () -> Some "oa-test-key"))

            let! textOutcome = textClient.Stream(reqWithOverride, textEvents.Add)
            let textResp = ok "odd-slice TextStream" textOutcome

            equal
                expect
                "ByteStream and TextStream emit identical StreamEvents"
                (List.ofSeq textEvents)
                (List.ofSeq byteEvents)

            equal expect "ByteStream and TextStream assemble identical CallResponse" textResp byteResp
        })

    caseAsync
        "Streaming retries pre-chunk 503 failures, never retries after delivering partial blocks, and propagates CancellationToken across sleep and stream"
        (fun expect -> async {
            // 1. Pre-chunk 503 retries and succeeds; mid-stream drop after chunk delivery returns StreamAborted without retrying.
            let preChunkAttempts = ref 0
            let harness = makeVirtualRetryHarness None
            let chatSseJson = host.ReadText "corpus/captures/openai-chat/chat-stream.sse.json"

            let chatFrames =
                ok "decode chat SSE" (Codec.readJsonWith (JDocDecoder.list Codec.decodeEventFrame) chatSseJson)

            let rawChatSse =
                (chatFrames
                 |> List.map (fun f -> sprintf "data: %s\n\n" f.Data)
                 |> String.concat "")

            let preChunkTransport =
                { new IHttpTransport with
                    member _.Send _ = failwith "unused"
                    member _.SendBytes _ = failwith "unused"
                    member _.StreamBytes _ = failwith "unused"

                    member _.Stream(_, onChunk) = async {
                        preChunkAttempts.Value <- preChunkAttempts.Value + 1

                        if preChunkAttempts.Value = 1 then
                            return {
                                StatusCode = 503
                                Headers = [ "Retry-After", "2" ]
                                Body = """{"error":{"message":"Service temporarily unavailable"}}"""
                            }
                        else
                            onChunk rawChatSse

                            return {
                                StatusCode = 200
                                Headers = []
                                Body = ""
                            }
                    }
                }

            let compatClient =
                ModelClient.openAICompatible
                    "openrouter"
                    preChunkTransport
                    (ClientConfig.create "https://openrouter.ai/api/v1" "gpt-4o" (fun () -> Some "compat-key")
                     |> ClientConfig.withRetryHost harness.CreateHost)

            equal
                expect
                "openAICompatible ProviderFamily"
                (ProviderFamily.OpenAICompatible "openrouter")
                compatClient.Provider

            let streamedEvents = ResizeArray<StreamEvent>()
            let! preChunkRes = compatClient.Stream(simpleRequest "Stream Edinburgh", streamedEvents.Add)
            let okStreamResp = ok "pre-chunk 503 recovery" preChunkRes
            equal expect "pre-chunk 503 retried once" 2 preChunkAttempts.Value
            equal expect "pre-chunk 503 slept 2s" [ TimeSpan.FromSeconds 2.0 ] (List.ofSeq harness.Sleeps)
            equal expect "assembled OpenAI Chat stream blocks (Text + ToolUse)" 2 okStreamResp.Content.Length

            // Mid-stream socket drop AFTER delivering partial text block MUST NOT retry and MUST carry partialBlocks.
            let midDropAttempts = ref 0

            let midDropTransport =
                { new IHttpTransport with
                    member _.Send _ = failwith "unused"
                    member _.SendBytes _ = failwith "unused"
                    member _.StreamBytes _ = failwith "unused"

                    member _.Stream(_, onChunk) = async {
                        midDropAttempts.Value <- midDropAttempts.Value + 1
                        onChunk "data: {\"choices\":[{\"index\":0,\"delta\":{\"content\":\"Partial prefix\"}}]}\n\n"
                        return raise (InvalidOperationException "Simulated mid-stream socket reset")
                    }
                }

            let midDropClient =
                ModelClient.openAIChat
                    midDropTransport
                    (ClientConfig.create OpenAIChat.DefaultBaseUrl "gpt-4o" (fun () -> Some "oa-key")
                     |> ClientConfig.withRetryHost (makeVirtualRetryHarness None).CreateHost)

            let! midDropRes = midDropClient.Stream(simpleRequest "Will drop", ignore)

            equal
                expect
                "mid-stream drop after chunk delivery makes 1 attempt (never replayed)"
                1
                midDropAttempts.Value

            match midDropRes with
            | Error(ProviderError.StreamAborted(partialBlocks, detail)) ->
                equal
                    expect
                    "StreamAborted carries emitted partial block"
                    [ ContentBlock.Text "Partial prefix" ]
                    partialBlocks

                expect "StreamAborted detail mentions socket reset" (detail.Contains "socket reset")
            | other -> failwithf "Expected StreamAborted with partial blocks, got %A" other

            // 2. CancellationToken: cancelling mid-Retry-After sleep stops immediately without making attempt 2.
            use ctsSleep = new CancellationTokenSource()
            let cancelSleepAttempts = ref 0
            let cancelHarness = makeVirtualRetryHarness (Some(fun _ _ -> ctsSleep.Cancel()))

            let cancelSleepTransport =
                HttpTransport.ofSend (fun _ -> async {
                    cancelSleepAttempts.Value <- cancelSleepAttempts.Value + 1

                    return {
                        StatusCode = 429
                        Headers = [ "Retry-After", "10" ]
                        Body = "{}"
                    }
                })

            let cancelSleepClient =
                ModelClient.anthropic
                    cancelSleepTransport
                    (ClientConfig.create Anthropic.DefaultBaseUrl "claude-sonnet-4-6" (fun () -> Some "k")
                     |> ClientConfig.withRetryHost cancelHarness.CreateHost)

            let! cancelSleepRes = cancelSleepClient.Complete(simpleRequest "Cancel in sleep", ctsSleep.Token)
            equal expect "cancelled mid-sleep made only 1 attempt" 1 cancelSleepAttempts.Value

            match cancelSleepRes with
            | Error(ProviderError.TransientNetwork msg) ->
                expect "cancellation error mentions cancelled" (msg.ToLowerInvariant().Contains "cancel")
            | other -> failwithf "Expected TransientNetwork cancellation error, got %A" other

            // 3. CancellationToken: cancelling mid-ByteStream invokes HttpByteStream.Abandon() and returns StreamAborted.
            use ctsByte = new CancellationTokenSource()
            let abandoned = ref false
            let chunkCount = ref 0

            let firstFrameBytes =
                Encoding.UTF8.GetBytes(
                    "data: {\"choices\":[{\"index\":0,\"delta\":{\"content\":\"Before cancel\"}}]}\n\n"
                )

            let cancelByteTransport =
                { new IHttpTransport with
                    member _.Send _ = failwith "unused"
                    member _.Stream(_, _) = failwith "unused"
                    member _.SendBytes _ = failwith "unused"

                    member _.StreamBytes _ = async {
                        return {
                            HttpByteStream.StatusCode = 200
                            Headers = []
                            Next =
                                fun () -> async {
                                    chunkCount.Value <- chunkCount.Value + 1

                                    if chunkCount.Value = 1 then
                                        return Some firstFrameBytes
                                    else
                                        return None
                                }
                            Abandon = fun () -> abandoned.Value <- true
                        }
                    }
                }

            let cancelByteClient =
                ModelClient.openAIChat
                    cancelByteTransport
                    (ClientConfig.create OpenAIChat.DefaultBaseUrl "gpt-4o" (fun () -> Some "k")
                     |> ClientConfig.withStreamMode StreamTransportMode.ByteStream)

            let! cancelByteRes =
                cancelByteClient.Stream(simpleRequest "Cancel mid-stream", (fun _ -> ctsByte.Cancel()), ctsByte.Token)

            expect "cancelling mid-ByteStream invoked HttpByteStream.Abandon" abandoned.Value

            match cancelByteRes with
            | Error(ProviderError.StreamAborted(partial, _)) ->
                equal
                    expect
                    "mid-ByteStream cancel preserves partial block"
                    [ ContentBlock.Text "Before cancel" ]
                    partial
            | other -> failwithf "Expected StreamAborted on mid-ByteStream cancel, got %A" other
        })

    caseAsync
        "Unified IEmbeddingsClient executes OpenAI and Gemini batch embeddings and fails closed on missing credentials"
        (fun expect -> async {
            let noKeyClient =
                EmbeddingsClient.openAI
                    (HttpTransport.ofSend (fun _ -> failwith "must not send without key"))
                    (ClientConfig.create OpenAIChat.DefaultBaseUrl "text-embedding-3-small" (fun () -> None))

            let! noKeyRes =
                noKeyClient.Embed {
                    Model = "text-embedding-3-small"
                    Inputs = [ "hello" ]
                    Dimensions = Some 4
                }

            match noKeyRes with
            | Error(ProviderError.Configuration _) -> ()
            | other -> failwithf "Expected Configuration error when API key missing, got %A" other

            let oaEmbBody =
                host.ReadText "corpus/captures/openai-embeddings/embeddings-batch.response.json"

            let oaTransport =
                HttpTransport.ofSend (fun req -> async {
                    equal expect "OpenAI embeddings URL" "https://api.openai.com/v1/embeddings" req.Url

                    return {
                        StatusCode = 200
                        Headers = []
                        Body = oaEmbBody
                    }
                })

            let oaClient =
                EmbeddingsClient.openAI
                    oaTransport
                    (ClientConfig.create OpenAIChat.DefaultBaseUrl "text-embedding-3-small" (fun () -> Some "oa-key"))

            let! oaRes =
                oaClient.Embed {
                    Model = ""
                    Inputs = [ "alpha"; "beta" ]
                    Dimensions = Some 4
                }

            let oaEmb = ok "EmbeddingsClient.openAI" oaRes
            equal expect "OpenAI embeddings count" 2 oaEmb.Vectors.Length
            equal expect "OpenAI embeddings dimensions" 4 oaEmb.Version.Dimensions

            let gemEmbBody =
                host.ReadText "corpus/captures/gemini/batch-embed-contents.response.json"

            let gemTransport =
                HttpTransport.ofSend (fun req -> async {
                    equal
                        expect
                        "Gemini batchEmbedContents URL"
                        "https://generativelanguage.googleapis.com/v1beta/models/gemini-embedding-001:batchEmbedContents"
                        req.Url

                    return {
                        StatusCode = 200
                        Headers = []
                        Body = gemEmbBody
                    }
                })

            let gemClient =
                EmbeddingsClient.gemini
                    gemTransport
                    (ClientConfig.create Gemini.DefaultBaseUrl "gemini-embedding-001" (fun () -> Some "gem-key"))

            let! gemRes =
                gemClient.Embed {
                    Model = "gemini-embedding-001"
                    Inputs = [ "alpha"; "beta" ]
                    Dimensions = Some 3
                }

            let gemEmb = ok "EmbeddingsClient.gemini" gemRes
            equal expect "Gemini embeddings count" 2 gemEmb.Vectors.Length
            equal expect "Gemini embeddings dimensions" 3 gemEmb.Version.Dimensions
        })
]
