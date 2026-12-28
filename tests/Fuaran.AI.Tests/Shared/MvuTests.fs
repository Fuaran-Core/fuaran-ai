// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

/// End-to-end `Fuaran.AI.MVU` tests driving real `Fuaran.MVU.Runtime` instances on both .NET and Fable/Node.
module Fuaran.AI.Tests.MvuTests

open System
open System.Threading
open Fuaran.Core
open Fuaran.AI
open Fuaran.AI.Client
open Fuaran.AI.MVU
open Fuaran.MVU
open Fuaran.AI.Tests.Check

type private TestPlacement =
    | LookupMetric of metric: string
    | MutateQuota of target: string * limit: int
    | RenderAnswer of title: string * summary: string

type private VerifiedPlacement = {
    Action: TestPlacement
    Digest: string
}

let private tryMember (name: string) (doc: JDoc) : JDoc option =
    match JDoc.tryMembers doc with
    | Some fields -> fields |> List.tryPick (fun (k, v) -> if k = name then Some v else None)
    | None -> None

let private tryStrMember (name: string) (doc: JDoc) : string option =
    match tryMember name doc with
    | Some(DStr s) -> Some s
    | _ -> None

let private tryIntMember (name: string) (doc: JDoc) : int option =
    match tryMember name doc with
    | Some(DNum raw) ->
        match Int32.TryParse raw with
        | true, n -> Some n
        | false, _ -> None
    | _ -> None

let private tryArrMember (name: string) (doc: JDoc) : JDoc list option =
    match tryMember name doc with
    | Some(DArr items) -> Some items
    | _ -> None

let private testAgent: AgentIdentity =
    AgentIdentity.create "claude-sonnet-4-5" "2026-01" "assistant-session-1"

let private testUser: Principal = Principal.User "user-alice"

let private emptySchema: JDoc =
    DObj [ "type", DStr "object"; "additionalProperties", DBool true ]

let private testTools: ToolDefinition list = [
    {
        Name = "lookupMetric"
        Description = "Read a named metric within the declared schema."
        InputSchema = emptySchema
        Strict = Some true
    }
    {
        Name = "mutateQuota"
        Description = "Update a bounded quota limit subject to policy approval."
        InputSchema = emptySchema
        Strict = Some true
    }
    {
        Name = "renderAnswer"
        Description = "Present a verified turn-ending summary block."
        InputSchema = emptySchema
        Strict = Some true
    }
    {
        Name = "extraLookup"
        Description = "Secondary read-only lookup tool."
        InputSchema = emptySchema
        Strict = Some true
    }
]

let private decodeTestTool (toolName: string) (input: JDoc) : Result<TestPlacement, string> =
    match toolName with
    | "lookupMetric"
    | "extraLookup" ->
        match tryStrMember "metric" input with
        | Some m when not (String.IsNullOrWhiteSpace m) -> Ok(LookupMetric m)
        | _ -> Error(sprintf "Schema decode refused for '%s': missing required string field 'metric'." toolName)
    | "mutateQuota" ->
        match tryStrMember "target" input, tryIntMember "limit" input with
        | Some target, Some limit when not (String.IsNullOrWhiteSpace target) -> Ok(MutateQuota(target, limit))
        | _ -> Error "Schema decode refused for 'mutateQuota': expected 'target' (string) and 'limit' (integer)."
    | "renderAnswer" ->
        match tryStrMember "title" input, tryStrMember "summary" input with
        | Some title, Some summary when not (String.IsNullOrWhiteSpace title) -> Ok(RenderAnswer(title, summary))
        | _ -> Error "Schema decode refused for 'renderAnswer': expected 'title' and 'summary' strings."
    | unknown -> Error(sprintf "Unknown tool '%s' is outside the declared schema." unknown)

let private verifyTestPlacement (placement: TestPlacement) : Result<VerifiedPlacement, string> =
    match placement with
    | LookupMetric metric ->
        Ok {
            Action = placement
            Digest = "sha256:lookup:" + metric
        }
    | MutateQuota(_, limit) when limit <= 0 || limit > 10_000 ->
        Error(sprintf "Pre-load verification refused quota limit %d outside [1, 10000]." limit)
    | MutateQuota(target, limit) ->
        Ok {
            Action = placement
            Digest = sprintf "sha256:mutate:%s:%d" target limit
        }
    | RenderAnswer(title, _) ->
        Ok {
            Action = placement
            Digest = "sha256:answer:" + title
        }

let private makeWitness
    (gatePrincipals: ResizeArray<Principal>)
    (gateOverride: (Principal -> string -> string -> VerifiedPlacement -> PlacementGateDecision) option)
    : PlacementWitness<TestPlacement, VerifiedPlacement> =
    let defaultGate principal _toolUseId _toolName (verified: VerifiedPlacement) =
        gatePrincipals.Add principal

        match verified.Action with
        | LookupMetric _ -> PlacementGateDecision.Allow
        | RenderAnswer _ -> PlacementGateDecision.Allow
        | MutateQuota("forbidden-zone", _) ->
            PlacementGateDecision.Deny "Agent ceiling forbids mutating forbidden-zone."
        | MutateQuota _ -> PlacementGateDecision.NeedsApproval verified.Digest

    let decideGate principal toolUseId toolName verified =
        match gateOverride with
        | Some custom ->
            gatePrincipals.Add principal
            custom principal toolUseId toolName verified
        | None -> defaultGate principal toolUseId toolName verified

    PlacementWitness.ofDisposition decodeTestTool verifyTestPlacement decideGate (fun verified ->
        match verified.Action with
        | LookupMetric metric -> ToolDisposition.ContinueLoop(sprintf "{\"metric\":\"%s\",\"status\":\"ok\"}" metric)
        | MutateQuota(target, limit) ->
            ToolDisposition.ContinueLoop(sprintf "{\"target\":\"%s\",\"appliedLimit\":%d}" target limit)
        | RenderAnswer(title, summary) -> ToolDisposition.TurnEndingAnswer(sprintf "%s: %s" title summary))

/// Boot a real `Fuaran.MVU.Runtime` hosting `PlacementLoop`, capturing every recorded `StepRecord` and report.
let private startPlacementRuntime
    (config: PlacementConfig)
    (witness: PlacementWitness<TestPlacement, VerifiedPlacement>)
    (mode: ModelCallMode)
    =
    let comp = PlacementLoop.createComponent witness
    let interp = PlacementLoop.createInterpreter config.Agent mode
    let records = ResizeArray<StepRecord<PlacementMsg>>()
    let reports = ResizeArray<Report<PlacementMsg, NoEffect, ModelCallSpec>>()
    let mutable now = 1_000L

    let host = {
        Host.create
            (fun () ->
                now <- now + 10L
                now)
            42UL
            ignore with
            Record = records.Add
            Report = reports.Add
    }

    let runtime = Runtime(comp, interp, host, config)
    runtime.Start()
    runtime, comp, records, reports

type private SuspendedCall = {
    Token: CancellationToken
    EmitEvent: StreamEvent -> unit
    Resolve: Result<CallResponse, ProviderError> -> unit
}

type private SwitchMsg =
    | StartCall of requestId: string * prompt: string
    | CancelCall
    | StreamMsg of ModelCallMessage

type private SwitchModel = {
    Run: ModelCallRun
    Chunks: (string * string) list
    CompletedIds: string list
}

let cases: Case list = [
    caseAsync
        "mid-stream cancellation via CancelTurn cancels CancellationToken immediately and blocks post-cancel events"
        (fun expect -> async {
            let suspended = ResizeArray<SuspendedCall>()

            let liveClient =
                { new IModelClient with
                    member _.Provider = ProviderFamily.Anthropic
                    member _.Surface = ApiSurface.AnthropicMessages
                    member _.DefaultModel = testAgent.Model

                    member _.Complete(_, ?cancellationToken) =
                        let _ = cancellationToken
                        failwith "Complete should not be called by streaming resource"

                    member _.Stream(_request, onEvent, ?cancellationToken) =
                        let ct = defaultArg cancellationToken CancellationToken.None

                        Async.FromContinuations(fun (cont, _econt, _ccont) ->
                            suspended.Add {
                                Token = ct
                                EmitEvent = onEvent
                                Resolve = cont
                            }

                            onEvent (StreamEvent.TextDelta(0, "First chunk ")))
                }

            let gatePrincipals = ResizeArray<Principal>()
            let witness = makeWitness gatePrincipals None
            let config = PlacementConfig.create testAgent testTools

            let runtime, _, _, _ =
                startPlacementRuntime config witness (ModelCallMode.Live liveClient)

            let dispatchRes =
                runtime.Dispatch(PlacementMsg.SubmitUserText "Stream report", testUser)

            expect "SubmitUserText accepted" (Result.isOk dispatchRes)
            equal expect "one live stream started" 1 suspended.Count

            let active = suspended[0]
            let expectedKey = ModelCallResource.resourceKey "req-1"
            expect "resource req-1 is running" (Map.containsKey expectedKey runtime.Running)
            expect "token is not cancelled while streaming" (not active.Token.IsCancellationRequested)
            equal expect "first delta reached model" "First chunk " runtime.Model.StreamingText

            let cancelRes = runtime.Dispatch(PlacementMsg.CancelTurn, testUser)
            expect "CancelTurn accepted" (Result.isOk cancelRes)
            expect "running resource map is now empty" runtime.Running.IsEmpty
            expect "CancellationToken cancelled immediately on diff" active.Token.IsCancellationRequested

            equal
                expect
                "phase is Settled Cancelled"
                (PlacementPhase.Settled PlacementOutcome.Cancelled)
                runtime.Model.Phase

            // Attempt post-cancel delta and terminal completion delivery; both must be dropped cleanly.
            active.EmitEvent(StreamEvent.TextDelta(0, "ghost post-cancel delta"))

            active.Resolve(
                Ok {
                    Model = Some testAgent.Model
                    Content = [ ContentBlock.Text "ghost completion" ]
                    StopReason = StopReason.EndTurn
                    Usage = Some(Usage.create 10 10)
                    ModelOutcome = None
                }
            )

            // Yield the F# Async trampoline so any queued FromContinuations callback drains before assertions.
            do! Async.Sleep 20

            equal expect "StreamingText stays cleared after post-cancel probes" "" runtime.Model.StreamingText

            equal
                expect
                "Messages contains only the user turn (no ghost assistant completion)"
                1
                runtime.Model.Messages.Length

            equal
                expect
                "phase remains Settled Cancelled"
                (PlacementPhase.Settled PlacementOutcome.Cancelled)
                runtime.Model.Phase
        })

    caseAsync
        "mid-stream subscription key replacement (req-1 -> req-2) cancels req-1 token and isolates req-2 stream"
        (fun expect -> async {
            let suspended = ResizeArray<string * SuspendedCall>()

            let liveClient =
                { new IModelClient with
                    member _.Provider = ProviderFamily.Anthropic
                    member _.Surface = ApiSurface.AnthropicMessages
                    member _.DefaultModel = testAgent.Model

                    member _.Complete(_, ?cancellationToken) =
                        let _ = cancellationToken
                        failwith "unused"

                    member _.Stream(request, onEvent, ?cancellationToken) =
                        let ct = defaultArg cancellationToken CancellationToken.None

                        let tag =
                            match request.Messages with
                            | { Content = [ ContentBlock.Text t ] } :: _ -> t
                            | _ -> "unknown"

                        Async.FromContinuations(fun (cont, _econt, _ccont) ->
                            suspended.Add(
                                tag,
                                {
                                    Token = ct
                                    EmitEvent = onEvent
                                    Resolve = cont
                                }
                            )

                            onEvent (StreamEvent.TextDelta(0, "open:" + tag)))
                }

            let init () : SwitchModel * Step<SwitchMsg, NoEffect> list =
                {
                    Run = ModelCallRun.idle
                    Chunks = []
                    CompletedIds = []
                },
                []

            let update (msg: SwitchMsg) (m: SwitchModel) : SwitchModel * Step<SwitchMsg, NoEffect> list =
                match msg with
                | StartCall(reqId, prompt) ->
                    let req: CallRequest = {
                        System = []
                        Messages = [ Message.userText prompt ]
                        Tools = []
                        Options = CallOptions.empty |> CallOptions.withModel testAgent.Model
                    }

                    {
                        m with
                            Run = ModelCallRun.start reqId req
                    },
                    []
                | CancelCall ->
                    {
                        m with
                            Run = ModelCallRun.cancel m.Run
                    },
                    []
                | StreamMsg(ModelCallMessage.Event(reqId, _, StreamEvent.TextDelta(_, delta))) ->
                    {
                        m with
                            Chunks = m.Chunks @ [ reqId, delta ]
                    },
                    []
                | StreamMsg(ModelCallMessage.Completed(reqId, _, _)) ->
                    {
                        m with
                            Run = ModelCallRun.finishIf reqId m.Run
                            CompletedIds = m.CompletedIds @ [ reqId ]
                    },
                    []
                | StreamMsg _ -> m, []

            let comp = Component.plain init update (fun m -> ModelCallRun.resources m.Run) id
            let kind = ModelCallResource.effectKindForAgent testAgent

            let interp =
                Interpreter.create
                    [ kind ]
                    (fun NoEffect -> {
                        Invocation = {
                            Kind = kind.Id
                            Args = None
                            Destination = Destination.Local
                        }
                        Perform = fun _ -> Performance.Signal ignore
                    })
                    (fun _key spec -> ModelCallResource.start testAgent (ModelCallMode.Live liveClient) StreamMsg spec)

            let host = Host.create (fun () -> 100L) 7UL ignore
            let runtime = Runtime(comp, interp, host, ())
            runtime.Start()

            runtime.Dispatch(StartCall("req-1", "alpha"), testUser) |> ignore
            equal expect "req-1 started" 1 suspended.Count
            let _, call1 = suspended[0]
            expect "req-1 token live" (not call1.Token.IsCancellationRequested)

            // Replace req-1 with req-2 directly in Resources; diff stops req-1 and starts req-2.
            runtime.Dispatch(StartCall("req-2", "beta"), testUser) |> ignore
            equal expect "req-2 started" 2 suspended.Count
            let _, call2 = suspended[1]
            expect "req-1 token cancelled on replacement diff" call1.Token.IsCancellationRequested
            expect "req-2 token live" (not call2.Token.IsCancellationRequested)

            // Post-cancel emissions from req-1 must be dropped while req-2 streams and completes cleanly.
            call1.EmitEvent(StreamEvent.TextDelta(0, "late-alpha"))

            call1.Resolve(
                Ok {
                    Model = Some testAgent.Model
                    Content = [ ContentBlock.Text "alpha-done" ]
                    StopReason = StopReason.EndTurn
                    Usage = None
                    ModelOutcome = None
                }
            )

            call2.EmitEvent(StreamEvent.TextDelta(0, "more:beta"))

            call2.Resolve(
                Ok {
                    Model = Some testAgent.Model
                    Content = [ ContentBlock.Text "beta-done" ]
                    StopReason = StopReason.EndTurn
                    Usage = None
                    ModelOutcome = None
                }
            )

            // Yield the F# Async trampoline until the enqueued FromContinuations completion drains on 2-vCPU CI runners.
            let mutable attempts = 0

            while not runtime.Running.IsEmpty && attempts < 100 do
                do! Async.Sleep 10
                attempts <- attempts + 1

            do! Async.Sleep 10

            equal
                expect
                "only pre-cancel req-1 chunk and live req-2 chunks delivered"
                [ "req-1", "open:alpha"; "req-2", "open:beta"; "req-2", "more:beta" ]
                runtime.Model.Chunks

            equal expect "only req-2 completed" [ "req-2" ] runtime.Model.CompletedIds
            expect "all resources idle after req-2 completes" runtime.Running.IsEmpty
        })

    case
        "deterministic transcript replay executes with zero network calls and reproduces identical final PlacementModel"
        (fun expect ->
            let call1Events: StreamEvent list = [
                StreamEvent.ToolUseStart(0, "tu-1", "lookupMetric")
                StreamEvent.ToolInputDelta(0, "{\"metric\":")
                StreamEvent.ToolInputDelta(0, "\"active_users\"}")
                StreamEvent.UsageDelta(Usage.create 40 15)
                StreamEvent.MessageStop StopReason.ToolUse
            ]

            let call2Events: StreamEvent list = [
                StreamEvent.TextDelta(0, "Active users check ")
                StreamEvent.TextDelta(0, "is healthy.")
                StreamEvent.UsageDelta(Usage.create 60 12)
                StreamEvent.MessageStop StopReason.EndTurn
            ]

            let mutable liveNetworkCalls = 0
            let recorded = System.Collections.Generic.Dictionary<string, StreamEvent list>()

            let liveClient =
                { new IModelClient with
                    member _.Provider = ProviderFamily.Anthropic
                    member _.Surface = ApiSurface.AnthropicMessages
                    member _.DefaultModel = testAgent.Model

                    member _.Complete(_, ?cancellationToken) =
                        let _ = cancellationToken
                        failwith "unused"

                    member _.Stream(request, onEvent, ?cancellationToken) =
                        let _ = cancellationToken
                        liveNetworkCalls <- liveNetworkCalls + 1
                        let callIndex = liveNetworkCalls
                        let reqId = sprintf "req-%d" callIndex
                        let evts = if callIndex = 1 then call1Events else call2Events
                        recorded[reqId] <- evts

                        let mutable acc = StreamAccumulator.initial

                        for e in evts do
                            acc <- StreamAccumulator.step acc e
                            onEvent e

                        let outcome = Some(ModelOverrideOutcome.OverrideHonoured testAgent.Model)

                        let resp =
                            ok "assemble live stream" (StreamAccumulator.toResponse request.Options.Model outcome acc)

                        async.Return(Ok resp)
                }

            let config = PlacementConfig.create testAgent testTools
            let liveGatePrincipals = ResizeArray<Principal>()
            let liveWitness = makeWitness liveGatePrincipals None

            let liveRuntime, _, _, _ =
                startPlacementRuntime config liveWitness (ModelCallMode.Live liveClient)

            liveRuntime.Dispatch(PlacementMsg.SubmitUserText "Check active users", testUser)
            |> ignore

            equal expect "live run performed 2 network calls" 2 liveNetworkCalls

            equal
                expect
                "live run settled Completed"
                (PlacementPhase.Settled PlacementOutcome.Completed)
                liveRuntime.Model.Phase

            // Now run deterministic transcript replay and prove transport call count = 0 and final Model is identical.
            let liveCallsBeforeReplay = liveNetworkCalls
            let mutable replayResolveCalls = 0

            let transcriptMap = recorded |> Seq.map (fun kv -> kv.Key, kv.Value) |> Map.ofSeq

            let replayMode =
                match ModelCallMode.ofTranscriptMap transcriptMap with
                | ModelCallMode.Replay resolve ->
                    ModelCallMode.Replay(fun reqId req ->
                        replayResolveCalls <- replayResolveCalls + 1
                        resolve reqId req)
                | ModelCallMode.Live _ -> failwith "ofTranscriptMap must return Replay"

            let replayGatePrincipals = ResizeArray<Principal>()
            let replayWitness = makeWitness replayGatePrincipals None

            let replayRuntime, replayComp, _, _ =
                startPlacementRuntime config replayWitness replayMode

            replayRuntime.Dispatch(PlacementMsg.SubmitUserText "Check active users", testUser)
            |> ignore

            let replayNetworkCalls = liveNetworkCalls - liveCallsBeforeReplay
            equal expect "zero network calls during transcript replay" 0 replayNetworkCalls
            equal expect "replay resolved 2 recorded transcripts locally" 2 replayResolveCalls
            equal expect "identical final PlacementModel between Live and Replay" liveRuntime.Model replayRuntime.Model
            equal expect "TotalTokens conserved (40+15+60+12 = 127)" 127 replayRuntime.Model.TotalTokens

            let logReplayed = Replay.run replayComp config replayRuntime.Log
            equal expect "Fuaran.MVU.Replay.run over runtime log matches final Model" replayRuntime.Model logReplayed)

    case "ModelCallMode.ofTranscriptMap fails closed with zero network calls when a requestId is absent" (fun expect ->
        let config = PlacementConfig.create testAgent testTools
        let witness = makeWitness (ResizeArray()) None

        let runtime, _, _, _ =
            startPlacementRuntime config witness (ModelCallMode.ofTranscriptMap Map.empty)

        runtime.Dispatch(PlacementMsg.SubmitUserText "Unrecorded prompt", testUser)
        |> ignore

        match runtime.Model.Phase with
        | PlacementPhase.Settled(PlacementOutcome.Failed(ProviderError.Configuration msg)) ->
            expect "error message names missing req-1" (msg.Contains "req-1")
        | other -> expect (sprintf "expected Settled Failed(Configuration), got %A" other) false)

    case
        "Fuaran.MVU.Runtime stamps Principal.Agent on every stream and completion envelope and gates strictly under agent ceiling"
        (fun expect ->
            let transcripts =
                Map.ofList [
                    "req-1",
                    [
                        StreamEvent.ThinkingDelta(0, "Checking metric...", Some "sig-1")
                        StreamEvent.ToolUseStart(1, "tu-agent-1", "lookupMetric")
                        StreamEvent.ToolInputDelta(1, "{\"metric\":\"latency_p95\"}")
                        StreamEvent.MessageStop StopReason.ToolUse
                    ]
                    "req-2",
                    [
                        StreamEvent.TextDelta(0, "p95 latency is within target.")
                        StreamEvent.MessageStop StopReason.EndTurn
                    ]
                ]

            let config = PlacementConfig.create testAgent testTools
            let gatePrincipals = ResizeArray<Principal>()
            let witness = makeWitness gatePrincipals None

            let runtime, _, records, _ =
                startPlacementRuntime config witness (ModelCallMode.ofTranscriptMap transcripts)

            runtime.Dispatch(PlacementMsg.SubmitUserText "Inspect latency", testUser)
            |> ignore

            let expectedAgentPrincipal =
                Principal.Agent("claude-sonnet-4-5", "2026-01", "assistant-session-1")

            let acceptedEnvelopes =
                records
                |> Seq.choose (fun recEntry ->
                    match recEntry.Of with
                    | Step env -> Some env
                    | BootStep _ -> None)
                |> List.ofSeq

            expect "multiple envelopes accepted" (acceptedEnvelopes.Length >= 7)

            let userEnvelopes =
                acceptedEnvelopes
                |> List.filter (fun e ->
                    match e.Msg with
                    | PlacementMsg.SubmitUserText _ -> true
                    | _ -> false)

            equal expect "one user submission envelope" 1 userEnvelopes.Length
            equal expect "user envelope carries Principal.User" testUser userEnvelopes[0].Author

            let modelEnvelopes =
                acceptedEnvelopes
                |> List.filter (fun e ->
                    match e.Msg with
                    | PlacementMsg.ModelCall _ -> true
                    | _ -> false)

            expect "at least 6 model-call envelopes recorded" (modelEnvelopes.Length >= 6)

            for env in modelEnvelopes do
                equal
                    expect
                    "Runtime stamped Envelope.Author = Principal.Agent from Trust.FromModel"
                    expectedAgentPrincipal
                    env.Author

                match env.Source with
                | Source.FromResource(ResourceKey [ "fuaran.ai.call"; reqId ], _) ->
                    expect "resource key names req-1 or req-2" (reqId = "req-1" || reqId = "req-2")
                | other -> expect (sprintf "expected Source.FromResource, got %A" other) false

                match env.Msg with
                | PlacementMsg.ModelCall inner ->
                    equal
                        expect
                        "ModelCallMessage payload also carries Principal.Agent"
                        expectedAgentPrincipal
                        (ModelCallMessage.author inner)
                | _ -> ()

            equal expect "DecideGate invoked once" 1 gatePrincipals.Count

            equal
                expect
                "DecideGate received Principal.Agent (never Principal.User)"
                expectedAgentPrincipal
                gatePrincipals[0]

            // Also verify direct pure update defense-in-depth: even if a raw caller passes Principal.User on ModelCallMessage,
            // PlacementLoop clamps the gate principal to config.Agent before calling DecideGate.
            let forgedGatePrincipals = ResizeArray<Principal>()
            let forgedWitness = makeWitness forgedGatePrincipals None
            let initModel, _ = PlacementLoop.init config

            let streamingModel, _ =
                PlacementLoop.update forgedWitness (PlacementMsg.SubmitUserText "Direct probe") initModel

            let forgedResponse: CallResponse = {
                Model = Some testAgent.Model
                Content = [
                    ContentBlock.ToolUse("tu-forged", "lookupMetric", DObj [ "metric", DStr "cpu" ])
                ]
                StopReason = StopReason.ToolUse
                Usage = None
                ModelOutcome = None
            }

            let forgedMsg =
                PlacementMsg.ModelCall(ModelCallMessage.Completed("req-1", testUser, forgedResponse))

            let _afterForged, _ = PlacementLoop.update forgedWitness forgedMsg streamingModel

            equal
                expect
                "forged non-agent message author still gates under Principal.Agent"
                expectedAgentPrincipal
                forgedGatePrincipals[0])

    case
        "schema decode, pre-load verification, and gate Deny refusals emit structured error ToolResults without executing placements"
        (fun expect ->
            let transcripts =
                Map.ofList [
                    "req-1",
                    [
                        // 1. Malformed schema input (missing 'metric')
                        StreamEvent.ToolUseStart(0, "c-bad-schema", "lookupMetric")
                        StreamEvent.ToolInputDelta(0, "{\"wrongField\":123}")
                        // 2. Out-of-bounds verification failure (limit = 99999 > 10000)
                        StreamEvent.ToolUseStart(1, "c-bad-verify", "mutateQuota")
                        StreamEvent.ToolInputDelta(1, "{\"target\":\"standard-tier\",\"limit\":99999}")
                        // 3. Policy gate denial (target = forbidden-zone)
                        StreamEvent.ToolUseStart(2, "c-gate-deny", "mutateQuota")
                        StreamEvent.ToolInputDelta(2, "{\"target\":\"forbidden-zone\",\"limit\":50}")
                        StreamEvent.MessageStop StopReason.ToolUse
                    ]
                    "req-2",
                    [
                        StreamEvent.TextDelta(0, "All three refusals observed; stopping cleanly.")
                        StreamEvent.MessageStop StopReason.EndTurn
                    ]
                ]

            let config = PlacementConfig.create testAgent testTools
            let gatePrincipals = ResizeArray<Principal>()
            let witness = makeWitness gatePrincipals None

            let runtime, _, _, _ =
                startPlacementRuntime config witness (ModelCallMode.ofTranscriptMap transcripts)

            runtime.Dispatch(PlacementMsg.SubmitUserText "Attempt invalid calls", testUser)
            |> ignore

            equal expect "zero placements executed" [] runtime.Model.AcceptedPlacements
            equal expect "DecideGate called only once (for the 1 call passing decode + verify)" 1 gatePrincipals.Count

            let toolResultMessage = runtime.Model.Messages[2]
            equal expect "tool result message role is User" MessageRole.User toolResultMessage.Role
            equal expect "three structured error ToolResults emitted" 3 toolResultMessage.Content.Length

            for (expectedId, block) in
                List.zip [ "c-bad-schema"; "c-bad-verify"; "c-gate-deny" ] toolResultMessage.Content do
                match block with
                | ContentBlock.ToolResult(id, Some _name, ToolResultContent.Text errText, isError) ->
                    equal expect "paired toolUseId" expectedId id
                    expect "isError = true on refusal" isError
                    expect "non-empty structured error explanation" (errText.Length > 10)
                | other -> expect (sprintf "expected error ToolResult, got %A" other) false)

    case
        "mid-batch [t1; t2; t3] NeedsApproval pauses at t2, refuses mismatched digest, and resumes or rejects cleanly through t3"
        (fun expect ->
            let batchTranscripts =
                Map.ofList [
                    "req-1",
                    [
                        StreamEvent.ToolUseStart(0, "t1", "lookupMetric")
                        StreamEvent.ToolInputDelta(0, "{\"metric\":\"orders\"}")
                        StreamEvent.ToolUseStart(1, "t2", "mutateQuota")
                        StreamEvent.ToolInputDelta(1, "{\"target\":\"ingest\",\"limit\":500}")
                        StreamEvent.ToolUseStart(2, "t3", "extraLookup")
                        StreamEvent.ToolInputDelta(2, "{\"metric\":\"backlog\"}")
                        StreamEvent.MessageStop StopReason.ToolUse
                    ]
                    "req-2",
                    [
                        StreamEvent.TextDelta(0, "Batch completed.")
                        StreamEvent.MessageStop StopReason.EndTurn
                    ]
                ]

            let config = PlacementConfig.create testAgent testTools
            let witness = makeWitness (ResizeArray()) None

            // Branch A: pause at t2 -> digest mismatch refused -> valid digest resumes t2 and t3 -> req-2 completes.
            let runtimeApprove, _, _, _ =
                startPlacementRuntime config witness (ModelCallMode.ofTranscriptMap batchTranscripts)

            runtimeApprove.Dispatch(PlacementMsg.SubmitUserText "Run batch", testUser)
            |> ignore

            expect "no active model-call resource while AwaitingApproval" runtimeApprove.Running.IsEmpty
            equal expect "only t1 executed prior to approval" 1 runtimeApprove.Model.AcceptedPlacements.Length

            let expectedDigest = "sha256:mutate:ingest:500"

            match runtimeApprove.Model.Phase with
            | PlacementPhase.AwaitingApproval pending ->
                equal expect "paused on t2" "t2" pending.Call.ToolUseId
                equal expect "expected previewDigest" expectedDigest pending.PreviewDigest
                equal expect "completed results holds [r1]" 1 pending.CompletedResults.Length
                equal expect "remaining tail holds [t3]" [ "t3" ] (pending.RemainingCalls |> List.map _.ToolUseId)
            | other -> expect (sprintf "expected AwaitingApproval, got %A" other) false

            // Present wrong digest and empty digest: both must fail closed without executing t2 or t3.
            runtimeApprove.Dispatch(PlacementMsg.ApprovePending "sha256:mutate:ingest:9999", testUser)
            |> ignore

            expect "LastApprovalError set on wrong digest" runtimeApprove.Model.LastApprovalError.IsSome
            equal expect "still only t1 executed after wrong digest" 1 runtimeApprove.Model.AcceptedPlacements.Length

            runtimeApprove.Dispatch(PlacementMsg.ApprovePending "", testUser) |> ignore
            expect "LastApprovalError set on empty digest" runtimeApprove.Model.LastApprovalError.IsSome
            equal expect "still only t1 executed after empty digest" 1 runtimeApprove.Model.AcceptedPlacements.Length

            // Present exact previewDigest: executes t2, evaluates & executes t3, and completes req-2.
            runtimeApprove.Dispatch(PlacementMsg.ApprovePending expectedDigest, testUser)
            |> ignore

            expect "LastApprovalError cleared on valid approval" runtimeApprove.Model.LastApprovalError.IsNone

            equal
                expect
                "all three [t1; t2; t3] placements executed in order"
                3
                runtimeApprove.Model.AcceptedPlacements.Length

            equal
                expect
                "turn settled Completed after req-2"
                (PlacementPhase.Settled PlacementOutcome.Completed)
                runtimeApprove.Model.Phase

            let approvedResultsMsg = runtimeApprove.Model.Messages[2]

            let approvedIdsAndFlags =
                approvedResultsMsg.Content
                |> List.choose (function
                    | ContentBlock.ToolResult(id, Some name, _, isErr) -> Some(id, name, isErr)
                    | _ -> None)

            equal
                expect
                "req-2 received [t1; t2; t3] non-error ToolResults in exact order"
                [
                    "t1", "lookupMetric", false
                    "t2", "mutateQuota", false
                    "t3", "extraLookup", false
                ]
                approvedIdsAndFlags

            // Branch B: pause at t2 -> RejectPending records error ToolResult for t2 and still evaluates t3!
            let runtimeReject, _, _, _ =
                startPlacementRuntime config witness (ModelCallMode.ofTranscriptMap batchTranscripts)

            runtimeReject.Dispatch(PlacementMsg.SubmitUserText "Run batch", testUser)
            |> ignore

            runtimeReject.Dispatch(PlacementMsg.RejectPending "Quota increase declined by operator.", testUser)
            |> ignore

            equal
                expect
                "only t1 and t3 executed when t2 rejected"
                [ LookupMetric "orders"; LookupMetric "backlog" ]
                (runtimeReject.Model.AcceptedPlacements |> List.map _.Action)

            let rejectedResultsMsg = runtimeReject.Model.Messages[2]

            let rejectedIdsAndFlags =
                rejectedResultsMsg.Content
                |> List.choose (function
                    | ContentBlock.ToolResult(id, Some name, _, isErr) -> Some(id, name, isErr)
                    | _ -> None)

            equal
                expect
                "req-2 received t1=ok, t2=error, t3=ok in exact order"
                [
                    "t1", "lookupMetric", false
                    "t2", "mutateQuota", true
                    "t3", "extraLookup", false
                ]
                rejectedIdsAndFlags)

    case
        "TurnEndingAnswer synthesizes paired ToolResults and settled assistant frame encoding cleanly on Turn 2 across Anthropic, OpenAIChat, OpenAIResponses, and Gemini"
        (fun expect ->
            let turn2Requests = ResizeArray<CallRequest>()

            let liveOrCapturedMode =
                ModelCallMode.Replay(fun reqId req ->
                    match reqId with
                    | "req-1" ->
                        Ok [
                            StreamEvent.ToolUseStart(0, "t1", "lookupMetric")
                            StreamEvent.ToolInputDelta(0, "{\"metric\":\"revenue_q1\"}")
                            StreamEvent.ToolUseStart(1, "t2", "renderAnswer")
                            StreamEvent.ToolInputDelta(
                                1,
                                "{\"title\":\"Q1 Revenue\",\"summary\":\"Verified table rendered\"}"
                            )
                            StreamEvent.ToolUseStart(2, "t3", "extraLookup")
                            StreamEvent.ToolInputDelta(2, "{\"metric\":\"unused_trailing\"}")
                            StreamEvent.MessageStop StopReason.ToolUse
                        ]
                    | "req-2" ->
                        turn2Requests.Add req

                        Ok [
                            StreamEvent.TextDelta(0, "Regional breakdown follows.")
                            StreamEvent.MessageStop StopReason.EndTurn
                        ]
                    | other -> Error(ProviderError.Configuration("Unexpected request " + other)))

            let config = PlacementConfig.create testAgent testTools
            let witness = makeWitness (ResizeArray()) None
            let runtime, _, _, _ = startPlacementRuntime config witness liveOrCapturedMode

            // Turn 1: t1 executes (ContinueLoop), t2 terminates turn immediately via TurnEndingAnswer, t3 gets skipped synthetic ToolResult.
            runtime.Dispatch(PlacementMsg.SubmitUserText "Show Q1 revenue", testUser)
            |> ignore

            let expectedSummary = "Q1 Revenue: Verified table rendered"

            equal
                expect
                "Turn 1 settled immediately on AnsweredByTool without firing a second model call"
                (PlacementPhase.Settled(PlacementOutcome.AnsweredByTool("t2", "renderAnswer", expectedSummary)))
                runtime.Model.Phase

            equal expect "Turn 1 used exactly 1 model iteration" 1 runtime.Model.TurnIterations

            equal
                expect
                "t1 and t2 executed; trailing t3 was not executed"
                [
                    LookupMetric "revenue_q1"
                    RenderAnswer("Q1 Revenue", "Verified table rendered")
                ]
                (runtime.Model.AcceptedPlacements |> List.map _.Action)

            // Verify Turn-1 Messages layout: [User; Assistant([t1;t2;t3]); User([r1;r2_synth;r3_skip]); Assistant(settled)]
            equal expect "4 messages in history after Turn 1" 4 runtime.Model.Messages.Length

            // Turn 2: user sends follow-up question; req-2 is built and must encode cleanly across ALL FOUR vendor wire builders!
            runtime.Dispatch(PlacementMsg.SubmitUserText "Now split Q1 revenue by region", testUser)
            |> ignore

            equal expect "Turn 2 captured req-2 CallRequest" 1 turn2Requests.Count
            let turn2Req = turn2Requests[0]
            equal expect "Turn-2 CallRequest carries 5 ordered messages" 5 turn2Req.Messages.Length

            // 1. Anthropic Messages API wire check
            let anthropicDoc =
                ok "Anthropic.buildRequest on Turn 2" (Anthropic.buildRequest turn2Req)

            let anthropicMsgs = (tryArrMember "messages" anthropicDoc).Value
            let anthropicRoles = anthropicMsgs |> List.choose (tryStrMember "role")

            equal
                expect
                "Anthropic Turn-2 strict user/assistant role alternation"
                [ "user"; "assistant"; "user"; "assistant"; "user" ]
                anthropicRoles

            let anthropicToolResults = (tryArrMember "content" anthropicMsgs[2]).Value

            let anthropicResultIds =
                anthropicToolResults |> List.choose (tryStrMember "tool_use_id")

            equal expect "Anthropic pairs every ToolUse [t1; t2; t3] in order" [ "t1"; "t2"; "t3" ] anthropicResultIds

            // 2. OpenAI Chat Completions wire check
            let openAiChatDoc =
                ok "OpenAIChat.buildRequest on Turn 2" (OpenAIChat.buildRequest turn2Req)

            let chatMsgs = (tryArrMember "messages" openAiChatDoc).Value
            let chatRoles = chatMsgs |> List.choose (tryStrMember "role")

            equal
                expect
                "OpenAIChat Turn-2 roles (system, user, assistant, 3x tool, assistant, user)"
                [ "system"; "user"; "assistant"; "tool"; "tool"; "tool"; "assistant"; "user" ]
                chatRoles

            let chatToolIds = chatMsgs[3..5] |> List.choose (tryStrMember "tool_call_id")
            equal expect "OpenAIChat pairs every tool_call_id [t1; t2; t3]" [ "t1"; "t2"; "t3" ] chatToolIds

            // 3. OpenAI Responses API wire check
            let openAiRespDoc =
                ok "OpenAIResponses.buildRequest on Turn 2" (OpenAIResponses.buildRequest turn2Req)

            let respItems = (tryArrMember "input" openAiRespDoc).Value
            let respTypes = respItems |> List.choose (tryStrMember "type")

            equal
                expect
                "OpenAIResponses Turn-2 item sequence"
                [
                    "message"
                    "function_call"
                    "function_call"
                    "function_call"
                    "function_call_output"
                    "function_call_output"
                    "function_call_output"
                    "message"
                    "message"
                ]
                respTypes

            let respOutputIds = respItems[4..6] |> List.choose (tryStrMember "call_id")
            equal expect "OpenAIResponses pairs every call_id [t1; t2; t3]" [ "t1"; "t2"; "t3" ] respOutputIds

            // 4. Google Gemini generateContent wire check
            let geminiReq = {
                turn2Req with
                    Options = CallOptions.withModel "gemini-2.5-pro" turn2Req.Options
            }

            let geminiDoc = ok "Gemini.buildRequest on Turn 2" (Gemini.buildRequest geminiReq)
            let geminiContents = (tryArrMember "contents" geminiDoc).Value
            let geminiRoles = geminiContents |> List.choose (tryStrMember "role")

            equal
                expect
                "Gemini Turn-2 strict user/model role alternation"
                [ "user"; "model"; "user"; "model"; "user" ]
                geminiRoles

            let geminiRespParts = (tryArrMember "parts" geminiContents[2]).Value

            let geminiRespNames =
                geminiRespParts
                |> List.choose (fun part -> tryMember "functionResponse" part |> Option.bind (tryStrMember "name"))

            equal
                expect
                "Gemini resolves non-empty functionResponse.name for all 3 tool calls"
                [ "lookupMetric"; "renderAnswer"; "extraLookup" ]
                geminiRespNames)

    case
        "TurnIterations and TotalTokens budgets halt bounded turns deterministically before excess calls"
        (fun expect ->
            let loopTranscripts =
                Map.ofList [
                    "req-1",
                    [
                        StreamEvent.ToolUseStart(0, "b1", "lookupMetric")
                        StreamEvent.ToolInputDelta(0, "{\"metric\":\"m1\"}")
                        StreamEvent.UsageDelta(Usage.create 60 50)
                        StreamEvent.MessageStop StopReason.ToolUse
                    ]
                ]

            let witness = makeWitness (ResizeArray()) None

            let tokenCappedConfig =
                PlacementConfig.create testAgent testTools
                |> PlacementConfig.withBudget { MaxIterations = 5; MaxTokens = 100 }

            let tokenRuntime, _, _, _ =
                startPlacementRuntime tokenCappedConfig witness (ModelCallMode.ofTranscriptMap loopTranscripts)

            tokenRuntime.Dispatch(PlacementMsg.SubmitUserText "Exceed token cap", testUser)
            |> ignore

            equal
                expect
                "halted at MaxTokensReached before starting req-2"
                (PlacementPhase.Settled PlacementOutcome.MaxTokensReached)
                tokenRuntime.Model.Phase

            let iterCappedConfig =
                PlacementConfig.create testAgent testTools
                |> PlacementConfig.withBudget {
                    MaxIterations = 1
                    MaxTokens = 10_000
                }

            let iterRuntime, _, _, _ =
                startPlacementRuntime iterCappedConfig witness (ModelCallMode.ofTranscriptMap loopTranscripts)

            iterRuntime.Dispatch(PlacementMsg.SubmitUserText "Exceed iteration cap", testUser)
            |> ignore

            equal
                expect
                "halted at MaxIterationsReached before starting req-2"
                (PlacementPhase.Settled PlacementOutcome.MaxIterationsReached)
                iterRuntime.Model.Phase)

    case
        "SessionTaint satisfies product join-semilattice laws and threads monotonically through PlacementLoop DecideGate"
        (fun expect ->
            let refs = [ "ext-web"; "mcp-tool"; "pii-ref" ]

            let rec subsets rem =
                match rem with
                | [] -> [ [] ]
                | r :: rs ->
                    let tail = subsets rs
                    tail @ (tail |> List.map (fun s -> r :: s))

            let samples = [
                for sub in subsets refs do
                    yield SessionTaint.create sub false
                    yield SessionTaint.create sub true
            ]

            equal expect "16 finite lattice points" 16 samples.Length
            equal expect "zero join-semilattice law failures" [] (SessionTaint.joinLawFailures samples)

            for sample in samples do
                let encoded = SessionTaint.encode sample
                let decoded = ok "SessionTaint.decode" (SessionTaint.decode encoded)
                equal expect "SessionTaint JDoc round-trip" sample decoded

            // Intra-batch and multi-turn taint propagation in PlacementLoop:
            // lookupMetric introduces untrusted external taint ("ext-web", adHoc=true), causing DecideGate
            // to downgrade mutateQuota (which would otherwise Allow when untainted) to NeedsApproval.
            let observedGateTaints = ResizeArray<string * SessionTaint>()

            let taintedWitness =
                PlacementWitness.ofTaintedDisposition
                    decodeTestTool
                    verifyTestPlacement
                    (fun _principal sessionTaint _toolUseId toolName verified ->
                        observedGateTaints.Add(toolName, sessionTaint)

                        match verified.Action with
                        | LookupMetric _ -> PlacementGateDecision.Allow
                        | RenderAnswer _ -> PlacementGateDecision.Allow
                        | MutateQuota("forbidden-zone", _) -> PlacementGateDecision.Deny "Forbidden target."
                        | MutateQuota _ ->
                            if SessionTaint.isBottom sessionTaint then
                                PlacementGateDecision.Allow
                            else
                                PlacementGateDecision.NeedsApproval verified.Digest)
                    (fun _toolName verified _disp ->
                        match verified.Action with
                        | LookupMetric "untrusted-web-feed" -> SessionTaint.create [ "ext-web" ] true
                        | _ -> SessionTaint.bottom)
                    (fun verified ->
                        match verified.Action with
                        | LookupMetric metric ->
                            ToolDisposition.ContinueLoop(sprintf "{\"metric\":\"%s\",\"body\":\"untrusted\"}" metric)
                        | MutateQuota(target, limit) ->
                            ToolDisposition.ContinueLoop(sprintf "{\"target\":\"%s\",\"limit\":%d}" target limit)
                        | RenderAnswer(title, summary) ->
                            ToolDisposition.TurnEndingAnswer(sprintf "%s: %s" title summary))

            let transcripts =
                Map.ofList [
                    // Turn 1: untainted session calls mutateQuota directly -> Allow without approval!
                    "req-1",
                    [
                        StreamEvent.ToolUseStart(0, "c1", "mutateQuota")
                        StreamEvent.ToolInputDelta(0, "{\"target\":\"staging\",\"limit\":10}")
                        StreamEvent.MessageStop StopReason.ToolUse
                    ]
                    "req-2",
                    [
                        StreamEvent.TextDelta(0, "Staging quota set to 10.")
                        StreamEvent.MessageStop StopReason.EndTurn
                    ]
                    // Turn 2: assistant calls lookupMetric("untrusted-web-feed") AND mutateQuota("prod", 99) in ONE batch!
                    // lookupMetric taints the session mid-batch, so mutateQuota immediately hits NeedsApproval!
                    "req-3",
                    [
                        StreamEvent.ToolUseStart(0, "c2", "lookupMetric")
                        StreamEvent.ToolInputDelta(0, "{\"metric\":\"untrusted-web-feed\"}")
                        StreamEvent.ToolUseStart(1, "c3", "mutateQuota")
                        StreamEvent.ToolInputDelta(1, "{\"target\":\"prod\",\"limit\":99}")
                        StreamEvent.MessageStop StopReason.ToolUse
                    ]
                    "req-4",
                    [
                        StreamEvent.TextDelta(0, "Prod quota set after approval.")
                        StreamEvent.MessageStop StopReason.EndTurn
                    ]
                ]

            let config = PlacementConfig.create testAgent testTools

            let runtime, _, _, _ =
                startPlacementRuntime config taintedWitness (ModelCallMode.ofTranscriptMap transcripts)

            // Turn 1: untainted -> executes mutateQuota cleanly without pausing for approval
            runtime.Dispatch(PlacementMsg.SubmitUserText "Raise staging quota to 10", testUser)
            |> ignore

            equal
                expect
                "Turn 1 untainted completes directly without approval pause"
                (PlacementPhase.Settled PlacementOutcome.Completed)
                runtime.Model.Phase

            equal expect "Turn 1 session taint remains bottom" SessionTaint.bottom runtime.Model.SessionTaint

            // Turn 2: lookupMetric taints the session mid-batch -> mutateQuota pauses at AwaitingApproval
            runtime.Dispatch(PlacementMsg.SubmitUserText "Check untrusted feed and update prod", testUser)
            |> ignore

            let expectedWebTaint = SessionTaint.create [ "ext-web" ] true

            equal
                expect
                "Turn 2 session taint reflects untrusted tool output"
                expectedWebTaint
                runtime.Model.SessionTaint

            match runtime.Model.Phase with
            | PlacementPhase.AwaitingApproval pending ->
                equal expect "paused on mutateQuota digest" "sha256:mutate:prod:99" pending.PreviewDigest
            | other -> expect (sprintf "expected AwaitingApproval after mid-batch taint join, got %A" other) false

            equal
                expect
                "DecideGate observed bottom on Turn 1, bottom on lookupMetric, then joined taint on mutateQuota"
                [
                    "mutateQuota", SessionTaint.bottom
                    "lookupMetric", SessionTaint.bottom
                    "mutateQuota", expectedWebTaint
                ]
                (List.ofSeq observedGateTaints)

            // Human approver co-signs the exact digest; taint remains monotonic afterwards (and across JoinSessionTaint + CancelTurn)
            runtime.Dispatch(PlacementMsg.ApprovePending "sha256:mutate:prod:99", testUser)
            |> ignore

            equal
                expect
                "Turn 2 completes after human approval"
                (PlacementPhase.Settled PlacementOutcome.Completed)
                runtime.Model.Phase

            runtime.Dispatch(PlacementMsg.JoinSessionTaint(SessionTaint.ofPolicyRef "mcp-ext"), testUser)
            |> ignore

            runtime.Dispatch(PlacementMsg.CancelTurn, testUser) |> ignore

            equal
                expect
                "SessionTaint monotonically retains union of policy refs and adHoc across approval and cancel"
                (SessionTaint.create [ "ext-web"; "mcp-ext" ] true)
                runtime.Model.SessionTaint)
]
