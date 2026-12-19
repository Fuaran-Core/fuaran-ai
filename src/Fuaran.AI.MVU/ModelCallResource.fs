// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

namespace Fuaran.AI.MVU

open System
open System.Threading
open Fuaran.AI
open Fuaran.AI.Client
open Fuaran.MVU

/// Model identity under whose `Principal.Agent` ceiling a streaming model-call resource emits messages.
type AgentIdentity = {
    Model: string
    Version: string
    AgentId: string
}

/// Companion operations for `AgentIdentity`.
[<RequireQualifiedAccess>]
module AgentIdentity =

    /// Construct an `AgentIdentity` for `(model, version, agentId)`.
    let create (model: string) (version: string) (agentId: string) : AgentIdentity = {
        Model = model
        Version = version
        AgentId = agentId
    }

    /// Project `agent` into `Fuaran.MVU.Principal.Agent`.
    let toPrincipal (agent: AgentIdentity) : Principal =
        Principal.Agent(agent.Model, agent.Version, agent.AgentId)

    /// Project `agent` into `Fuaran.MVU.Trust.FromModel` for `EffectKind.Answers`.
    let toTrust (agent: AgentIdentity) : Trust =
        Trust.FromModel(agent.Model, agent.Version, agent.AgentId)

/// Keyed model-call resource specification listed in `Component.Resources`.
/// Pure structural value so `Fuaran.MVU.Runtime` diffs active requests deterministically.
type ModelCallSpec = {
    RequestId: string
    Request: CallRequest
}

/// Model-held state of a single diff-cancellable streaming model call keyed by `RequestId`.
[<RequireQualifiedAccess>]
type ModelCallRun =
    /// No model call currently active.
    | Idle
    /// Model call `spec` is active and listed in `Component.Resources`.
    | Calling of spec: ModelCallSpec

/// Closed message vocabulary emitted by a `ModelCallSpec` resource instance.
[<RequireQualifiedAccess>]
type ModelCallMessage =
    /// Incremental `StreamEvent` delivered under reply kind `"ai.stream.event"`.
    | Event of requestId: string * author: Principal * event: StreamEvent
    /// Final assembled `CallResponse` delivered under reply kind `"ai.stream.completed"`.
    | Completed of requestId: string * author: Principal * response: CallResponse
    /// Terminal `ProviderError` delivered under reply kind `"ai.stream.failed"`.
    | Failed of requestId: string * author: Principal * error: ProviderError

/// Companion projections for `ModelCallMessage`.
[<RequireQualifiedAccess>]
module ModelCallMessage =

    /// Correlation `requestId` of `message`.
    let requestId (message: ModelCallMessage) : string =
        match message with
        | ModelCallMessage.Event(id, _, _)
        | ModelCallMessage.Completed(id, _, _)
        | ModelCallMessage.Failed(id, _, _) -> id

    /// `Principal.Agent` author stamped on `message`.
    let author (message: ModelCallMessage) : Principal =
        match message with
        | ModelCallMessage.Event(_, a, _)
        | ModelCallMessage.Completed(_, a, _)
        | ModelCallMessage.Failed(_, a, _) -> a

    /// Declared `EffectKind.Replies` tag for `message`.
    let replyKind (message: ModelCallMessage) : string =
        match message with
        | ModelCallMessage.Event _ -> "ai.stream.event"
        | ModelCallMessage.Completed _ -> "ai.stream.completed"
        | ModelCallMessage.Failed _ -> "ai.stream.failed"

/// Execution mode for a model-call resource: live `IModelClient` streaming or zero-network transcript replay.
[<RequireQualifiedAccess>]
type ModelCallMode =
    /// Execute live streaming calls through `IModelClient.Stream`.
    | Live of client: IModelClient
    /// Replay recorded `StreamEvent` sequences by `(requestId, request)` with zero network calls.
    | Replay of resolve: (string -> CallRequest -> Result<StreamEvent list, ProviderError>)

/// Companion constructors for `ModelCallMode`.
[<RequireQualifiedAccess>]
module ModelCallMode =

    /// Build a deterministic `Replay` mode backed by an immutable `requestId -> StreamEvent list` map.
    /// Fails closed with a typed `ProviderError.Configuration` refusal when a `requestId` is absent, firing zero network calls.
    let ofTranscriptMap (transcripts: Map<string, StreamEvent list>) : ModelCallMode =
        ModelCallMode.Replay(fun requestId _request ->
            match Map.tryFind requestId transcripts with
            | Some events -> Ok events
            | None ->
                Error(
                    ProviderError.Configuration(
                        sprintf "Deterministic replay transcript missing for requestId '%s'." requestId
                    )
                ))

type private CallLifecycleState =
    | Running
    | Stopped
    | Ended

/// Keyed, diff-cancellable, deterministic-replay streaming model-call resource for `Fuaran.MVU`.
[<RequireQualifiedAccess>]
module ModelCallResource =

    /// Default `EffectKind.Id` registered for streaming model-call resources.
    [<Literal>]
    let DefaultKindId = "fuaran.ai.model-call"

    /// Default `ResourceKey` namespace prefix (`ResourceKey.named "fuaran.ai.call" requestId`).
    [<Literal>]
    let DefaultResourcePrefix = "fuaran.ai.call"

    /// Reply kind tag for incremental `StreamEvent` messages.
    [<Literal>]
    let ReplyStreamEvent = "ai.stream.event"

    /// Reply kind tag for completed `CallResponse` messages.
    [<Literal>]
    let ReplyStreamCompleted = "ai.stream.completed"

    /// Reply kind tag for terminal `ProviderError` failure messages.
    [<Literal>]
    let ReplyStreamFailed = "ai.stream.failed"

    /// Closed list of reply kinds declared on a model-call `EffectKind`.
    let replies: string list = [ ReplyStreamEvent; ReplyStreamCompleted; ReplyStreamFailed ]

    /// Construct the canonical `ResourceKey` (`["fuaran.ai.call"; requestId]`) for `requestId`.
    let resourceKey (requestId: string) : ResourceKey =
        ResourceKey.named DefaultResourcePrefix requestId

    /// Construct the `(ResourceKey, ModelCallSpec)` map entry for `spec`.
    let entry (spec: ModelCallSpec) : ResourceKey * ModelCallSpec = resourceKey spec.RequestId, spec

    /// Build the `Fuaran.MVU.EffectKind` with custom `kindId` and authority `classes`, stamping all answers with `Trust.FromModel(model, version, agentId)`.
    let effectKindWith
        (kindId: string)
        (classes: Set<string>)
        (model: string)
        (version: string)
        (agentId: string)
        : EffectKind =
        {
            Id = kindId
            Shape = Shape.Stream
            Classes = classes
            Determinism = Set.singleton DeterminismSource.Network
            Answers = Trust.FromModel(model, version, agentId)
            Replies = replies
        }

    /// Build the standard `Fuaran.MVU.EffectKind` (`Shape.Stream`, `DeterminismSource.Network`, `Trust.FromModel(model, version, agentId)`).
    let effectKind (model: string) (version: string) (agentId: string) : EffectKind =
        effectKindWith DefaultKindId (Set.singleton "ai.model-call") model version agentId

    /// Build the standard `Fuaran.MVU.EffectKind` from an `AgentIdentity`.
    let effectKindForAgent (agent: AgentIdentity) : EffectKind =
        effectKind agent.Model agent.Version agent.AgentId

    /// Interpret a `ModelCallSpec` into a cancellable `Fuaran.MVU.Started<'msg>` under custom `kindId` and `destination`.
    /// Removing or replacing the resource key disposes the returned handle, immediately cancelling the underlying `CancellationTokenSource`
    /// and latching the instance so zero post-cancel deltas or completions are ever delivered.
    let startWith
        (kindId: string)
        (destination: Destination)
        (agent: AgentIdentity)
        (mode: ModelCallMode)
        (liftMsg: ModelCallMessage -> 'msg)
        (spec: ModelCallSpec)
        : Started<'msg> =
        let invocation: Invocation = {
            Kind = kindId
            Args = Some spec.RequestId
            Destination =
                match mode with
                | ModelCallMode.Replay _ -> Destination.Local
                | ModelCallMode.Live _ -> destination
        }

        let author = AgentIdentity.toPrincipal agent

        {
            Invocation = invocation
            Start =
                fun deliver ->
                    let stop = new CancellationTokenSource()
                    let gate = obj ()
                    let mutable state = Running

                    let isRunning () =
                        lock gate (fun () -> state = Running && not stop.IsCancellationRequested)

                    let leave next =
                        lock gate (fun () ->
                            let wasRunning = state = Running

                            if wasRunning then
                                state <- next

                            wasRunning)

                    let emitDelta (evt: StreamEvent) =
                        if isRunning () then
                            deliver ReplyStreamEvent (liftMsg (ModelCallMessage.Event(spec.RequestId, author, evt)))

                    let finishCompleted (response: CallResponse) =
                        if leave Ended then
                            deliver
                                ReplyStreamCompleted
                                (liftMsg (ModelCallMessage.Completed(spec.RequestId, author, response)))

                    let finishFailed (err: ProviderError) =
                        if leave Ended then
                            deliver ReplyStreamFailed (liftMsg (ModelCallMessage.Failed(spec.RequestId, author, err)))

                    match mode with
                    | ModelCallMode.Replay resolve ->
                        match resolve spec.RequestId spec.Request with
                        | Error err -> finishFailed err
                        | Ok events ->
                            let mutable acc = StreamAccumulator.initial

                            for evt in events do
                                if isRunning () then
                                    acc <- StreamAccumulator.step acc evt
                                    emitDelta evt

                            if isRunning () then
                                let resolvedModel = spec.Request.Options.Model |> Option.orElse (Some agent.Model)

                                let modelOutcome =
                                    match spec.Request.Options.Model with
                                    | Some requested -> Some(ModelOverrideOutcome.OverrideHonoured requested)
                                    | None -> Some(ModelOverrideOutcome.ConfiguredModel agent.Model)

                                match StreamAccumulator.toResponse resolvedModel modelOutcome acc with
                                | Ok response -> finishCompleted response
                                | Error err -> finishFailed err

                    | ModelCallMode.Live client ->
                        Async.StartWithContinuations(
                            async.Delay(fun () -> client.Stream(spec.Request, emitDelta, stop.Token)),
                            (fun result ->
                                match result with
                                | Ok response -> finishCompleted response
                                | Error err -> finishFailed err),
                            (fun ex -> finishFailed (ProviderError.TransientNetwork ex.Message)),
                            (fun cancelled -> finishFailed (ProviderError.StreamAborted([], cancelled.Message))),
                            stop.Token
                        )

                    { new IDisposable with
                        member _.Dispose() =
                            if leave Stopped then
                                stop.Cancel()
                    }
        }

    /// Interpret a `ModelCallSpec` into a cancellable `Fuaran.MVU.Started<'msg>` using `DefaultKindId` and `Destination.Local`.
    let start
        (agent: AgentIdentity)
        (mode: ModelCallMode)
        (liftMsg: ModelCallMessage -> 'msg)
        (spec: ModelCallSpec)
        : Started<'msg> =
        startWith DefaultKindId Destination.Local agent mode liftMsg spec

/// Companion state transitions for `ModelCallRun`.
[<RequireQualifiedAccess>]
module ModelCallRun =

    /// Initial idle state with no active model call.
    let idle: ModelCallRun = ModelCallRun.Idle

    /// True when a model call is currently active.
    let isCalling (run: ModelCallRun) : bool =
        match run with
        | ModelCallRun.Idle -> false
        | ModelCallRun.Calling _ -> true

    /// Active `RequestId` when calling, or `None` when idle.
    let requestId (run: ModelCallRun) : string option =
        match run with
        | ModelCallRun.Idle -> None
        | ModelCallRun.Calling spec -> Some spec.RequestId

    /// Start or replace an active call under `requestId` and `request`.
    /// Replacing an active `requestId` causes `Fuaran.MVU.Runtime` to diff-stop the previous resource immediately.
    let start (requestId: string) (request: CallRequest) : ModelCallRun =
        ModelCallRun.Calling {
            RequestId = requestId
            Request = request
        }

    /// Cancel any active call by returning to `Idle`, removing its key from `Resources`.
    let cancel (_run: ModelCallRun) : ModelCallRun = ModelCallRun.Idle

    /// Settle to `Idle` if `finishedRequestId` matches the currently active call; ignore stale completions.
    let finishIf (finishedRequestId: string) (run: ModelCallRun) : ModelCallRun =
        match run with
        | ModelCallRun.Calling spec when spec.RequestId = finishedRequestId -> ModelCallRun.Idle
        | ModelCallRun.Idle
        | ModelCallRun.Calling _ -> run

    /// Project `run` into its `Map<ResourceKey, ModelCallSpec>` for `Component.Resources` using `prefix`.
    let resourcesWithPrefix (prefix: string) (run: ModelCallRun) : Map<ResourceKey, ModelCallSpec> =
        match run with
        | ModelCallRun.Idle -> Map.empty
        | ModelCallRun.Calling spec -> Map.ofList [ ResourceKey.named prefix spec.RequestId, spec ]

    /// Project `run` into its `Map<ResourceKey, ModelCallSpec>` using `ModelCallResource.DefaultResourcePrefix`.
    let resources (run: ModelCallRun) : Map<ResourceKey, ModelCallSpec> =
        resourcesWithPrefix ModelCallResource.DefaultResourcePrefix run
