// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

namespace Fuaran.AI.MVU

open System
open Fuaran.Core
open Fuaran.AI
open Fuaran.MVU

/// Host policy-gate decision for a verified tool placement, evaluated strictly under `Principal.Agent`.
[<RequireQualifiedAccess>]
type PlacementGateDecision =
    /// Allow immediate bounded execution under the agent ceiling.
    | Allow
    /// Pause the batch and wait for explicit human approval matching `previewDigest`.
    | NeedsApproval of previewDigest: string
    /// Refuse execution and return structured refusal `guidance` to the model as an error `ToolResult`.
    | Deny of guidance: string

/// How a verified, allowed tool placement resolves within the current conversation turn.
[<RequireQualifiedAccess>]
type ToolDisposition =
    /// Append a `ToolResult` carrying `resultContent` and continue evaluating the batch and next model iteration.
    | ContinueLoop of resultContent: string
    /// Terminate the turn immediately on a rendered answer (`renderedSummary`), synthesizing paired `ToolResult` history for Turn-2 wire validity.
    | TurnEndingAnswer of renderedSummary: string

/// Pure caller-supplied schema-decoding, pre-load verification, policy-gating, tool-output taint classification, and bounded execution witnesses.
/// Decouples `Fuaran.AI.MVU` from specific policy or bounded-program packages while letting hosts plug both in directly.
type PlacementWitness<'Placement, 'Verified> = {
    /// Strictly decode raw tool name and JSON arguments against the host's schema.
    DecodeTool: string -> JDoc -> Result<'Placement, string>
    /// Pre-load verification of a decoded placement (bounds, coverage, invariants) prior to gating or execution.
    VerifyPlacement: 'Placement -> Result<'Verified, string>
    /// Policy gate evaluated strictly under the model's `Principal.Agent` ceiling and accumulated monotonic `SessionTaint`
    /// (`agentPrincipal`, `sessionTaint`, `toolUseId`, `toolName`, `verified`).
    DecideGate: Principal -> SessionTaint -> string -> string -> 'Verified -> PlacementGateDecision
    /// Execute or render a verified, allowed placement on the host's bounded interpreter.
    ExecutePlacement: 'Verified -> Result<ToolDisposition, string>
    /// Classify any untrusted or policy-bearing taint introduced by an executed tool output; joined monotonically into `PlacementModel.SessionTaint`.
    ClassifyToolOutput: string -> 'Verified -> ToolDisposition -> SessionTaint
}

/// Companion constructors for `PlacementWitness`.
[<RequireQualifiedAccess>]
module PlacementWitness =

    /// Construct a `PlacementWitness` whose bounded `disposition` projection is total and whose tool outputs introduce no additional taint.
    let ofDisposition
        (decodeTool: string -> JDoc -> Result<'Placement, string>)
        (verifyPlacement: 'Placement -> Result<'Verified, string>)
        (decideGate: Principal -> string -> string -> 'Verified -> PlacementGateDecision)
        (disposition: 'Verified -> ToolDisposition)
        : PlacementWitness<'Placement, 'Verified> =
        {
            DecodeTool = decodeTool
            VerifyPlacement = verifyPlacement
            DecideGate =
                fun principal _sessionTaint toolUseId toolName verified ->
                    decideGate principal toolUseId toolName verified
            ExecutePlacement = fun verified -> Ok(disposition verified)
            ClassifyToolOutput = fun _ _ _ -> SessionTaint.bottom
        }

    /// Construct a taint-aware `PlacementWitness` receiving accumulated `SessionTaint` in `decideGate` and classifying executed tool outputs via `classifyToolOutput`.
    let ofTaintedDisposition
        (decodeTool: string -> JDoc -> Result<'Placement, string>)
        (verifyPlacement: 'Placement -> Result<'Verified, string>)
        (decideGate: Principal -> SessionTaint -> string -> string -> 'Verified -> PlacementGateDecision)
        (classifyToolOutput: string -> 'Verified -> ToolDisposition -> SessionTaint)
        (disposition: 'Verified -> ToolDisposition)
        : PlacementWitness<'Placement, 'Verified> =
        {
            DecodeTool = decodeTool
            VerifyPlacement = verifyPlacement
            DecideGate = decideGate
            ExecutePlacement = fun verified -> Ok(disposition verified)
            ClassifyToolOutput = classifyToolOutput
        }

/// Iteration and token ceilings bounding a single user turn in the reference placement loop.
type PlacementBudget = { MaxIterations: int; MaxTokens: int }

/// Companion defaults for `PlacementBudget`.
[<RequireQualifiedAccess>]
module PlacementBudget =

    /// Default per-turn ceilings (`8` model calls, `64,000` cumulative tokens).
    let defaults: PlacementBudget = {
        MaxIterations = 8
        MaxTokens = 64_000
    }

/// Static pure configuration for a reference placement loop component.
type PlacementConfig = {
    /// Agent identity stamping all model-call resources and passed to `DecideGate`.
    Agent: AgentIdentity
    /// Optional explicit system blocks; when `None`, `ReferencePrompt.systemBlocks` over `Tools` is used.
    System: ContentBlock list option
    /// Declared tool schemas exposed on each `CallRequest`.
    Tools: ToolDefinition list
    /// Per-call options (`Model`, `MaxTokens`, `CacheHints`, `ResponseSchema`, etc.).
    Options: CallOptions
    /// Per-turn iteration and cumulative token budget ceilings.
    Budget: PlacementBudget
    /// Initial session taint ceiling seeded when the loop initializes (`SessionTaint.bottom` by default).
    InitialTaint: SessionTaint
}

/// Companion constructors and modifiers for `PlacementConfig` (`with*` sets a field).
[<RequireQualifiedAccess>]
module PlacementConfig =

    /// Create a default `PlacementConfig` for `agent` and `tools` using `ReferencePrompt.systemBlocks`.
    let create (agent: AgentIdentity) (tools: ToolDefinition list) : PlacementConfig = {
        Agent = agent
        System = None
        Tools = tools
        Options = CallOptions.empty
        Budget = PlacementBudget.defaults
        InitialTaint = SessionTaint.bottom
    }

    let withSystem (systemBlocks: ContentBlock list) (config: PlacementConfig) : PlacementConfig = {
        config with
            System = Some systemBlocks
    }

    let withOptions (options: CallOptions) (config: PlacementConfig) : PlacementConfig = {
        config with
            Options = options
    }

    let withBudget (budget: PlacementBudget) (config: PlacementConfig) : PlacementConfig = {
        config with
            Budget = budget
    }

    let withInitialTaint (taint: SessionTaint) (config: PlacementConfig) : PlacementConfig = {
        config with
            InitialTaint = taint
    }

/// One assistant `ContentBlock.ToolUse` item queued for sequential decode, verification, and gating.
type PendingToolCall = {
    ToolUseId: string
    ToolName: string
    Input: JDoc
}

/// Mid-batch suspension state when `DecideGate` returns `PlacementGateDecision.NeedsApproval`.
type PendingApproval<'Verified> = {
    Call: PendingToolCall
    PreviewDigest: string
    Verified: 'Verified
    /// `ContentBlock.ToolResult` items already produced for earlier tool calls in the same assistant turn, oldest first.
    CompletedResults: ContentBlock list
    /// Remaining unvisited tool calls from the same assistant turn, oldest first.
    RemainingCalls: PendingToolCall list
}

/// Resting or terminal outcome of a turn in the reference placement loop.
[<RequireQualifiedAccess>]
type PlacementOutcome =
    /// Turn finished naturally with an assistant message and no pending tool calls.
    | Completed
    /// Turn terminated immediately on an answering tool placement with paired synthetic `ToolResult` history.
    | AnsweredByTool of toolUseId: string * toolName: string * summary: string
    /// Active turn was cancelled, immediately removing any in-flight `ModelCallSpec` resource.
    | Cancelled
    /// Turn halted because `TurnIterations` reached `Budget.MaxIterations`.
    | MaxIterationsReached
    /// Turn halted because `TotalTokens` reached `Budget.MaxTokens`.
    | MaxTokensReached
    /// Turn halted on a `ProviderError` reported by the model-call resource.
    | Failed of error: ProviderError

/// Pure lifecycle state of the reference placement loop.
[<RequireQualifiedAccess>]
type PlacementPhase<'Verified> =
    /// Initial idle state before any user turn is submitted.
    | Idle
    /// Model call `spec` is streaming as a keyed `Fuaran.MVU` resource while `accumulator` folds live `StreamEvent`s.
    | Streaming of spec: ModelCallSpec * accumulator: StreamAccumulator
    /// Paused mid-batch awaiting human approval or rejection of `pending.Call`.
    | AwaitingApproval of pending: PendingApproval<'Verified>
    /// Turn settled with `outcome` and ready for a subsequent user turn.
    | Settled of outcome: PlacementOutcome

/// Pure model of the schema-gated reference placement loop.
/// Contains zero functions or mutable handles so `Fuaran.MVU` resource diffing and `Replay.run` compare by structural equality.
type PlacementModel<'Verified> = {
    Config: PlacementConfig
    Phase: PlacementPhase<'Verified>
    /// Ordered conversation transcript (`Message list`), preserving valid `tool_use -> tool_result` alternation across turns.
    Messages: Message list
    /// Verified placements accepted and executed across the session, oldest first.
    AcceptedPlacements: 'Verified list
    /// Visible assistant text deltas accumulated during the active `Streaming` phase (empty otherwise).
    StreamingText: string
    /// Number of model calls started during the active user turn.
    TurnIterations: int
    /// Cumulative token count (`Usage.totalInputTokens + OutputTokens`) across completed calls.
    TotalTokens: int
    /// Monotonic counter minting deterministic `req-<n>` resource keys.
    NextRequestNumber: int
    /// Structured refusal recorded when `ApprovePending` presents a digest that does not match `PendingApproval.PreviewDigest`.
    LastApprovalError: string option
    /// Monotonic session taint accumulated across all turns and tool outputs (`SessionTaint.join`; never lowered by user turns or cancellations).
    SessionTaint: SessionTaint
}

/// Messages accepted by the reference placement loop component.
[<RequireQualifiedAccess>]
type PlacementMsg =
    /// Submit a new user turn with plain `text` (accepted when `Idle` or `Settled`).
    | SubmitUserText of text: string
    /// Submit a new user turn with ordered `blocks` (accepted when `Idle` or `Settled`).
    | SubmitUserBlocks of blocks: ContentBlock list
    /// Submit a new user turn carrying external `taint` joined monotonically onto `SessionTaint` (accepted when `Idle` or `Settled`).
    | SubmitTaintedUserBlocks of blocks: ContentBlock list * taint: SessionTaint
    /// Monotonically join external context `taint` into `SessionTaint` without starting a model call.
    | JoinSessionTaint of taint: SessionTaint
    /// Cancel the active turn (`Streaming` or `AwaitingApproval`), immediately stopping any in-flight model-call resource.
    | CancelTurn
    /// Receive an event (`Event`, `Completed`, or `Failed`) from the keyed `ModelCallResource`.
    | ModelCall of message: ModelCallMessage
    /// Approve the paused `AwaitingApproval` tool call by presenting the `previewDigest` shown to the approver.
    | ApprovePending of presentedDigest: string
    /// Reject the paused `AwaitingApproval` tool call with structured refusal `reason`.
    | RejectPending of reason: string

/// Pure schema-gated MVU reference placement loop.
[<RequireQualifiedAccess>]
module PlacementLoop =

    /// Enforce that `DecideGate` always evaluates under a `Principal.Agent` ceiling, clamping any non-agent principal to `config.Agent`.
    let private resolveAgentCeiling (config: PlacementConfig) (candidate: Principal) : Principal =
        match candidate with
        | Principal.Agent _ -> candidate
        | Principal.User _
        | Principal.Host
        | Principal.Foreign _ -> AgentIdentity.toPrincipal config.Agent

    let private buildCallRequest (config: PlacementConfig) (messages: Message list) : CallRequest =
        let systemBlocks =
            match config.System with
            | Some blocks -> blocks
            | None -> ReferencePrompt.systemBlocks (config.Tools |> List.map _.Name)

        let options =
            match config.Options.Model with
            | Some _ -> config.Options
            | None -> CallOptions.withModel config.Agent.Model config.Options

        {
            System = systemBlocks
            Messages = messages
            Tools = config.Tools
            Options = options
        }

    let private startNextCall (model: PlacementModel<'Verified>) : PlacementModel<'Verified> =
        if model.TotalTokens >= model.Config.Budget.MaxTokens then
            {
                model with
                    Phase = PlacementPhase.Settled PlacementOutcome.MaxTokensReached
                    StreamingText = ""
            }
        elif model.TurnIterations >= model.Config.Budget.MaxIterations then
            {
                model with
                    Phase = PlacementPhase.Settled PlacementOutcome.MaxIterationsReached
                    StreamingText = ""
            }
        else
            let requestId = sprintf "req-%d" model.NextRequestNumber
            let request = buildCallRequest model.Config model.Messages

            let spec: ModelCallSpec = {
                RequestId = requestId
                Request = request
            }

            {
                model with
                    Phase = PlacementPhase.Streaming(spec, StreamAccumulator.initial)
                    StreamingText = ""
                    TurnIterations = model.TurnIterations + 1
                    NextRequestNumber = model.NextRequestNumber + 1
            }

    let private skippedTrailingResult (answeringToolName: string) (trailing: PendingToolCall) : ContentBlock =
        let doc =
            DObj [
                "status", DStr "skipped"
                "reason", DStr(sprintf "Turn completed by answering tool '%s'." answeringToolName)
            ]

        ContentBlock.ToolResult(trailing.ToolUseId, Some trailing.ToolName, ToolResultContent.Json doc, false)

    /// Complete the turn on `TurnEndingAnswer`, synthesizing paired `ToolResult` blocks for the answering tool and every trailing
    /// `ToolUse` in the assistant message, followed by a settled assistant summary message so Turn-2 encodes valid role and tool alternation across all vendors.
    let private settleTurnEndingAnswer
        (model: PlacementModel<'Verified>)
        (verified: 'Verified)
        (call: PendingToolCall)
        (completedRev: ContentBlock list)
        (remaining: PendingToolCall list)
        (renderedSummary: string)
        (outputTaint: SessionTaint)
        : PlacementModel<'Verified> =
        let answeredBlock =
            ContentBlock.ToolResult(call.ToolUseId, Some call.ToolName, ToolResultContent.Text renderedSummary, false)

        let skippedBlocks = remaining |> List.map (skippedTrailingResult call.ToolName)
        let allResults = List.rev completedRev @ [ answeredBlock ] @ skippedBlocks

        let nextMessages =
            model.Messages
            @ [ Message.user allResults; Message.assistantText renderedSummary ]

        {
            model with
                Phase =
                    PlacementPhase.Settled(
                        PlacementOutcome.AnsweredByTool(call.ToolUseId, call.ToolName, renderedSummary)
                    )
                Messages = nextMessages
                AcceptedPlacements = model.AcceptedPlacements @ [ verified ]
                StreamingText = ""
                LastApprovalError = None
                SessionTaint = SessionTaint.join model.SessionTaint outputTaint
        }

    let rec private evaluateToolBatch
        (witness: PlacementWitness<'Placement, 'Verified>)
        (agentPrincipal: Principal)
        (model: PlacementModel<'Verified>)
        (completedRev: ContentBlock list)
        (remaining: PendingToolCall list)
        : PlacementModel<'Verified> =
        match remaining with
        | [] ->
            let resultsMsg = Message.user (List.rev completedRev)

            startNextCall {
                model with
                    Messages = model.Messages @ [ resultsMsg ]
            }

        | call :: rest ->
            match witness.DecodeTool call.ToolName call.Input with
            | Error decodeErr ->
                let errBlock =
                    ContentBlock.ToolResult(call.ToolUseId, Some call.ToolName, ToolResultContent.Text decodeErr, true)

                evaluateToolBatch witness agentPrincipal model (errBlock :: completedRev) rest

            | Ok decoded ->
                match witness.VerifyPlacement decoded with
                | Error verifyErr ->
                    let errBlock =
                        ContentBlock.ToolResult(
                            call.ToolUseId,
                            Some call.ToolName,
                            ToolResultContent.Text verifyErr,
                            true
                        )

                    evaluateToolBatch witness agentPrincipal model (errBlock :: completedRev) rest

                | Ok verified ->
                    match
                        witness.DecideGate agentPrincipal model.SessionTaint call.ToolUseId call.ToolName verified
                    with
                    | PlacementGateDecision.Deny guidance ->
                        let denyBlock =
                            ContentBlock.ToolResult(
                                call.ToolUseId,
                                Some call.ToolName,
                                ToolResultContent.Text guidance,
                                true
                            )

                        evaluateToolBatch witness agentPrincipal model (denyBlock :: completedRev) rest

                    | PlacementGateDecision.NeedsApproval previewDigest -> {
                        model with
                            Phase =
                                PlacementPhase.AwaitingApproval {
                                    Call = call
                                    PreviewDigest = previewDigest
                                    Verified = verified
                                    CompletedResults = List.rev completedRev
                                    RemainingCalls = rest
                                }
                            StreamingText = ""
                            LastApprovalError = None
                      }

                    | PlacementGateDecision.Allow ->
                        executeAllowedAndContinue witness agentPrincipal model call verified completedRev rest

    and private executeAllowedAndContinue
        (witness: PlacementWitness<'Placement, 'Verified>)
        (agentPrincipal: Principal)
        (model: PlacementModel<'Verified>)
        (call: PendingToolCall)
        (verified: 'Verified)
        (completedRev: ContentBlock list)
        (rest: PendingToolCall list)
        : PlacementModel<'Verified> =
        match witness.ExecutePlacement verified with
        | Error execErr ->
            let errBlock =
                ContentBlock.ToolResult(call.ToolUseId, Some call.ToolName, ToolResultContent.Text execErr, true)

            evaluateToolBatch witness agentPrincipal model (errBlock :: completedRev) rest

        | Ok(ToolDisposition.ContinueLoop resultContent as disp) ->
            let okBlock =
                ContentBlock.ToolResult(call.ToolUseId, Some call.ToolName, ToolResultContent.Text resultContent, false)

            let outputTaint = witness.ClassifyToolOutput call.ToolName verified disp

            let nextModel = {
                model with
                    AcceptedPlacements = model.AcceptedPlacements @ [ verified ]
                    LastApprovalError = None
                    SessionTaint = SessionTaint.join model.SessionTaint outputTaint
            }

            evaluateToolBatch witness agentPrincipal nextModel (okBlock :: completedRev) rest

        | Ok(ToolDisposition.TurnEndingAnswer renderedSummary as disp) ->
            let outputTaint = witness.ClassifyToolOutput call.ToolName verified disp
            settleTurnEndingAnswer model verified call completedRev rest renderedSummary outputTaint

    /// Pure initial model and empty boot steps for `config`.
    let init (config: PlacementConfig) : PlacementModel<'Verified> * Step<PlacementMsg, NoEffect> list =
        {
            Config = config
            Phase = PlacementPhase.Idle
            Messages = []
            AcceptedPlacements = []
            StreamingText = ""
            TurnIterations = 0
            TotalTokens = 0
            NextRequestNumber = 1
            LastApprovalError = None
            SessionTaint = config.InitialTaint
        },
        []

    /// Pure `update` function for the schema-gated reference placement loop.
    let update
        (witness: PlacementWitness<'Placement, 'Verified>)
        (msg: PlacementMsg)
        (model: PlacementModel<'Verified>)
        : PlacementModel<'Verified> * Step<PlacementMsg, NoEffect> list =
        let startUserTurn (blocks: ContentBlock list) (addedTaint: SessionTaint) =
            match model.Phase with
            | PlacementPhase.Idle
            | PlacementPhase.Settled _ ->
                let prepared = {
                    model with
                        Messages = model.Messages @ [ Message.user blocks ]
                        StreamingText = ""
                        TurnIterations = 0
                        LastApprovalError = None
                        SessionTaint = SessionTaint.join model.SessionTaint addedTaint
                }

                startNextCall prepared, []
            | PlacementPhase.Streaming _
            | PlacementPhase.AwaitingApproval _ -> model, []

        match msg with
        | PlacementMsg.SubmitUserText text -> startUserTurn [ ContentBlock.Text text ] SessionTaint.bottom
        | PlacementMsg.SubmitUserBlocks blocks -> startUserTurn blocks SessionTaint.bottom
        | PlacementMsg.SubmitTaintedUserBlocks(blocks, taint) -> startUserTurn blocks taint
        | PlacementMsg.JoinSessionTaint taint ->
            {
                model with
                    SessionTaint = SessionTaint.join model.SessionTaint taint
            },
            []

        | PlacementMsg.CancelTurn ->
            match model.Phase with
            | PlacementPhase.Streaming _ ->
                {
                    model with
                        Phase = PlacementPhase.Settled PlacementOutcome.Cancelled
                        StreamingText = ""
                        LastApprovalError = None
                },
                []

            | PlacementPhase.AwaitingApproval pending ->
                let cancelledCalls = pending.Call :: pending.RemainingCalls

                let cancelledBlocks =
                    cancelledCalls
                    |> List.map (fun c ->
                        ContentBlock.ToolResult(
                            c.ToolUseId,
                            Some c.ToolName,
                            ToolResultContent.Text "Cancelled before execution.",
                            true
                        ))

                let allResults = pending.CompletedResults @ cancelledBlocks

                let nextMessages =
                    model.Messages
                    @ [ Message.user allResults; Message.assistantText "Turn cancelled." ]

                {
                    model with
                        Phase = PlacementPhase.Settled PlacementOutcome.Cancelled
                        Messages = nextMessages
                        StreamingText = ""
                        LastApprovalError = None
                },
                []

            | PlacementPhase.Idle
            | PlacementPhase.Settled _ -> model, []

        | PlacementMsg.ModelCall callMsg ->
            match model.Phase with
            | PlacementPhase.Streaming(spec, acc) when ModelCallMessage.requestId callMsg = spec.RequestId ->
                match callMsg with
                | ModelCallMessage.Event(_, _, streamEvt) ->
                    let nextAcc = StreamAccumulator.step acc streamEvt

                    let nextText =
                        match streamEvt with
                        | StreamEvent.TextDelta(_, delta) -> model.StreamingText + delta
                        | StreamEvent.ToolUseStart _
                        | StreamEvent.ToolInputDelta _
                        | StreamEvent.ThinkingDelta _
                        | StreamEvent.UsageDelta _
                        | StreamEvent.MessageStop _
                        | StreamEvent.StreamError _ -> model.StreamingText

                    {
                        model with
                            Phase = PlacementPhase.Streaming(spec, nextAcc)
                            StreamingText = nextText
                    },
                    []

                | ModelCallMessage.Failed(_, _, err) ->
                    {
                        model with
                            Phase = PlacementPhase.Settled(PlacementOutcome.Failed err)
                            StreamingText = ""
                    },
                    []

                | ModelCallMessage.Completed(_, msgAuthor, response) ->
                    let addedTokens =
                        match response.Usage with
                        | Some u -> Usage.totalInputTokens u + u.OutputTokens
                        | None -> 0

                    let withReply = {
                        model with
                            Messages = model.Messages @ [ Message.assistant response.Content ]
                            TotalTokens = model.TotalTokens + addedTokens
                            StreamingText = ""
                    }

                    let toolCalls =
                        response.Content
                        |> List.choose (function
                            | ContentBlock.ToolUse(id, name, input) ->
                                Some {
                                    ToolUseId = id
                                    ToolName = name
                                    Input = input
                                }
                            | ContentBlock.Text _
                            | ContentBlock.Image _
                            | ContentBlock.ToolResult _
                            | ContentBlock.Thinking _
                            | ContentBlock.RedactedThinking _
                            | ContentBlock.GovernedBlock _
                            | ContentBlock.Unknown _ -> None)

                    if toolCalls.IsEmpty then
                        {
                            withReply with
                                Phase = PlacementPhase.Settled PlacementOutcome.Completed
                        },
                        []
                    else
                        let agentPrincipal = resolveAgentCeiling model.Config msgAuthor
                        evaluateToolBatch witness agentPrincipal withReply [] toolCalls, []

            | PlacementPhase.Idle
            | PlacementPhase.Streaming _
            | PlacementPhase.AwaitingApproval _
            | PlacementPhase.Settled _ -> model, []

        | PlacementMsg.ApprovePending presentedDigest ->
            match model.Phase with
            | PlacementPhase.AwaitingApproval pending ->
                if String.IsNullOrEmpty presentedDigest || presentedDigest <> pending.PreviewDigest then
                    let mismatchMsg =
                        sprintf
                            "Approval digest mismatch for tool call '%s' ('%s'): expected '%s', received '%s'."
                            pending.Call.ToolUseId
                            pending.Call.ToolName
                            pending.PreviewDigest
                            presentedDigest

                    {
                        model with
                            LastApprovalError = Some mismatchMsg
                    },
                    []
                else
                    let agentPrincipal = AgentIdentity.toPrincipal model.Config.Agent
                    let completedRev = List.rev pending.CompletedResults

                    let nextModel =
                        executeAllowedAndContinue
                            witness
                            agentPrincipal
                            model
                            pending.Call
                            pending.Verified
                            completedRev
                            pending.RemainingCalls

                    nextModel, []

            | PlacementPhase.Idle
            | PlacementPhase.Streaming _
            | PlacementPhase.Settled _ -> model, []

        | PlacementMsg.RejectPending reason ->
            match model.Phase with
            | PlacementPhase.AwaitingApproval pending ->
                let denialText =
                    if String.IsNullOrWhiteSpace reason then
                        "Tool invocation rejected by approver."
                    else
                        reason

                let denyBlock =
                    ContentBlock.ToolResult(
                        pending.Call.ToolUseId,
                        Some pending.Call.ToolName,
                        ToolResultContent.Text denialText,
                        true
                    )

                let agentPrincipal = AgentIdentity.toPrincipal model.Config.Agent
                let completedRev = denyBlock :: List.rev pending.CompletedResults
                let cleared = { model with LastApprovalError = None }

                evaluateToolBatch witness agentPrincipal cleared completedRev pending.RemainingCalls, []

            | PlacementPhase.Idle
            | PlacementPhase.Streaming _
            | PlacementPhase.Settled _ -> model, []

    /// Pure `Component.Resources` projection listing the active `ModelCallSpec` while `Streaming` and `Map.empty` otherwise.
    let resources (model: PlacementModel<'Verified>) : Map<ResourceKey, ModelCallSpec> =
        match model.Phase with
        | PlacementPhase.Streaming(spec, _) -> Map.ofList [ ModelCallResource.entry spec ]
        | PlacementPhase.Idle
        | PlacementPhase.AwaitingApproval _
        | PlacementPhase.Settled _ -> Map.empty

    /// Build a `Fuaran.MVU.Component` with a custom pure `view` projection.
    let createComponentWithView
        (witness: PlacementWitness<'Placement, 'Verified>)
        (view: PlacementModel<'Verified> -> 'View)
        : Component<PlacementConfig, PlacementModel<'Verified>, PlacementMsg, NoEffect, ModelCallSpec, 'View> =
        Component.plain init (update witness) resources view

    /// Build a `Fuaran.MVU.Component` whose view is the current `PlacementModel<'Verified>`.
    let createComponent
        (witness: PlacementWitness<'Placement, 'Verified>)
        : Component<
              PlacementConfig,
              PlacementModel<'Verified>,
              PlacementMsg,
              NoEffect,
              ModelCallSpec,
              PlacementModel<'Verified>
           >
        =
        createComponentWithView witness id

    /// Build a `Fuaran.MVU.Interpreter` wiring `ModelCallResource` under `agent`'s `Principal.Agent` ceiling and `mode`.
    let createInterpreter
        (agent: AgentIdentity)
        (mode: ModelCallMode)
        : Interpreter<PlacementMsg, NoEffect, ModelCallSpec> =
        let kind = ModelCallResource.effectKindForAgent agent

        let handleNoEffect (NoEffect: NoEffect) : Handled<PlacementMsg> = {
            Invocation = {
                Kind = kind.Id
                Args = None
                Destination = Destination.Local
            }
            Perform = fun _ -> Performance.Signal ignore
        }

        Interpreter.create [ kind ] handleNoEffect (fun _key spec ->
            ModelCallResource.start agent mode PlacementMsg.ModelCall spec)
