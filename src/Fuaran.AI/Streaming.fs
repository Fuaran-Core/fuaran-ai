// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

namespace Fuaran.AI

/// Closed event vocabulary emitted by pure streaming response reducers across all model vendors.
[<RequireQualifiedAccess>]
type StreamEvent =
    /// Incremental visible text fragment at content block `index`.
    | TextDelta of index: int * text: string
    /// Opening of a tool-use content block at `index` with its call `id` and tool `name`.
    | ToolUseStart of index: int * id: string * name: string
    /// Incremental JSON argument fragment for the open tool-use block at `index`.
    | ToolInputDelta of index: int * partialJson: string
    /// Incremental reasoning text or verification signature fragment at content block `index`.
    | ThinkingDelta of index: int * text: string * signature: string option
    /// Incremental or cumulative token-usage snapshot reported on the stream.
    | UsageDelta of usage: Usage
    /// Normal stream completion carrying the normalised `StopReason`.
    | MessageStop of stopReason: StopReason
    /// Terminal or mid-stream error reported over the event stream.
    | StreamError of error: ProviderError

/// Parsed Server-Sent Events (SSE) frame handed to a pure vendor stream reducer.
type EventFrame = {
    /// Optional SSE `event:` type name.
    Event: string option
    /// Concatenated SSE `data:` payload lines for this frame.
    Data: string
    /// Optional SSE `id:` checkpoint string.
    Id: string option
    /// Optional SSE `retry:` reconnection hint in milliseconds.
    RetryMs: int64 option
}

type private BlockSlot =
    | TextSlot of chunksRev: string list
    | ThinkingSlot of textChunksRev: string list * sigChunksRev: string list * hasSignature: bool
    | ToolSlot of id: string * name: string * jsonChunksRev: string list

/// Pure immutable accumulator that folds normalized `StreamEvent` sequences into ordered `ContentBlock` values and a `CallResponse`.
type StreamAccumulator = private {
    Slots: Map<int, BlockSlot>
    Usage: Usage option
    StopReason: StopReason option
    Error: ProviderError option
}

/// Companion operations for `StreamAccumulator`.
[<RequireQualifiedAccess>]
module StreamAccumulator =

    /// Empty stream accumulator prior to receiving any `StreamEvent`.
    let initial: StreamAccumulator = {
        Slots = Map.empty
        Usage = None
        StopReason = None
        Error = None
    }

    /// Fold one `StreamEvent` into `state`, returning the updated immutable `StreamAccumulator`.
    let step (state: StreamAccumulator) (event: StreamEvent) : StreamAccumulator =
        match event with
        | StreamEvent.TextDelta(index, text) ->
            let nextSlot =
                match Map.tryFind index state.Slots with
                | Some(TextSlot chunksRev) -> TextSlot(text :: chunksRev)
                | _ -> TextSlot [ text ]

            {
                state with
                    Slots = Map.add index nextSlot state.Slots
            }

        | StreamEvent.ThinkingDelta(index, text, sigOpt) ->
            let nextSlot =
                match Map.tryFind index state.Slots with
                | Some(ThinkingSlot(textRev, sigRev, hasSig)) ->
                    let nextTextRev = if text = "" then textRev else text :: textRev

                    let nextSigRev, nextHasSig =
                        match sigOpt with
                        | Some s when s <> "" -> s :: sigRev, true
                        | Some _ -> sigRev, true
                        | None -> sigRev, hasSig

                    ThinkingSlot(nextTextRev, nextSigRev, nextHasSig)
                | _ ->
                    let initTextRev = if text = "" then [] else [ text ]

                    let initSigRev, initHasSig =
                        match sigOpt with
                        | Some s when s <> "" -> [ s ], true
                        | Some _ -> [], true
                        | None -> [], false

                    ThinkingSlot(initTextRev, initSigRev, initHasSig)

            {
                state with
                    Slots = Map.add index nextSlot state.Slots
            }

        | StreamEvent.ToolUseStart(index, id, name) ->
            let nextSlot =
                match Map.tryFind index state.Slots with
                | Some(ToolSlot(_, _, jsonRev)) -> ToolSlot(id, name, jsonRev)
                | _ -> ToolSlot(id, name, [])

            {
                state with
                    Slots = Map.add index nextSlot state.Slots
            }

        | StreamEvent.ToolInputDelta(index, partialJson) ->
            let nextSlot =
                match Map.tryFind index state.Slots with
                | Some(ToolSlot(id, name, jsonRev)) ->
                    let nextJsonRev = if partialJson = "" then jsonRev else partialJson :: jsonRev
                    ToolSlot(id, name, nextJsonRev)
                | _ ->
                    let initJsonRev = if partialJson = "" then [] else [ partialJson ]
                    ToolSlot("", "", initJsonRev)

            {
                state with
                    Slots = Map.add index nextSlot state.Slots
            }

        | StreamEvent.UsageDelta usage -> { state with Usage = Some usage }
        | StreamEvent.MessageStop stopReason -> {
            state with
                StopReason = Some stopReason
          }
        | StreamEvent.StreamError err -> { state with Error = Some err }

    /// Fold an ordered list of `StreamEvent` items into `state`.
    let fold (state: StreamAccumulator) (events: StreamEvent list) : StreamAccumulator = events |> List.fold step state

    let private concatRev (chunksRev: string list) : string =
        chunksRev |> List.rev |> String.concat ""

    /// Extract best-effort ordered `ContentBlock` items accumulated so far (for `ProviderError.StreamAborted` diagnostics).
    let partialBlocks (state: StreamAccumulator) : ContentBlock list =
        state.Slots
        |> Map.toList
        |> List.map (fun (_, slot) ->
            match slot with
            | TextSlot chunksRev -> ContentBlock.Text(concatRev chunksRev)
            | ThinkingSlot(textRev, sigRev, hasSig) ->
                let signature = if hasSig then Some(concatRev sigRev) else None
                ContentBlock.Thinking(concatRev textRev, signature)
            | ToolSlot(id, name, jsonRev) ->
                let raw = concatRev jsonRev

                let doc =
                    if System.String.IsNullOrWhiteSpace raw then
                        Fuaran.Core.DObj []
                    else
                        match Fuaran.Core.JDoc.read Fuaran.Core.ReadOptions.strict.Limits raw with
                        | Ok parsed -> parsed
                        | Error _ -> Fuaran.Core.DObj [ "_partialJson", Fuaran.Core.DStr raw ]

                ContentBlock.ToolUse(id, name, doc))

    /// Materialize the completed `CallResponse`, returning `Error` if the stream emitted a `StreamError` or malformed tool JSON.
    let toResponse
        (model: string option)
        (modelOutcome: ModelOverrideOutcome option)
        (state: StreamAccumulator)
        : Result<CallResponse, ProviderError> =
        match state.Error with
        | Some err -> Error err
        | None ->
            let rec buildBlocks acc remaining =
                match remaining with
                | [] -> Ok(List.rev acc)
                | (idx, slot) :: rest ->
                    match slot with
                    | TextSlot chunksRev -> buildBlocks (ContentBlock.Text(concatRev chunksRev) :: acc) rest
                    | ThinkingSlot(textRev, sigRev, hasSig) ->
                        let signature = if hasSig then Some(concatRev sigRev) else None
                        buildBlocks (ContentBlock.Thinking(concatRev textRev, signature) :: acc) rest
                    | ToolSlot(id, name, jsonRev) ->
                        let raw = concatRev jsonRev

                        let parsedResult =
                            if System.String.IsNullOrWhiteSpace raw then
                                Ok(Fuaran.Core.DObj [])
                            else
                                match Fuaran.Core.JDoc.read Fuaran.Core.ReadOptions.strict.Limits raw with
                                | Ok doc -> Ok doc
                                | Error _ ->
                                    Error(
                                        ProviderError.MalformedResponse(
                                            sprintf
                                                "Streamed tool_use arguments at block index %d ('%s') were not valid JSON."
                                                idx
                                                name
                                        )
                                    )

                        match parsedResult with
                        | Ok inputDoc -> buildBlocks (ContentBlock.ToolUse(id, name, inputDoc) :: acc) rest
                        | Error e -> Error e

            match buildBlocks [] (Map.toList state.Slots) with
            | Error err -> Error err
            | Ok content ->
                let hasToolUse =
                    content
                    |> List.exists (function
                        | ContentBlock.ToolUse _ -> true
                        | _ -> false)

                let stopReason =
                    match state.StopReason with
                    | Some reason -> reason
                    | None when hasToolUse -> StopReason.ToolUse
                    | None -> StopReason.EndTurn

                Ok {
                    Model = model
                    Content = content
                    StopReason = stopReason
                    Usage = state.Usage
                    ModelOutcome = modelOutcome
                }
