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
