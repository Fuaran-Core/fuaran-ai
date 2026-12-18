// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

namespace Fuaran.AI.Client

open System
open System.Text
open Fuaran.AI
open Fuaran.Transport

/// Immutable state of the incremental Server-Sent Events (SSE) text line framer.
type SseFramerState = private {
    Pending: string
    AfterCarriageReturn: bool
    AtStart: bool
    EventName: string option
    DataLinesRev: string list
    HasData: bool
    LastEventId: string option
    PendingRetryMs: int64 option
}

/// Immutable state of the incremental UTF-8 byte-chunk SSE framer, buffering trailing incomplete multi-byte code points across packet boundaries.
type SseByteFramerState = private {
    PendingBytes: byte[]
    AtByteStart: bool
    TextState: SseFramerState
}

/// Pure, incremental Server-Sent Events (SSE) framing over text chunks, UTF-8 byte chunks, and `Fuaran.Transport.ServerEvent`.
[<RequireQualifiedAccess>]
module SseFraming =

    /// Initial empty text SSE framer state.
    let initialText: SseFramerState = {
        Pending = ""
        AfterCarriageReturn = false
        AtStart = true
        EventName = None
        DataLinesRev = []
        HasData = false
        LastEventId = None
        PendingRetryMs = None
    }

    /// Initial empty UTF-8 byte SSE framer state.
    let initialBytes: SseByteFramerState = {
        PendingBytes = [||]
        AtByteStart = true
        TextState = initialText
    }

    /// Convert a `Fuaran.Transport.ServerEvent` into a `Fuaran.AI.EventFrame`.
    let ofServerEvent (ev: ServerEvent) : EventFrame = {
        Event =
            if String.IsNullOrEmpty ev.EventType || ev.EventType = "message" then
                None
            else
                Some ev.EventType
        Data = ev.Data
        Id =
            if String.IsNullOrEmpty ev.LastEventId then
                None
            else
                Some ev.LastEventId
        RetryMs = None
    }

    let private tryParseAsciiDigitsInt64 (value: string) : int64 option =
        if value.Length = 0 then
            None
        else
            let mutable ok = true
            let mutable acc = 0L
            let cap = 922_337_203_685_477L

            for i = 0 to value.Length - 1 do
                let c = value[i]

                if c >= '0' && c <= '9' then
                    let digit = int64 (int c - int '0')

                    if acc > (cap - digit) / 10L then
                        acc <- cap
                    else
                        acc <- acc * 10L + digit
                else
                    ok <- false

            if ok then Some acc else None

    let private dispatchEvent (state: SseFramerState) : SseFramerState * EventFrame option =
        let reset = {
            state with
                EventName = None
                DataLinesRev = []
                HasData = false
                PendingRetryMs = None
        }

        if not state.HasData then
            reset, None
        else
            let frame: EventFrame = {
                Event = state.EventName
                Data = state.DataLinesRev |> List.rev |> String.concat "\n"
                Id = state.LastEventId
                RetryMs = state.PendingRetryMs
            }

            reset, Some frame

    let private applyField (state: SseFramerState) (name: string) (value: string) : SseFramerState =
        match name with
        | "event" -> {
            state with
                EventName = if value = "" || value = "message" then None else Some value
          }
        | "data" -> {
            state with
                DataLinesRev = value :: state.DataLinesRev
                HasData = true
          }
        | "id" when value.IndexOf '\u0000' < 0 -> {
            state with
                LastEventId = if value = "" then None else Some value
          }
        | "retry" ->
            match tryParseAsciiDigitsInt64 value with
            | Some ms -> { state with PendingRetryMs = Some ms }
            | None -> state
        | _ -> state

    let private processLine (state: SseFramerState) (lineText: string) : SseFramerState * EventFrame option =
        if lineText = "" then
            dispatchEvent state
        elif lineText[0] = ':' then
            state, None
        else
            match lineText.IndexOf ':' with
            | -1 -> applyField state lineText "", None
            | colon ->
                let rawValue = lineText.Substring(colon + 1)

                let strippedValue =
                    if rawValue.Length > 0 && rawValue[0] = ' ' then
                        rawValue.Substring 1
                    else
                        rawValue

                applyField state (lineText.Substring(0, colon)) strippedValue, None

    /// Feed one UTF-16 text chunk into the incremental SSE line framer, returning updated immutable state and completed `EventFrame` items.
    let feedText (state: SseFramerState) (chunk: string) : SseFramerState * EventFrame list =
        if String.IsNullOrEmpty chunk then
            state, []
        else
            let chunk =
                if state.AtStart && chunk[0] = '\uFEFF' then
                    chunk.Substring 1
                else
                    chunk

            let chunk =
                if state.AfterCarriageReturn && chunk.Length > 0 && chunk[0] = '\n' then
                    chunk.Substring 1
                else
                    chunk

            let text = state.Pending + chunk
            let frames = ResizeArray<EventFrame>()
            let mutable current = { state with AtStart = false }
            let mutable lineStart = 0
            let mutable afterCr = false
            let mutable i = 0

            while i < text.Length do
                let c = text[i]

                if c = '\r' || c = '\n' then
                    let next, frameOpt = processLine current (text.Substring(lineStart, i - lineStart))
                    current <- next
                    frameOpt |> Option.iter frames.Add

                    if c = '\r' && i + 1 < text.Length && text[i + 1] = '\n' then
                        i <- i + 1
                        afterCr <- false
                    else
                        afterCr <- c = '\r' && i + 1 = text.Length

                    lineStart <- i + 1

                i <- i + 1

            {
                current with
                    Pending = text.Substring lineStart
                    AfterCarriageReturn = afterCr
            },
            List.ofSeq frames

    let private utf8ExpectedLength (lead: byte) : int =
        if lead < 0x80uy then 1
        elif (lead &&& 0xE0uy) = 0xC0uy then 2
        elif (lead &&& 0xF0uy) = 0xE0uy then 3
        elif (lead &&& 0xF8uy) = 0xF0uy then 4
        else 1

    let private splitCompleteUtf8 (bytes: byte[]) : byte[] * byte[] =
        let len = bytes.Length

        if len = 0 then
            [||], [||]
        else
            let mutable idx = len - 1
            let minIdx = max 0 (len - 4)

            while idx > minIdx && (bytes[idx] &&& 0xC0uy) = 0x80uy do
                idx <- idx - 1

            let lead = bytes[idx]

            if (lead &&& 0xC0uy) = 0x80uy then
                bytes, [||]
            else
                let expected = utf8ExpectedLength lead
                let available = len - idx

                if expected > 1 && available < expected then
                    bytes[0 .. idx - 1], bytes[idx .. len - 1]
                else
                    bytes, [||]

    let private decodeUtf8Bytes (stripBom: bool) (bytes: byte[]) : string =
        if bytes.Length = 0 then
            ""
        elif
            stripBom
            && bytes.Length >= 3
            && bytes[0] = 0xEFuy
            && bytes[1] = 0xBBuy
            && bytes[2] = 0xBFuy
        then
            if bytes.Length = 3 then
                ""
            else
                Encoding.UTF8.GetString bytes[3 .. bytes.Length - 1]
        else
            Encoding.UTF8.GetString bytes

    /// Feed one raw UTF-8 `byte[]` chunk into the SSE framer, preserving multi-byte UTF-8 sequences split across chunk boundaries.
    let feedBytes (state: SseByteFramerState) (chunk: byte[]) : SseByteFramerState * EventFrame list =
        if isNull chunk || chunk.Length = 0 then
            state, []
        else
            let combined =
                if state.PendingBytes.Length = 0 then
                    chunk
                else
                    Array.append state.PendingBytes chunk

            if state.AtByteStart && combined.Length < 3 && combined[0] = 0xEFuy then
                // Hold potential 3-byte UTF-8 BOM prefix until >= 3 bytes arrive.
                { state with PendingBytes = combined }, []
            else
                let completeBytes, tailBytes = splitCompleteUtf8 combined
                let decodedText = decodeUtf8Bytes state.AtByteStart completeBytes
                let nextAtByteStart = state.AtByteStart && completeBytes.Length = 0
                let nextTextState, frames = feedText state.TextState decodedText

                {
                    PendingBytes = tailBytes
                    AtByteStart = nextAtByteStart
                    TextState = nextTextState
                },
                frames
