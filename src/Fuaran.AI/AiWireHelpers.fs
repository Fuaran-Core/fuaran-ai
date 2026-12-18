// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

namespace Fuaran.AI

open System
open Fuaran.Core

/// Package-internal total helpers over `Fuaran.Core.JDoc` and conversation transcripts.
/// Named uniquely so Fable source compilation never shadows consumer helper modules.
module internal AiWireHelpers =

    let encodeInt (value: int) : JDoc = DNum(string value)

    let encodeFloat (value: float) : JDoc =
        match JDoc.ofJVal (JFloat value) with
        | Ok doc -> doc
        | Error _ -> DNum "0"

    let optField (name: string) (encode: 'T -> JDoc) (value: 'T option) : (string * JDoc) list =
        match value with
        | Some v -> [ name, encode v ]
        | None -> []

    let tryField (name: string) (doc: JDoc) : JDoc option =
        match doc with
        | DObj fields -> fields |> List.tryFind (fun (k, _) -> k = name) |> Option.map snd
        | _ -> None

    let asString (doc: JDoc) : string option =
        match doc with
        | DStr s -> Some s
        | _ -> None

    let asBool (doc: JDoc) : bool option =
        match doc with
        | DBool b -> Some b
        | _ -> None

    let asInt (doc: JDoc) : int option =
        match JDocDecoder.int doc with
        | Ok n -> Some n
        | Error _ -> None

    let asFloat (doc: JDoc) : float option =
        match JDocDecoder.float doc with
        | Ok x -> Some x
        | Error _ -> None

    let asArray (doc: JDoc) : JDoc list option =
        match doc with
        | DArr items -> Some items
        | _ -> None

    let asObject (doc: JDoc) : (string * JDoc) list option =
        match doc with
        | DObj fields -> Some fields
        | _ -> None

    let tryStr (name: string) (doc: JDoc) : string option =
        tryField name doc |> Option.bind asString

    let tryBool (name: string) (doc: JDoc) : bool option = tryField name doc |> Option.bind asBool

    let tryInt (name: string) (doc: JDoc) : int option = tryField name doc |> Option.bind asInt

    let writeCompact (doc: JDoc) : string =
        match JDoc.tryWrite doc with
        | Ok text -> text
        | Error _ -> "{}"

    let readDoc (context: string) (json: string) : Result<JDoc, ProviderError> =
        match JDoc.read Codec.defaultLimits json with
        | Ok doc -> Ok doc
        | Error _ -> Error(ProviderError.MalformedResponse(context + ": payload is not valid JSON."))

    let resolveModel (defaultModel: string option) (options: CallOptions) : Result<string, ProviderError> =
        let candidate =
            match options.Model with
            | Some m when not (String.IsNullOrWhiteSpace m) -> Some(m.Trim())
            | _ ->
                match defaultModel with
                | Some d when not (String.IsNullOrWhiteSpace d) -> Some(d.Trim())
                | _ -> None

        match candidate with
        | Some model -> Ok model
        | None ->
            Error(
                ProviderError.Configuration
                    "CallRequest requires a non-empty model identifier in CallOptions.Model or client DefaultModel."
            )

    /// Render a `GovernedBlock` strictly as its provider-safe summary text, never reading or emitting `payload`.
    let governedSafeText (summary: string) (provenance: BlockProvenance) : string =
        ContentBlock.redactedSummary (ContentBlock.GovernedBlock(summary, None, provenance))

    /// Render `ToolResultContent` to a compact string for wire protocols whose tool-output slot is string-valued.
    let toolResultText (content: ToolResultContent) : string =
        match content with
        | ToolResultContent.Text text -> text
        | ToolResultContent.Json value -> writeCompact value
        | ToolResultContent.Unknown raw -> writeCompact raw

    /// Index every `ContentBlock.ToolUse(id, name, _)` across `messages` so name-keyed vendors resolve cross-provider tool results deterministically.
    let buildToolNameIndex (messages: Message list) : Map<string, string> =
        (Map.empty, messages)
        ||> List.fold (fun acc msg ->
            (acc, msg.Content)
            ||> List.fold (fun inner block ->
                match block with
                | ContentBlock.ToolUse(id, name, _) when
                    not (String.IsNullOrWhiteSpace id) && not (String.IsNullOrWhiteSpace name)
                    ->
                    Map.add id name inner
                | _ -> inner))

    /// Resolve the tool name for a `ContentBlock.ToolResult`, preferring `toolName` when non-empty and falling back to conversation history.
    /// Fails closed with `ProviderError.PermanentClient` rather than ever emitting an empty function name.
    let resolveToolResultName
        (toolIndex: Map<string, string>)
        (toolUseId: string)
        (toolName: string option)
        : Result<string, ProviderError> =
        match toolName with
        | Some explicitName when not (String.IsNullOrWhiteSpace explicitName) -> Ok(explicitName.Trim())
        | _ ->
            match Map.tryFind toolUseId toolIndex with
            | Some resolved when not (String.IsNullOrWhiteSpace resolved) -> Ok resolved
            | _ ->
                Error(
                    ProviderError.PermanentClient(
                        400,
                        sprintf
                            "Cannot resolve tool name for toolUseId '%s': neither ToolResult.toolName nor a matching ToolUse block was found in conversation history."
                            toolUseId
                    )
                )

    /// Extract a human-readable vendor error message from `{ "error": { "message": "..." } }`, `{ "error": "..." }`, or `{ "message": "..." }`.
    let tryVendorErrorMessage (doc: JDoc) : string option =
        match tryField "error" doc with
        | Some(DStr s) when not (String.IsNullOrWhiteSpace s) -> Some s
        | Some errObj ->
            match tryStr "message" errObj with
            | Some m when not (String.IsNullOrWhiteSpace m) -> Some m
            | _ -> tryStr "type" errObj
        | None ->
            match tryStr "message" doc with
            | Some m when not (String.IsNullOrWhiteSpace m) -> Some m
            | _ -> None

    /// Extract vendor error type or code string from `{ "error": { "type": ..., "code": ..., "status": ... } }`.
    let tryVendorErrorType (doc: JDoc) : string option =
        match tryField "error" doc with
        | Some errObj ->
            match tryStr "type" errObj with
            | Some t when not (String.IsNullOrWhiteSpace t) -> Some t
            | _ ->
                match tryStr "code" errObj with
                | Some c when not (String.IsNullOrWhiteSpace c) -> Some c
                | _ -> tryStr "status" errObj
        | None -> None

    /// Join a configurable `baseUrl` with a `/v1/...` suffix without doubling `/v1` when the caller supplied an origin ending in `/v1`.
    let joinV1Url (defaultBaseUrl: string) (baseUrl: string) (v1SubPath: string) : string =
        let origin =
            let raw =
                if String.IsNullOrWhiteSpace baseUrl then
                    defaultBaseUrl
                else
                    baseUrl

            raw.Trim().TrimEnd('/')

        let suffix =
            if v1SubPath.StartsWith("/v1/", StringComparison.Ordinal) then
                v1SubPath.Substring 3
            else
                v1SubPath

        if origin.EndsWith("/v1", StringComparison.OrdinalIgnoreCase) then
            origin + suffix
        else
            origin + "/v1" + suffix

    let mapResultList (f: 'A -> Result<'B, 'E>) (items: 'A list) : Result<'B list, 'E> =
        let rec loop acc remaining =
            match remaining with
            | [] -> Ok(List.rev acc)
            | head :: tail ->
                match f head with
                | Ok mapped -> loop (mapped :: acc) tail
                | Error err -> Error err

        loop [] items
