// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

namespace Fuaran.AI

open System
open Fuaran.Core

/// Conversation turn role on the wire. Unknown vendor roles round-trip verbatim.
[<RequireQualifiedAccess>]
type MessageRole =
    /// Human or tool-reply turn (`"user"`).
    | User
    /// Model response turn (`"assistant"`).
    | Assistant
    /// Any other vendor role token, preserved as received.
    | Unknown of role: string

/// Companion operations for `MessageRole`.
[<RequireQualifiedAccess>]
module MessageRole =

    /// Wire token of `role`.
    let toWire (role: MessageRole) : string =
        match role with
        | MessageRole.User -> "user"
        | MessageRole.Assistant -> "assistant"
        | MessageRole.Unknown other -> other

    /// Parse a wire token into `MessageRole`.
    let ofWire (token: string) : MessageRole =
        match token with
        | "user" -> MessageRole.User
        | "assistant" -> MessageRole.Assistant
        | other -> MessageRole.Unknown other

/// Source of an image content block. Unknown vendor image descriptors preserve their raw document.
[<RequireQualifiedAccess>]
type ImageSource =
    /// Inline base64-encoded image bytes with IANA media type (for example `"image/png"`).
    | Base64 of mediaType: string * data: string
    /// Remote image URI with optional IANA media type hint.
    | Url of mediaType: string option * url: string
    /// Unrecognised vendor image source payload, preserved losslessly.
    | Unknown of raw: JDoc

/// Companion operations for `ImageSource`.
[<RequireQualifiedAccess>]
module ImageSource =

    /// Construct an inline base64 image source from raw bytes.
    let ofBytes (mediaType: string) (bytes: byte array) : ImageSource =
        ImageSource.Base64(mediaType, Convert.ToBase64String bytes)

    /// Decode raw bytes from a `Base64` image source, returning `None` for other cases or invalid base64 text.
    let tryBytes (source: ImageSource) : byte array option =
        match source with
        | ImageSource.Base64(_, data) ->
            try
                Some(Convert.FromBase64String data)
            with _ ->
                None
        | ImageSource.Url _
        | ImageSource.Unknown _ -> None

/// Count of records or items withheld under a named disclosure policy when producing a governed block.
type WithheldCount = { PolicyId: string; Count: int }

/// Verifiable provenance metadata attached to a `GovernedBlock`.
type BlockProvenance = {
    /// Domain-neutral presentation kind (for example `"table"` or `"chart"`).
    Kind: string
    /// Structured query or presentation request that produced the block.
    Request: JDoc
    /// Ordered identifiers of disclosed facts cited by the block.
    FactIds: string list
    /// Counts of items withheld by disclosure policies.
    Withheld: WithheldCount list
    /// View or source citations minted during block evaluation.
    Citations: string list
    /// Open key-value domain metadata (kept ordered for deterministic serialisation).
    Attributes: (string * string) list
}

/// Companion operations for `BlockProvenance`.
[<RequireQualifiedAccess>]
module BlockProvenance =

    /// Total count of items withheld across all policies on `provenance`.
    let withheldTotal (provenance: BlockProvenance) : int =
        provenance.Withheld |> List.sumBy _.Count

/// Payload returned inside a `ToolResult` content block.
[<RequireQualifiedAccess>]
type ToolResultContent =
    /// Plain text tool output.
    | Text of text: string
    /// Structured JSON tool output.
    | Json of value: JDoc
    /// Unrecognised vendor tool-result content structure, preserved losslessly.
    | Unknown of raw: JDoc

/// Ordered content block within a system prompt, user turn, or assistant turn.
[<RequireQualifiedAccess>]
type ContentBlock =
    /// Plain text or markdown content.
    | Text of text: string
    /// Multimodal image attachment.
    | Image of source: ImageSource
    /// Assistant tool-invocation request with structured JSON arguments.
    | ToolUse of id: string * name: string * input: JDoc
    /// Tool execution reply paired to `toolUseId`, carrying optional `toolName` for name-keyed providers and `isError`.
    | ToolResult of toolUseId: string * toolName: string option * content: ToolResultContent * isError: bool
    /// Model reasoning block with optional opaque vendor verification signature.
    | Thinking of text: string * signature: string option
    /// Vendor-redacted reasoning payload whose opaque token must round-trip across turns.
    | RedactedThinking of data: string
    /// Host-governed artefact block carrying a provider-safe `summary`, optional host-only `payload`, and `provenance`.
    | GovernedBlock of summary: string * payload: JDoc option * provenance: BlockProvenance
    /// Unrecognised vendor content block preserved verbatim as a lossless `JDoc`.
    | Unknown of raw: JDoc

/// Companion operations for `ContentBlock`.
[<RequireQualifiedAccess>]
module ContentBlock =

    /// Provider-safe redacted text summary that never embeds raw image bytes or governed host payloads.
    let redactedSummary (block: ContentBlock) : string =
        match block with
        | ContentBlock.Text s -> if s.Length > 200 then s.Substring(0, 200) + "..." else s
        | ContentBlock.Image(ImageSource.Base64(mediaType, data)) ->
            sprintf "[image: base64Length=%d, mediaType=%s]" data.Length mediaType
        | ContentBlock.Image(ImageSource.Url(mediaType, _)) ->
            let mt = Option.defaultValue "unspecified" mediaType
            sprintf "[image: url, mediaType=%s]" mt
        | ContentBlock.Image(ImageSource.Unknown _) -> "[image: unknown]"
        | ContentBlock.ToolUse(id, name, _) -> sprintf "[tool_use: id=%s, name=%s]" id name
        | ContentBlock.ToolResult(toolUseId, toolName, _, isError) ->
            let label = Option.defaultValue toolUseId toolName
            sprintf "[tool_result: %s, isError=%b]" label isError
        | ContentBlock.Thinking(text, signature) ->
            sprintf "[thinking: chars=%d, signed=%b]" text.Length signature.IsSome
        | ContentBlock.RedactedThinking data -> sprintf "[redacted_thinking: chars=%d]" data.Length
        | ContentBlock.GovernedBlock(summary, _, provenance) ->
            if String.IsNullOrWhiteSpace summary then
                sprintf
                    "[governed_block: kind=%s, facts=%d, withheld=%d]"
                    provenance.Kind
                    provenance.FactIds.Length
                    (BlockProvenance.withheldTotal provenance)
            else
                summary
        | ContentBlock.Unknown raw -> sprintf "[unknown_block: kind=%s]" (JDoc.kindName raw)

/// One ordered-block message in a conversation transcript.
type Message = {
    Role: MessageRole
    Content: ContentBlock list
}

/// Companion constructors for `Message`.
[<RequireQualifiedAccess>]
module Message =

    /// Construct a user message from ordered blocks.
    let user (blocks: ContentBlock list) : Message = {
        Role = MessageRole.User
        Content = blocks
    }

    /// Construct a single-text user message.
    let userText (text: string) : Message = user [ ContentBlock.Text text ]

    /// Construct an assistant message from ordered blocks.
    let assistant (blocks: ContentBlock list) : Message = {
        Role = MessageRole.Assistant
        Content = blocks
    }

    /// Construct a single-text assistant message.
    let assistantText (text: string) : Message = assistant [ ContentBlock.Text text ]

/// Tool schema exposed to a model on a call.
type ToolDefinition = {
    Name: string
    Description: string
    /// JSON Schema object describing the tool's input parameters.
    InputSchema: JDoc
    /// Optional strict-schema enforcement hint for vendors supporting constrained tool arguments.
    Strict: bool option
}
