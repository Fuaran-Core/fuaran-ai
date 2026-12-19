// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

namespace Fuaran.AI.MVU

open Fuaran.AI

/// Minimal structural reference system prompt for the schema-gated placement loop.
/// Pure protocol procedure only: zero domain exemplars, zero learned prompt templates, zero retrieval logic, and zero model-routing policy.
[<RequireQualifiedAccess>]
module ReferencePrompt =

    /// Maximum permitted line count of the structural reference prompt.
    [<Literal>]
    let MaxLines = 30

    /// Maximum permitted character count of the structural reference prompt.
    [<Literal>]
    let MaxChars = 1500

    /// Build the minimal structural system prompt naming the declared tool contracts and schema-verification procedure.
    let build (toolNames: string list) : string =
        let declared =
            match toolNames with
            | [] -> "none"
            | names -> String.concat ", " names

        String.concat "\n" [
            "Respond strictly within the declared schema and tool contracts."
            sprintf "Declared tools: %s." declared
            "1. Emit structured arguments conforming to each tool's input schema."
            "2. Every tool invocation is decoded, verified, and policy-gated before execution."
            "3. If a tool result reports a validation or gate error, revise the arguments within the allowed contract."
            "4. Reply directly when no further tool invocation is required."
        ]

    /// Build the single-block `CallRequest.System` list for `toolNames`.
    let systemBlocks (toolNames: string list) : ContentBlock list = [ ContentBlock.Text(build toolNames) ]
