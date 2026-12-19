// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

namespace Fuaran.AI.Structured

open System
open Fuaran.Core
open Fuaran.Core.Idl
open Fuaran.AI

/// Constrained-decoding grammar or schema wire format negotiated for a model surface.
[<RequireQualifiedAccess>]
type GrammarFormat =
    /// Native bounded-depth strict JSON Schema (`response_format`, `text.format`, `output_config.format`, or `responseSchema`).
    | StrictJsonSchema
    /// Forced structured tool or function-call parameter schema (`tools` paired with explicit `tool_choice`).
    | ToolSchema
    /// `llama.cpp` GBNF context-free grammar token masking (`"grammar"` field).
    | Gbnf
    /// `vLLM` and `SGLang` XGrammar EBNF token masking (`"guided_grammar"` with `"xgrammar"` backend).
    | XGrammar
    /// `vLLM`, `SGLang`, and OpenAI Responses LLGuidance `TopLevelGrammar` Lark-JSON token masking.
    | LlGuidance

/// Inter-token JSON whitespace mode for compiled context-free grammars.
[<RequireQualifiedAccess>]
type WhitespaceMode =
    /// Compact canonical JSON emission with zero inter-token whitespace.
    | Compact
    /// Optional RFC 8259 whitespace (` `, `\t`, `\n`, `\r`) around internal structural punctuation.
    | StandardJson

/// Scope within a `Fuaran.Core.Idl` vocabulary narrowed by runtime symbol bindings.
[<RequireQualifiedAccess>]
type SymbolScope =
    /// Narrows a named field on a specific owner (`Kind` tag, `Op` tag, `Record` name, `Union.Case`, or `Contract.method`).
    | Field of owner: string * field: string
    /// Narrows every field named `field` across all owners unless overridden by `SymbolScope.Field`.
    | AnyField of field: string
    /// Narrows the wire cases admitted for a declared `IdlEnum`.
    | EnumCases of enumName: string
    /// Narrows the wire case tags admitted for a declared `IdlUnion`.
    | UnionCases of unionName: string
    /// Narrows the `IdlKind` wire tags admitted at `TNode` and `TKind` positions.
    | Kinds
    /// Narrows the `IdlKind` wire tags admitted at `TOp` positions.
    | Ops

/// Caller-supplied runtime symbol tables narrowing string fields, enums, unions, kinds, or ops at compilation time.
type SymbolTable = {
    /// Scoped finite symbol lists keyed by `SymbolScope`, deduplicated in canonical code-point order.
    Entries: Map<SymbolScope, string list>
}

/// Companion constructors and combinators for `SymbolTable`.
[<RequireQualifiedAccess>]
[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module SymbolTable =

    /// Empty symbol table imposing no runtime narrowing beyond the `Idl` declaration.
    let empty: SymbolTable = { Entries = Map.empty }

    /// Bind `symbols` (deduplicated and canonically sorted) at `scope`.
    let bind (scope: SymbolScope) (symbols: seq<string>) (table: SymbolTable) : SymbolTable =
        let sorted =
            symbols |> Seq.distinct |> Seq.toList |> List.sortWith ScalarText.compare

        {
            Entries = Map.add scope sorted table.Entries
        }

    /// Bind `symbols` to `field` on `owner`.
    let bindField (owner: string) (field: string) (symbols: seq<string>) (table: SymbolTable) : SymbolTable =
        bind (SymbolScope.Field(owner, field)) symbols table

    /// Bind `symbols` to every field named `field` across the vocabulary.
    let bindAnyField (field: string) (symbols: seq<string>) (table: SymbolTable) : SymbolTable =
        bind (SymbolScope.AnyField field) symbols table

    /// Narrow the admitted wire strings of `enumName` to `symbols`.
    let bindEnum (enumName: string) (symbols: seq<string>) (table: SymbolTable) : SymbolTable =
        bind (SymbolScope.EnumCases enumName) symbols table

    /// Narrow the admitted wire case tags of `unionName` to `symbols`.
    let bindUnionCases (unionName: string) (symbols: seq<string>) (table: SymbolTable) : SymbolTable =
        bind (SymbolScope.UnionCases unionName) symbols table

    /// Narrow the admitted `NodeKind` wire tags to `symbols`.
    let bindKinds (symbols: seq<string>) (table: SymbolTable) : SymbolTable = bind SymbolScope.Kinds symbols table

    /// Narrow the admitted `TreeOp` wire tags to `symbols`.
    let bindOps (symbols: seq<string>) (table: SymbolTable) : SymbolTable = bind SymbolScope.Ops symbols table

    let private parseScopeKey (idlOpt: Idl option) (rawKey: string) : SymbolScope =
        let key = if isNull rawKey then "" else rawKey.Trim()

        if key = "$kinds" || key = "kinds" then
            SymbolScope.Kinds
        elif key = "$ops" || key = "ops" then
            SymbolScope.Ops
        elif key.StartsWith("enum:", StringComparison.Ordinal) then
            SymbolScope.EnumCases(key.Substring 5)
        elif key.StartsWith("union:", StringComparison.Ordinal) then
            SymbolScope.UnionCases(key.Substring 6)
        elif key.Contains "." then
            let lastDot = key.LastIndexOf '.'

            if lastDot > 0 && lastDot < key.Length - 1 then
                SymbolScope.Field(key.Substring(0, lastDot), key.Substring(lastDot + 1))
            else
                SymbolScope.AnyField key
        else
            match idlOpt with
            | Some idl when idl.Enums |> List.exists (fun e -> e.Name = key) -> SymbolScope.EnumCases key
            | Some idl when idl.Unions |> List.exists (fun u -> u.Name = key) -> SymbolScope.UnionCases key
            | _ -> SymbolScope.AnyField key

    /// Build a `SymbolTable` from a flat `Map<string, string list>` (`"$kinds"`, `"$ops"`, `"enum:<Name>"`, `"union:<Name>"`, `"<Owner>.<field>"`, or `"<field>"`).
    let ofMap (bindings: Map<string, string list>) : SymbolTable =
        (empty, Map.toList bindings)
        ||> List.fold (fun acc (k, syms) -> bind (parseScopeKey None k) syms acc)

    /// Build a `SymbolTable` from `Map<string, string list>`, resolving bare declared enum and union names against `idl`.
    let ofMapForIdl (idl: Idl) (bindings: Map<string, string list>) : SymbolTable =
        (empty, Map.toList bindings)
        ||> List.fold (fun acc (k, syms) -> bind (parseScopeKey (Some idl) k) syms acc)

/// Entry point of a `Fuaran.Core.Idl` vocabulary to lower into a constrained-decoding grammar or schema.
[<RequireQualifiedAccess>]
type StructuredRoot =
    /// Enveloped `Node` root (`idl.Kinds` and `idl.NodeFields` under `idl.Wire`).
    | Node
    /// Bare `$type`-tagged `NodeKind` object (`idl.Kinds`).
    | Kind
    /// Bare `$type`-tagged `TreeOp` object (`idl.Ops`).
    | Op
    /// Explicit `IdlType` expression resolved against the vocabulary.
    | Type of target: IdlType
    /// Non-generic declared `IdlRecord` by name.
    | Record of recordName: string
    /// Non-generic declared `IdlUnion` by name.
    | Union of unionName: string
    /// JSON object of arguments for a declared RPC contract method.
    | MethodArguments of contractName: string * methodId: string

/// Pre-compiled constrained-decoding artifact matching the exact output shapes of `Fuaran.Core.Idl.Grammar`.
[<RequireQualifiedAccess>]
type CompiledConstraint =
    /// Bounded-depth acyclic strict JSON Schema (`1 <= maxDepth <= 24`).
    | StrictJsonSchema of schemaName: string * maxDepth: int * schema: JVal
    /// `llama.cpp` GBNF context-free grammar string.
    | GbnfGrammar of grammar: string
    /// `vLLM` and `SGLang` XGrammar EBNF grammar string.
    | XGrammar of grammar: string
    /// LLGuidance `TopLevelGrammar` Lark-JSON grammar string.
    | LlGuidance of grammar: string

/// Companion helpers for `CompiledConstraint`.
[<RequireQualifiedAccess>]
[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module CompiledConstraint =

    /// Wire `GrammarFormat` corresponding to `artifact`.
    let format (artifact: CompiledConstraint) : GrammarFormat =
        match artifact with
        | CompiledConstraint.StrictJsonSchema _ -> GrammarFormat.StrictJsonSchema
        | CompiledConstraint.GbnfGrammar _ -> GrammarFormat.Gbnf
        | CompiledConstraint.XGrammar _ -> GrammarFormat.XGrammar
        | CompiledConstraint.LlGuidance _ -> GrammarFormat.LlGuidance

    /// Project `artifact` directly to `Fuaran.AI.OutputConstraint`.
    let toOutputConstraint (artifact: CompiledConstraint) : OutputConstraint =
        match artifact with
        | CompiledConstraint.StrictJsonSchema(name, maxDepth, schema) ->
            OutputConstraint.StrictJsonSchema(name, maxDepth, schema)
        | CompiledConstraint.GbnfGrammar grammar -> OutputConstraint.GbnfGrammar grammar
        | CompiledConstraint.XGrammar grammar -> OutputConstraint.XGrammar grammar
        | CompiledConstraint.LlGuidance grammar -> OutputConstraint.LlGuidance grammar

/// Bounded-depth `Fuaran.Core.Idl` lowering specification for capability negotiation and wire emission.
type IdlConstraintSpec = {
    /// Logical schema or synthetic tool identifier (`[A-Za-z_][A-Za-z0-9_-]*`).
    SchemaName: string
    /// Checked `Fuaran.Core.Idl` vocabulary.
    Idl: CheckedIdl
    /// Vocabulary root production to compile.
    Root: StructuredRoot
    /// Runtime symbol-table bindings narrowing string or tag slots.
    Symbols: SymbolTable
    /// Maximum structural recursion depth (`1 <= MaxDepth <= 24`).
    MaxDepth: int
    /// Inter-token JSON whitespace mode for CFG outputs (`StandardJson` by default).
    Whitespace: WhitespaceMode
    /// Optional explicit format requirement; `None` negotiates deterministically against `ModelCapabilities` and fails closed when unsupported.
    RequiredFormat: GrammarFormat option
}

/// Companion constructors and modifiers for `IdlConstraintSpec`.
[<RequireQualifiedAccess>]
[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module IdlConstraintSpec =

    /// Default bounded-depth cap (`24`), aligned with `Fuaran.Core` wire depth limits.
    [<Literal>]
    let DefaultMaxDepth = 24

    /// Create a default `IdlConstraintSpec` with `MaxDepth = 24`, `SymbolTable.empty`, `WhitespaceMode.StandardJson`, and automatic fail-closed format negotiation.
    let create (schemaName: string) (checkedIdl: CheckedIdl) (root: StructuredRoot) : IdlConstraintSpec = {
        SchemaName = schemaName
        Idl = checkedIdl
        Root = root
        Symbols = SymbolTable.empty
        MaxDepth = DefaultMaxDepth
        Whitespace = WhitespaceMode.StandardJson
        RequiredFormat = None
    }

    let withSymbols (symbols: SymbolTable) (spec: IdlConstraintSpec) : IdlConstraintSpec = {
        spec with
            Symbols = symbols
    }

    let withSymbolMap (bindings: Map<string, string list>) (spec: IdlConstraintSpec) : IdlConstraintSpec = {
        spec with
            Symbols = SymbolTable.ofMapForIdl spec.Idl.Idl bindings
    }

    let withMaxDepth (maxDepth: int) (spec: IdlConstraintSpec) : IdlConstraintSpec = { spec with MaxDepth = maxDepth }

    let withWhitespace (whitespace: WhitespaceMode) (spec: IdlConstraintSpec) : IdlConstraintSpec = {
        spec with
            Whitespace = whitespace
    }

    let withRequiredFormat (format: GrammarFormat) (spec: IdlConstraintSpec) : IdlConstraintSpec = {
        spec with
            RequiredFormat = Some format
    }

/// Constraint input accepted by `Fuaran.AI.Structured` capability negotiation and wire builders.
[<RequireQualifiedAccess>]
type StructuredConstraint =
    /// Compile and negotiate from a checked `Fuaran.Core.Idl` vocabulary and runtime `SymbolTable`.
    | FromIdl of spec: IdlConstraintSpec
    /// Validate, check, compile, and negotiate from a raw `Fuaran.Core.Idl.Idl` declaration and runtime `SymbolTable`.
    | FromRawIdl of
        schemaName: string *
        rawIdl: Idl *
        root: StructuredRoot *
        symbols: SymbolTable *
        maxDepth: int *
        requiredFormat: GrammarFormat option
    /// Negotiate and carry a pre-compiled `CompiledConstraint` (such as an output of `Fuaran.Core.Idl.Grammar`).
    | Precompiled of artifact: CompiledConstraint
    /// Negotiate and carry a `vLLM` / `SGLang` top-level `"guided_json"` strict JSON Schema payload.
    | GuidedJson of schemaName: string * maxDepth: int * schema: JVal
    /// Negotiate and carry a `vLLM` / `SGLang` `"structural_tag"` strict JSON Schema wrapper.
    | StructuralTag of beginTag: string * endTag: string * maxDepth: int * schema: JVal

/// Typed fail-closed error returned prior to network egress or upon transport failure.
[<RequireQualifiedAccess>]
type StructuredError =
    /// Requested `maxDepth` lies outside `1 .. 24`.
    | InvalidMaxDepth of requested: int * maxSupported: int
    /// Raw `Fuaran.Core.Idl` vocabulary failed `Declare.check`.
    | VocabularyInvalid of detail: string
    /// Vocabulary root, symbol binding, or inhabitability check failed during grammar lowering.
    | GrammarCompilationFailed of detail: string
    /// Target `ModelCapabilities` does not support the required grammar format or recursion depth.
    | CapabilityRefused of modelId: string * surface: ApiSurface * requested: string * detail: string
    /// Vendor wire mapper rejected the request or schema dialect (for example open-key `TMap` under OpenAI strict mode).
    | WireBuildFailed of error: ProviderError
    /// Underlying provider completion or stream invocation returned a `ProviderError`.
    | ProviderCallFailed of error: ProviderError

/// Diagnostic formatting for `StructuredError`.
[<RequireQualifiedAccess>]
[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module StructuredError =

    /// Human-readable diagnostic summary of `error`.
    let toMessage (error: StructuredError) : string =
        match error with
        | StructuredError.InvalidMaxDepth(requested, maxSupported) ->
            sprintf "Invalid maxDepth %d: constrained decoding requires 1 <= maxDepth <= %d." requested maxSupported
        | StructuredError.VocabularyInvalid detail -> sprintf "Invalid IDL vocabulary: %s" detail
        | StructuredError.GrammarCompilationFailed detail -> sprintf "Grammar compilation failed: %s" detail
        | StructuredError.CapabilityRefused(modelId, surface, requested, detail) ->
            sprintf "Capability refused for model '%s' on %A (requested %s): %s" modelId surface requested detail
        | StructuredError.WireBuildFailed err -> sprintf "Wire request build failed: %s" (ProviderError.toMessage err)
        | StructuredError.ProviderCallFailed err -> sprintf "Provider call failed: %s" (ProviderError.toMessage err)

/// Result of fail-closed capability negotiation carrying the constrained `CallRequest`.
type NegotiatedConstraint = {
    /// Grammar or schema wire format selected for the target `ModelCapabilities`.
    SelectedFormat: GrammarFormat
    /// `OutputConstraint` attached to `CallOptions.ResponseSchema` (`None` when carried via forced `ToolSchema` or `guided_json`).
    AppliedConstraint: OutputConstraint option
    /// Forced tool identifier when `SelectedFormat = GrammarFormat.ToolSchema`.
    ForcedToolName: string option
    /// Optional top-level `"guided_json"` schema document for `vLLM` and `SGLang` `/v1/chat/completions`.
    GuidedJsonSchema: JDoc option
    /// Constrained `CallRequest` ready for `Fuaran.AI` vendor wire builders or `Fuaran.AI.Client`.
    Request: CallRequest
}

/// Typed outcome of decoding a non-streaming or streaming constrained model response.
/// Never throws exceptions and never performs heuristic partial-JSON repair.
[<RequireQualifiedAccess>]
type StructuredCallOutcome<'T> =
    /// Constrained output completed normally and decoded cleanly through the target domain's total `JDoc` decoder.
    | Decoded of value: 'T * rawPayload: JDoc * response: CallResponse
    /// Provider or model safety filter refused the request (`StopReason.ContentFilter` or explicit vendor `refusal` block).
    | ProviderRefusal of reason: StopReason * message: string option * response: CallResponse
    /// Generation hit the output token ceiling (`StopReason.MaxTokens`), returning raw un-repaired partial text.
    | TruncatedAtMaxTokens of partialText: string * usage: Usage option * response: CallResponse
    /// Generation completed normally, but JSON parsing or the target domain's `JDocDecoder<'T>` rejected the payload.
    | DecodeFailed of detail: string * rawText: string option * response: CallResponse
    /// Pre-egress capability negotiation, wire construction, or transport execution failed.
    | TransportOrCapabilityError of error: StructuredError
