// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

namespace Fuaran.AI.Structured

open Fuaran.Core
open Fuaran.Core.Idl

[<RequireQualifiedAccess>]
type internal StringScalarKind =
    | Int64
    | Decimal
    | Bytes
    | TimeOfDay
    | Duration
    | Hosted of HostedFormat

type internal IrProp = {
    Name: string
    Value: IrNode
    Required: bool
}

and [<RequireQualifiedAccess>] internal IrNode =
    | Empty
    | ConstJson of JVal
    | StringAny
    | StringEnum of string list
    | StringScalar of StringScalarKind
    | Int32
    | Float
    | FloatNumericOnly
    | Bool
    | Array of item: IrNode * minItems: int * unique: bool
    | Tuple of items: IrNode list
    | MapObject of value: IrNode
    | Object of props: IrProp list
    | Alt of branches: IrNode list
    | Ref of defName: string

type internal LoweredGrammar = {
    MaxDepth: int
    Whitespace: WhitespaceMode
    Defs: (string * IrNode) list
    Root: IrNode
}

/// Pure, total, bounded-depth (`1 <= D <= 24`) grammar and strict JSON Schema compiler over `Fuaran.Core.Idl`.
[<RequireQualifiedAccess>]
module IdlCompiler =

    /// Validate a raw `Idl` declaration via `Declare.check`.
    let checkIdl (raw: Idl) : Result<CheckedIdl, StructuredError> =
        match Declare.check raw with
        | Ok admitted -> Ok admitted
        | Error faults ->
            let msg = faults |> List.map VocabularyFault.describe |> String.concat "; "
            Error(StructuredError.VocabularyInvalid msg)

    let private tryEnum (idl: Idl) (name: string) =
        idl.Enums |> List.tryFind (fun e -> e.Name = name)

    let private tryUnion (idl: Idl) (name: string) =
        idl.Unions |> List.tryFind (fun u -> u.Name = name)

    let private tryRecord (idl: Idl) (name: string) =
        idl.Records |> List.tryFind (fun r -> r.Name = name)

    let private tryKind (idl: Idl) (tag: string) =
        idl.Kinds |> List.tryFind (fun k -> k.Tag = tag)

    let private tryOp (idl: Idl) (tag: string) =
        idl.Ops |> List.tryFind (fun o -> o.Tag = tag)

    let private encodeIdlValuePublic (idl: Idl) (fieldType: IdlType) (value: IdlValue) : Result<JVal, StructuredError> =
        let synthField: IdlField = {
            Name = "__v"
            Type = fieldType
            Opt = Required
            Aliases = []
            Presence = None
            Annotations = Annotations.Empty
            Keyed = false
        }

        let synthKind: IdlKind = {
            Tag = "__grammar_synth__"
            Category = "synth"
            Fields = [ synthField ]
            Annotations = Annotations.Empty
        }

        let tmpIdl = {
            idl with
                Kinds = synthKind :: idl.Kinds
                NodeFields = []
                Wire = {
                    idl.Wire with
                        NodeEnvelope = NodeEnvelopeShape.NestedKind
                }
        }

        match Encode.encodeNode tmpIdl "0" "__grammar_synth__" [ "__v", value ] with
        | Error msg -> Error(StructuredError.GrammarCompilationFailed msg)
        | Ok(JObj outer) ->
            match outer |> List.tryFind (fun (k, _) -> k = "kind") with
            | Some(_, JObj inner) ->
                match inner |> List.tryFind (fun (k, _) -> k = "__v") with
                | Some(_, jv) -> Ok jv
                | None -> Error(StructuredError.GrammarCompilationFailed "synthesised value omitted on wire")
            | _ -> Error(StructuredError.GrammarCompilationFailed "unexpected synthetic node layout")
        | Ok _ -> Error(StructuredError.GrammarCompilationFailed "unexpected synthetic node JVal")

    let rec private typeSlug (t: IdlType) : string =
        let sanitize (s: string) =
            s.ToCharArray()
            |> Array.map (fun c ->
                if (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') then
                    string c
                else
                    "_")
            |> String.concat ""

        let withArgs (head: string) (args: IdlType list) =
            match args with
            | [] -> sanitize head
            | _ -> sanitize head + "__" + (args |> List.map typeSlug |> String.concat "_")

        match t with
        | TStr -> "str"
        | TInt -> "int"
        | TBool -> "bool"
        | TFloat -> "float"
        | TInt64 -> "int64"
        | TDecimal -> "decimal"
        | TBytes -> "bytes"
        | TTimeOfDay -> "timeOfDay"
        | TDuration -> "duration"
        | TEnum n -> "E_" + sanitize n
        | TUnion(n, args) -> "U_" + withArgs n args
        | TRecord(n, args) -> "R_" + withArgs n args
        | TNode -> "Node"
        | TKind -> "NodeKind"
        | TOp -> "TreeOp"
        | TList inner -> "L_" + typeSlug inner
        | TMap vt -> "M_" + typeSlug vt
        | TTuple xs -> "T_" + (xs |> List.map typeSlug |> String.concat "_")
        | TSet inner -> "S_" + typeSlug inner
        | TKeyedMap(k, v) -> "KM_" + typeSlug k + "_" + typeSlug v
        | THosted hc ->
            match hc.Format, hc.Wire with
            | Some fmt, _ -> "H_" + sanitize (HostedFormat.name fmt)
            | None, Some w -> "HW_" + typeSlug w
            | None, None -> "H_json"
        | TJson -> "JsonValue"
        | TVar v -> "V_" + sanitize v
        | TClosure
        | TFn _ -> "closure"
        | TOpaque -> "opaque"

    let private scopeLabel (scope: SymbolScope) : string =
        match scope with
        | SymbolScope.Field(o, f) -> sprintf "field '%s.%s'" o f
        | SymbolScope.AnyField f -> sprintf "any-field '%s'" f
        | SymbolScope.EnumCases e -> sprintf "enum '%s'" e
        | SymbolScope.UnionCases u -> sprintf "union '%s'" u
        | SymbolScope.Kinds -> "kinds"
        | SymbolScope.Ops -> "ops"

    let private ownerHasField (idl: Idl) (owner: string) (field: string) : bool =
        let dot = owner.IndexOf '.'

        if dot > 0 then
            let left = owner.Substring(0, dot)
            let right = owner.Substring(dot + 1)

            let unionMatch =
                match tryUnion idl left with
                | Some u ->
                    u.Cases
                    |> List.exists (fun c ->
                        (c.Tag = right || u.WireTagOf c.Tag = right)
                        && c.Fields |> List.exists (fun f -> f.Name = field))
                | None -> false

            let contractMatch =
                idl.Contracts
                |> List.exists (fun c ->
                    c.Name = left
                    && c.Methods
                       |> List.exists (fun m -> m.Id = right && m.Arguments |> List.exists (fun a -> a.Name = field)))

            unionMatch || contractMatch
        elif owner = "Node" then
            idl.NodeFields |> List.exists (fun f -> f.Name = field)
        else
            (tryKind idl owner
             |> Option.exists (fun k -> k.Fields |> List.exists (fun f -> f.Name = field)))
            || (tryOp idl owner
                |> Option.exists (fun o -> o.Fields |> List.exists (fun f -> f.Name = field)))
            || (tryRecord idl owner
                |> Option.exists (fun r -> r.Fields |> List.exists (fun f -> f.Name = field)))

    let private validateSymbols (idl: Idl) (table: SymbolTable) : Result<unit, StructuredError> =
        let entries = Map.toList table.Entries

        let rec loop =
            function
            | [] -> Ok()
            | (scope, syms) :: rest ->
                let lbl = scopeLabel scope

                match syms |> List.tryFind (fun s -> isNull s || not (SourceLit.isWellFormed s)) with
                | Some _ ->
                    Error(
                        StructuredError.GrammarCompilationFailed(
                            sprintf "ill-formed symbol in %s: contains null or unpaired UTF-16 surrogate" lbl
                        )
                    )
                | None ->
                    match scope with
                    | SymbolScope.EnumCases eName ->
                        match tryEnum idl eName with
                        | None ->
                            Error(
                                StructuredError.GrammarCompilationFailed(sprintf "unknown enum '%s' in symbols" eName)
                            )
                        | Some e ->
                            match syms |> List.tryFind (fun s -> not (List.contains s e.WireCases)) with
                            | Some bad ->
                                Error(
                                    StructuredError.GrammarCompilationFailed(
                                        sprintf "symbol '%s' is not declared in %s" bad lbl
                                    )
                                )
                            | None -> loop rest
                    | SymbolScope.UnionCases uName ->
                        match tryUnion idl uName with
                        | None ->
                            Error(
                                StructuredError.GrammarCompilationFailed(sprintf "unknown union '%s' in symbols" uName)
                            )
                        | Some u ->
                            let declared = u.Cases |> List.map (fun c -> u.WireTagOf c.Tag) |> Set.ofList

                            match syms |> List.tryFind (fun s -> not (declared.Contains s)) with
                            | Some bad ->
                                Error(
                                    StructuredError.GrammarCompilationFailed(
                                        sprintf "symbol '%s' is not declared in %s" bad lbl
                                    )
                                )
                            | None -> loop rest
                    | SymbolScope.Kinds ->
                        let declared = idl.Kinds |> List.map _.Tag |> Set.ofList

                        match syms |> List.tryFind (fun s -> not (declared.Contains s)) with
                        | Some bad ->
                            Error(
                                StructuredError.GrammarCompilationFailed(
                                    sprintf "symbol '%s' is not declared in kinds" bad
                                )
                            )
                        | None -> loop rest
                    | SymbolScope.Ops ->
                        let declared = idl.Ops |> List.map _.Tag |> Set.ofList

                        match syms |> List.tryFind (fun s -> not (declared.Contains s)) with
                        | Some bad ->
                            Error(
                                StructuredError.GrammarCompilationFailed(
                                    sprintf "symbol '%s' is not declared in ops" bad
                                )
                            )
                        | None -> loop rest
                    | SymbolScope.Field(owner, field) ->
                        if ownerHasField idl owner field then
                            loop rest
                        else
                            Error(
                                StructuredError.GrammarCompilationFailed(
                                    sprintf "unknown field scope '%s.%s'" owner field
                                )
                            )
                    | SymbolScope.AnyField _ -> loop rest

        loop entries

    let private defKeyOfType (idl: Idl) (t: IdlType) : string option =
        match t with
        | TNode -> Some "Node"
        | TKind -> Some "NodeKind"
        | TOp -> Some "TreeOp"
        | TJson -> Some "JsonValue"
        | TUnion _ -> Some(typeSlug t)
        | TRecord(name, _) ->
            match tryRecord idl name with
            | Some r when r.Inline -> None
            | _ -> Some(typeSlug t)
        | _ -> None

    let rec private directTypeDeps (idl: Idl) (t: IdlType) : string list =
        match t with
        | TNode -> [ "Node" ]
        | TKind -> [ "NodeKind" ]
        | TOp -> [ "TreeOp" ]
        | TJson -> [ "JsonValue" ]
        | TUnion _ -> [ typeSlug t ]
        | TRecord(name, args) ->
            match tryRecord idl name with
            | Some r when r.Inline ->
                match TypeParams.bindRecord r args with
                | Some subst ->
                    r.Fields
                    |> List.filter (fun f -> f.Opt <> HostOnly)
                    |> List.collect (fun f -> directTypeDeps idl (TypeParams.substitute subst f.Type))
                | None -> []
            | _ -> [ typeSlug t ]
        | TList inner
        | TMap inner
        | TSet inner -> directTypeDeps idl inner
        | TTuple xs -> xs |> List.collect (directTypeDeps idl)
        | TKeyedMap(k, v) -> directTypeDeps idl k @ directTypeDeps idl v
        | THosted hc ->
            match hc.Format, hc.Wire with
            | Some _, _ -> []
            | None, Some w -> directTypeDeps idl w
            | None, None -> [ "JsonValue" ]
        | _ -> []

    let private defChildren (idl: Idl) (t: IdlType) : string list =
        match t with
        | TNode ->
            let kindFields =
                idl.Kinds
                |> List.collect (fun k ->
                    k.Fields
                    |> List.filter (fun f -> f.Opt <> HostOnly)
                    |> List.collect (fun f -> directTypeDeps idl f.Type))

            let envFields =
                idl.NodeFields
                |> List.filter (fun f -> f.Opt <> HostOnly)
                |> List.collect (fun f -> directTypeDeps idl f.Type)

            (kindFields @ envFields) |> List.distinct
        | TKind ->
            idl.Kinds
            |> List.collect (fun k ->
                k.Fields
                |> List.filter (fun f -> f.Opt <> HostOnly)
                |> List.collect (fun f -> directTypeDeps idl f.Type))
            |> List.distinct
        | TOp ->
            idl.Ops
            |> List.collect (fun o ->
                o.Fields
                |> List.filter (fun f -> f.Opt <> HostOnly)
                |> List.collect (fun f -> directTypeDeps idl f.Type))
            |> List.distinct
        | TJson -> [ "JsonValue" ]
        | TUnion(name, args) ->
            match tryUnion idl name with
            | None -> []
            | Some u ->
                match TypeParams.bind u args with
                | None -> []
                | Some subst ->
                    u.Cases
                    |> List.collect (fun c ->
                        c.Fields
                        |> List.filter (fun f -> f.Opt <> HostOnly)
                        |> List.collect (fun f -> directTypeDeps idl (TypeParams.substitute subst f.Type)))
                    |> List.distinct
        | TRecord(name, args) ->
            match tryRecord idl name with
            | None -> []
            | Some r ->
                match TypeParams.bindRecord r args with
                | None -> []
                | Some subst ->
                    r.Fields
                    |> List.filter (fun f -> f.Opt <> HostOnly)
                    |> List.collect (fun f -> directTypeDeps idl (TypeParams.substitute subst f.Type))
                    |> List.distinct
        | _ -> []

    type private GraphInfo = {
        RecursiveKeys: Set<string>
        DepthDependentKeys: Set<string>
    }

    let private analyzeRecursion (idl: Idl) (seedTypes: IdlType list) : GraphInfo =
        let mutable adj: Map<string, string list> = Map.empty
        let mutable seenInlineRecords: Set<string> = Set.empty

        let rec discoverType (t: IdlType) =
            match t with
            | TNode
            | TKind
            | TOp
            | TJson
            | TUnion _ -> discoverDef t
            | TRecord(name, args) ->
                match tryRecord idl name with
                | Some r when r.Inline ->
                    let slug = typeSlug t

                    if not (seenInlineRecords.Contains slug) then
                        seenInlineRecords <- seenInlineRecords.Add slug

                        match TypeParams.bindRecord r args with
                        | Some subst ->
                            for f in r.Fields do
                                if f.Opt <> HostOnly then
                                    discoverType (TypeParams.substitute subst f.Type)
                        | None -> ()
                | _ -> discoverDef t
            | TList inner
            | TMap inner
            | TSet inner -> discoverType inner
            | TTuple xs -> List.iter discoverType xs
            | TKeyedMap(k, v) ->
                discoverType k
                discoverType v
            | THosted hc ->
                match hc.Format, hc.Wire with
                | Some _, _ -> ()
                | None, Some w -> discoverType w
                | None, None -> discoverDef TJson
            | _ -> ()

        and discoverDef (t: IdlType) =
            match defKeyOfType idl t with
            | None -> ()
            | Some key ->
                if not (adj.ContainsKey key) then
                    let children = defChildren idl t
                    adj <- Map.add key children adj

                    match t with
                    | TNode
                    | TKind ->
                        for k in idl.Kinds do
                            for f in k.Fields do
                                if f.Opt <> HostOnly then
                                    discoverType f.Type

                        for f in idl.NodeFields do
                            if f.Opt <> HostOnly then
                                discoverType f.Type
                    | TOp ->
                        for o in idl.Ops do
                            for f in o.Fields do
                                if f.Opt <> HostOnly then
                                    discoverType f.Type
                    | TUnion(name, args) ->
                        match tryUnion idl name with
                        | Some u ->
                            match TypeParams.bind u args with
                            | Some subst ->
                                for c in u.Cases do
                                    for f in c.Fields do
                                        if f.Opt <> HostOnly then
                                            discoverType (TypeParams.substitute subst f.Type)
                            | None -> ()
                        | None -> ()
                    | TRecord(name, args) ->
                        match tryRecord idl name with
                        | Some r ->
                            match TypeParams.bindRecord r args with
                            | Some subst ->
                                for f in r.Fields do
                                    if f.Opt <> HostOnly then
                                        discoverType (TypeParams.substitute subst f.Type)
                            | None -> ()
                        | None -> ()
                    | _ -> ()

        for st in seedTypes do
            discoverType st

        let canReachInAtLeastOneStep (start: string) (goal: string) : bool =
            let rec dfs (visited: Set<string>) (frontier: string list) =
                match frontier with
                | [] -> false
                | x :: rest ->
                    if x = goal then
                        true
                    elif visited.Contains x then
                        dfs visited rest
                    else
                        let nexts = Map.tryFind x adj |> Option.defaultValue []
                        dfs (visited.Add x) (nexts @ rest)

            let initial = Map.tryFind start adj |> Option.defaultValue []
            dfs Set.empty initial

        let allKeys = adj |> Map.toList |> List.map fst

        let recursiveKeys =
            allKeys
            |> List.filter (fun k -> k = "JsonValue" || canReachInAtLeastOneStep k k)
            |> Set.ofList

        let reachesRecursive (start: string) : bool =
            recursiveKeys.Contains start
            || (recursiveKeys |> Set.exists (fun rk -> canReachInAtLeastOneStep start rk))

        let depthDependent = allKeys |> List.filter reachesRecursive |> Set.ofList

        {
            RecursiveKeys = recursiveKeys
            DepthDependentKeys = depthDependent
        }

    let rec private simplify (node: IrNode) : IrNode =
        match node with
        | IrNode.Empty -> IrNode.Empty
        | IrNode.StringEnum [] -> IrNode.Empty
        | IrNode.StringEnum [ single ] -> IrNode.ConstJson(JStr single)
        | IrNode.StringEnum xs -> IrNode.StringEnum xs
        | IrNode.Tuple items ->
            let sItems = items |> List.map simplify

            if sItems |> List.exists (fun x -> x = IrNode.Empty) then
                IrNode.Empty
            else
                IrNode.Tuple sItems
        | IrNode.Array(item, minItems, unique) ->
            match simplify item with
            | IrNode.Empty -> if minItems > 0 then IrNode.Empty else IrNode.Tuple []
            | sItem -> IrNode.Array(sItem, minItems, unique)
        | IrNode.MapObject value ->
            match simplify value with
            | IrNode.Empty -> IrNode.Object []
            | sVal -> IrNode.MapObject sVal
        | IrNode.Object props ->
            let simplifiedProps =
                props |> List.map (fun p -> { p with Value = simplify p.Value })

            if simplifiedProps |> List.exists (fun p -> p.Required && p.Value = IrNode.Empty) then
                IrNode.Empty
            else
                IrNode.Object(simplifiedProps |> List.filter (fun p -> p.Value <> IrNode.Empty))
        | IrNode.Alt branches ->
            let flat =
                branches
                |> List.map simplify
                |> List.collect (function
                    | IrNode.Empty -> []
                    | IrNode.Alt inner -> inner
                    | other -> [ other ])

            match flat with
            | [] -> IrNode.Empty
            | [ single ] -> single
            | many -> IrNode.Alt many
        | other -> other

    let private orderProps (keyOrder: KeyOrder) (props: IrProp list) : IrProp list =
        match keyOrder with
        | KeyOrder.Declared -> props
        | KeyOrder.Sorted -> props |> List.sortWith (fun a b -> ScalarText.compare a.Name b.Name)

    let private keyedRoster (u: IdlUnion) : string list =
        u.Cases
        |> List.collect (fun c -> c.Fields |> List.filter (fun f -> f.Opt <> HostOnly) |> List.map _.Name)
        |> List.distinct

    type private LowerCtx = {
        Idl: Idl
        Symbols: SymbolTable
        Graph: GraphInfo
        mutable Memo: Map<string, IrNode>
        OrderedDefs: ResizeArray<string * IrNode>
    }

    let private lookupFieldSymbols
        (symbols: SymbolTable)
        (ownerKeys: string list)
        (fieldName: string)
        : string list option =
        let specific =
            ownerKeys
            |> List.tryPick (fun ok -> Map.tryFind (SymbolScope.Field(ok, fieldName)) symbols.Entries)

        match specific with
        | Some s -> Some s
        | None -> Map.tryFind (SymbolScope.AnyField fieldName) symbols.Entries

    let private admittedEnumCases (symbols: SymbolTable) (e: IdlEnum) (fieldFilter: string list option) : string list =
        let byEnum =
            match Map.tryFind (SymbolScope.EnumCases e.Name) symbols.Entries with
            | Some allowed ->
                let s = Set.ofList allowed
                e.WireCases |> List.filter s.Contains
            | None -> e.WireCases

        match fieldFilter with
        | Some allowed ->
            let s = Set.ofList allowed
            byEnum |> List.filter s.Contains
        | None -> byEnum

    let private admittedUnionCases (symbols: SymbolTable) (u: IdlUnion) : IdlUnionCase list =
        match Map.tryFind (SymbolScope.UnionCases u.Name) symbols.Entries with
        | None -> u.Cases
        | Some allowed ->
            let s = Set.ofList allowed
            u.Cases |> List.filter (fun c -> s.Contains(u.WireTagOf c.Tag))

    let private admittedKinds (symbols: SymbolTable) (idl: Idl) : IdlKind list =
        match Map.tryFind SymbolScope.Kinds symbols.Entries with
        | None -> idl.Kinds
        | Some allowed ->
            let s = Set.ofList allowed
            idl.Kinds |> List.filter (fun k -> s.Contains k.Tag)

    let private admittedOps (symbols: SymbolTable) (idl: Idl) : IdlKind list =
        match Map.tryFind SymbolScope.Ops symbols.Entries with
        | None -> idl.Ops
        | Some allowed ->
            let s = Set.ofList allowed
            idl.Ops |> List.filter (fun o -> s.Contains o.Tag)

    let rec private lowerMemoDef
        (ctx: LowerCtx)
        (baseKey: string)
        (depth: int)
        (computeBody: int -> Result<IrNode, StructuredError>)
        : Result<IrNode, StructuredError> =
        let isRec = ctx.Graph.RecursiveKeys.Contains baseKey
        let isDepthDep = ctx.Graph.DepthDependentKeys.Contains baseKey

        if isRec && depth <= 0 then
            Ok IrNode.Empty
        else
            let defName =
                if isDepthDep then
                    sprintf "%s__d%d" baseKey depth
                else
                    baseKey

            match Map.tryFind defName ctx.Memo with
            | Some cached -> Ok cached
            | None ->
                let nextDepth = if isRec then depth - 1 else depth

                match computeBody nextDepth with
                | Error e -> Error e
                | Ok rawBody ->
                    let body = simplify rawBody

                    if body = IrNode.Empty then
                        ctx.Memo <- Map.add defName IrNode.Empty ctx.Memo
                        Ok IrNode.Empty
                    else
                        ctx.OrderedDefs.Add(defName, body)
                        let refNode = IrNode.Ref defName
                        ctx.Memo <- Map.add defName refNode ctx.Memo
                        Ok refNode

    and private lowerType
        (ctx: LowerCtx)
        (depth: int)
        (fieldSymbolFilter: string list option)
        (minListItems: int)
        (t: IdlType)
        : Result<IrNode, StructuredError> =
        let idl = ctx.Idl

        match t with
        | TStr ->
            match fieldSymbolFilter with
            | None -> Ok IrNode.StringAny
            | Some allowed -> Ok(simplify (IrNode.StringEnum allowed))
        | TInt -> Ok IrNode.Int32
        | TBool -> Ok IrNode.Bool
        | TFloat -> Ok IrNode.Float
        | TInt64 -> Ok(IrNode.StringScalar StringScalarKind.Int64)
        | TDecimal -> Ok(IrNode.StringScalar StringScalarKind.Decimal)
        | TBytes -> Ok(IrNode.StringScalar StringScalarKind.Bytes)
        | TTimeOfDay -> Ok(IrNode.StringScalar StringScalarKind.TimeOfDay)
        | TDuration -> Ok(IrNode.StringScalar StringScalarKind.Duration)
        | TClosure
        | TFn _ -> Ok(IrNode.ConstJson(JStr "<closure>"))
        | TOpaque -> Ok(IrNode.ConstJson(JStr "<opaque>"))
        | TVar name -> Error(StructuredError.GrammarCompilationFailed(sprintf "unbound type parameter '%s'" name))
        | TEnum eName ->
            match tryEnum idl eName with
            | None -> Error(StructuredError.GrammarCompilationFailed(sprintf "unknown enum '%s'" eName))
            | Some e ->
                let cases = admittedEnumCases ctx.Symbols e fieldSymbolFilter

                match fieldSymbolFilter, Map.tryFind (SymbolScope.EnumCases eName) ctx.Symbols.Entries with
                | None, None -> lowerMemoDef ctx (typeSlug t) depth (fun _ -> Ok(IrNode.StringEnum cases))
                | _ -> Ok(simplify (IrNode.StringEnum cases))
        | TList inner ->
            let elemFilter =
                match inner with
                | TStr
                | TEnum _ -> fieldSymbolFilter
                | _ -> None

            lowerType ctx depth elemFilter 0 inner
            |> Result.map (fun item -> simplify (IrNode.Array(item, minListItems, false)))
        | TSet inner ->
            let elemFilter =
                match inner with
                | TStr
                | TEnum _ -> fieldSymbolFilter
                | _ -> None

            lowerType ctx depth elemFilter 0 inner
            |> Result.map (fun item -> simplify (IrNode.Array(item, 0, true)))
        | TTuple components ->
            let rec go acc =
                function
                | [] -> Ok(simplify (IrNode.Tuple(List.rev acc)))
                | c :: rest ->
                    match lowerType ctx depth None 0 c with
                    | Error e -> Error e
                    | Ok node -> go (node :: acc) rest

            go [] components
        | TKeyedMap(k, v) ->
            match lowerType ctx depth None 0 k, lowerType ctx depth None 0 v with
            | Error e, _
            | _, Error e -> Error e
            | Ok kn, Ok vn ->
                let pair = simplify (IrNode.Tuple [ kn; vn ])
                Ok(simplify (IrNode.Array(pair, 0, false)))
        | TMap vt ->
            lowerType ctx depth None 0 vt
            |> Result.map (fun vNode -> simplify (IrNode.MapObject vNode))
        | THosted hc ->
            match hc.Format, hc.Wire with
            | Some fmt, _ -> Ok(IrNode.StringScalar(StringScalarKind.Hosted fmt))
            | None, Some w -> lowerType ctx depth fieldSymbolFilter 0 w
            | None, None -> lowerJsonValue ctx (max 1 depth)
        | TJson -> lowerJsonValue ctx (max 1 depth)
        | TNode -> lowerMemoDef ctx "Node" depth (fun nextDepth -> lowerNodeBody ctx nextDepth)
        | TKind ->
            lowerMemoDef ctx "NodeKind" depth (fun nextDepth ->
                lowerKindsTagged ctx nextDepth (admittedKinds ctx.Symbols idl))
        | TOp ->
            lowerMemoDef ctx "TreeOp" depth (fun nextDepth ->
                lowerKindsTagged ctx nextDepth (admittedOps ctx.Symbols idl))
        | TRecord(rName, args) ->
            match tryRecord idl rName with
            | None -> Error(StructuredError.GrammarCompilationFailed(sprintf "unknown record '%s'" rName))
            | Some r ->
                match TypeParams.bindRecord r args with
                | None ->
                    Error(
                        StructuredError.GrammarCompilationFailed(
                            sprintf "record '%s' expects %d type arguments, got %d" rName r.Params.Length args.Length
                        )
                    )
                | Some subst ->
                    let instFields =
                        r.Fields
                        |> List.map (fun f -> {
                            f with
                                Type = TypeParams.substitute subst f.Type
                        })

                    if r.Inline then
                        lowerObject ctx depth [ r.Name ] [] instFields
                    else
                        lowerMemoDef ctx (typeSlug t) depth (fun nextDepth ->
                            lowerObject ctx nextDepth [ r.Name ] [] instFields)
        | TUnion(uName, args) ->
            match tryUnion idl uName with
            | None -> Error(StructuredError.GrammarCompilationFailed(sprintf "unknown union '%s'" uName))
            | Some u ->
                match TypeParams.bind u args with
                | None ->
                    Error(
                        StructuredError.GrammarCompilationFailed(
                            sprintf "union '%s' expects %d type arguments, got %d" uName u.Params.Length args.Length
                        )
                    )
                | Some subst ->
                    lowerMemoDef ctx (typeSlug t) depth (fun nextDepth -> lowerUnionBody ctx nextDepth u subst)

    and private lowerJsonValue (ctx: LowerCtx) (jsonDepth: int) : Result<IrNode, StructuredError> =
        let capped = min jsonDepth 6
        let defName = sprintf "JsonValue__d%d" capped

        match Map.tryFind defName ctx.Memo with
        | Some cached -> Ok cached
        | None ->
            let scalars = [ IrNode.StringAny; IrNode.FloatNumericOnly; IrNode.Bool ]

            let bodyRes =
                if capped <= 1 then
                    Ok(IrNode.Alt(scalars @ [ IrNode.Tuple []; IrNode.Object [] ]))
                else
                    match lowerJsonValue ctx (capped - 1) with
                    | Error e -> Error e
                    | Ok child -> Ok(IrNode.Alt(scalars @ [ IrNode.Array(child, 0, false); IrNode.MapObject child ]))

            match bodyRes with
            | Error e -> Error e
            | Ok raw ->
                let body = simplify raw
                ctx.OrderedDefs.Add(defName, body)
                let refNode = IrNode.Ref defName
                ctx.Memo <- Map.add defName refNode ctx.Memo
                Ok refNode

    and private expandFields
        (ctx: LowerCtx)
        (depth: int)
        (ownerKeys: string list)
        (fields: IdlField list)
        : Result<IrProp list list, StructuredError> =
        let idl = ctx.Idl

        let combineChoices (accChoices: IrProp list list) (fieldChoices: IrProp list list) : IrProp list list = [
            for prefix in accChoices do
                for suffix in fieldChoices do
                    yield prefix @ suffix
        ]

        let rec walk (acc: IrProp list list) (remaining: IdlField list) : Result<IrProp list list, StructuredError> =
            match remaining with
            | [] -> Ok acc
            | f :: rest when f.Opt = HostOnly -> walk acc rest
            | f :: rest ->
                let isRequired = (f.Opt = Required)

                let minList =
                    match f.Presence with
                    | Some WhenNonEmpty -> 1
                    | _ -> 0

                match f.Type with
                | TRecord(rName, args) when (tryRecord idl rName |> Option.exists _.Inline) ->
                    let r = (tryRecord idl rName).Value

                    match TypeParams.bindRecord r args with
                    | None ->
                        Error(
                            StructuredError.GrammarCompilationFailed(
                                sprintf
                                    "inline record '%s' expects %d type arguments, got %d"
                                    rName
                                    r.Params.Length
                                    args.Length
                            )
                        )
                    | Some subst ->
                        let rFields =
                            r.Fields
                            |> List.map (fun rf -> {
                                rf with
                                    Type = TypeParams.substitute subst rf.Type
                            })

                        match expandFields ctx depth (r.Name :: ownerKeys) rFields with
                        | Error e -> Error e
                        | Ok rChoices ->
                            let adjusted =
                                if isRequired then
                                    rChoices
                                else
                                    let hasReq = rChoices |> List.exists (List.exists _.Required)
                                    if hasReq then [] :: rChoices else rChoices

                            walk (combineChoices acc adjusted) rest
                | TUnion(uName, args) when
                    (tryUnion idl uName
                     |> Option.exists (fun u ->
                         match u.Discrimination with
                         | UnionDiscrimination.ByPresence _ -> true
                         | UnionDiscrimination.Tagged -> false))
                    ->
                    let u = (tryUnion idl uName).Value

                    match u.Discrimination, TypeParams.bind u args with
                    | _, None ->
                        Error(
                            StructuredError.GrammarCompilationFailed(
                                sprintf "union '%s' expects %d type arguments, got %d" uName u.Params.Length args.Length
                            )
                        )
                    | UnionDiscrimination.ByPresence keyed, Some subst ->
                        match expandKeyedUnionChoices ctx depth u subst keyed with
                        | Error e -> Error e
                        | Ok casePropLists ->
                            let withOptionalAbsence = if isRequired then casePropLists else [] :: casePropLists

                            if List.isEmpty withOptionalAbsence then
                                Ok []
                            else
                                walk (combineChoices acc withOptionalAbsence) rest
                    | UnionDiscrimination.Tagged, _ -> Ok []
                | _ ->
                    let symFilter = lookupFieldSymbols ctx.Symbols ownerKeys f.Name

                    match lowerType ctx depth symFilter minList f.Type with
                    | Error e -> Error e
                    | Ok valNode ->
                        let prop = {
                            Name = f.Name
                            Value = valNode
                            Required = isRequired
                        }

                        walk (combineChoices acc [ [ prop ] ]) rest

        walk [ [] ] fields

    and private expandKeyedUnionChoices
        (ctx: LowerCtx)
        (depth: int)
        (u: IdlUnion)
        (subst: Map<string, IdlType>)
        (keyed: KeyedCase list)
        : Result<IrProp list list, StructuredError> =
        let idl = ctx.Idl
        let admitted = admittedUnionCases ctx.Symbols u |> List.map _.Tag |> Set.ofList
        let roster = keyedRoster u

        let rec loopCases acc =
            function
            | [] -> Ok(List.rev acc)
            | (kc: KeyedCase) :: rest when not (admitted.Contains kc.Case) -> loopCases acc rest
            | (kc: KeyedCase) :: rest ->
                match u.Cases |> List.tryFind (fun c -> c.Tag = kc.Case) with
                | None ->
                    Error(
                        StructuredError.GrammarCompilationFailed(
                            sprintf "unknown keyed union case '%s.%s'" u.Name kc.Case
                        )
                    )
                | Some c ->
                    let cFields =
                        c.Fields
                        |> List.map (fun f -> {
                            f with
                                Type = TypeParams.substitute subst f.Type
                        })

                    let caseOwners = [ u.Name + "." + c.Tag; u.Name + "." + u.WireTagOf c.Tag ]

                    match expandFields ctx depth caseOwners cFields with
                    | Error e -> Error e
                    | Ok ownChoices ->
                        let rec synthLoop sAcc =
                            function
                            | [] -> Ok(List.rev sAcc)
                            | (sName, sVal) :: sRest ->
                                let declFieldOpt =
                                    u.Cases
                                    |> List.tryPick (fun uc -> uc.Fields |> List.tryFind (fun uf -> uf.Name = sName))

                                match declFieldOpt with
                                | None ->
                                    Error(
                                        StructuredError.GrammarCompilationFailed(
                                            sprintf "unknown synthesised field '%s.%s'" u.Name sName
                                        )
                                    )
                                | Some df ->
                                    let sType = TypeParams.substitute subst df.Type

                                    match encodeIdlValuePublic idl sType sVal with
                                    | Error e -> Error e
                                    | Ok jv ->
                                        let sp = {
                                            Name = sName
                                            Value = IrNode.ConstJson jv
                                            Required = true
                                        }

                                        synthLoop (sp :: sAcc) sRest

                        match synthLoop [] kc.Synthesised with
                        | Error e -> Error e
                        | Ok synthProps ->
                            let merged =
                                ownChoices
                                |> List.choose (fun own ->
                                    let all = own @ synthProps

                                    let ordered =
                                        roster |> List.choose (fun n -> all |> List.tryFind (fun p -> p.Name = n))

                                    match simplify (IrNode.Object ordered) with
                                    | IrNode.Object kept -> Some kept
                                    | _ -> None)

                            loopCases (List.rev merged @ acc) rest

        loopCases [] keyed

    and private lowerObject
        (ctx: LowerCtx)
        (depth: int)
        (ownerKeys: string list)
        (leadingProps: IrProp list)
        (fields: IdlField list)
        : Result<IrNode, StructuredError> =
        match expandFields ctx depth ownerKeys fields with
        | Error e -> Error e
        | Ok propChoices ->
            let branches =
                propChoices
                |> List.map (fun ps ->
                    let ordered = orderProps ctx.Idl.Wire.KeyOrder (leadingProps @ ps)
                    IrNode.Object ordered)

            Ok(simplify (IrNode.Alt branches))

    and private lowerUnionBody
        (ctx: LowerCtx)
        (depth: int)
        (u: IdlUnion)
        (subst: Map<string, IdlType>)
        : Result<IrNode, StructuredError> =
        let idl = ctx.Idl

        match u.Discrimination with
        | UnionDiscrimination.ByPresence keyed ->
            match expandKeyedUnionChoices ctx depth u subst keyed with
            | Error e -> Error e
            | Ok propLists ->
                let objs =
                    propLists |> List.map (fun ps -> IrNode.Object(orderProps idl.Wire.KeyOrder ps))

                Ok(simplify (IrNode.Alt objs))
        | UnionDiscrimination.Tagged ->
            let cases = admittedUnionCases ctx.Symbols u
            let transparentTag = TransparentUnion.tag idl.Harden u

            let rec loop acc =
                function
                | [] -> Ok(List.rev acc)
                | (c: IdlUnionCase) :: rest ->
                    let wireTag = u.WireTagOf c.Tag

                    let cFields =
                        c.Fields
                        |> List.map (fun f -> {
                            f with
                                Type = TypeParams.substitute subst f.Type
                        })

                    let discProp = {
                        Name = idl.Wire.Discriminator
                        Value = IrNode.ConstJson(JStr wireTag)
                        Required = true
                    }

                    let owners = [ u.Name + "." + c.Tag; u.Name + "." + wireTag ]

                    match lowerObject ctx depth owners [ discProp ] cFields with
                    | Error e -> Error e
                    | Ok taggedObj ->
                        let bareRes =
                            match transparentTag, cFields with
                            | Some ttag, [ single ] when ttag = c.Tag ->
                                let symFilter = lookupFieldSymbols ctx.Symbols owners single.Name
                                lowerType ctx depth symFilter 0 single.Type |> Result.map List.singleton
                            | _ -> Ok []

                        match bareRes with
                        | Error e -> Error e
                        | Ok bareBranches -> loop (taggedObj :: (List.rev bareBranches) @ acc) rest

            loop [] cases |> Result.map (IrNode.Alt >> simplify)

    and private lowerKindsTagged (ctx: LowerCtx) (depth: int) (kinds: IdlKind list) : Result<IrNode, StructuredError> =
        let disc = ctx.Idl.Wire.Discriminator

        let rec loop acc =
            function
            | [] -> Ok(simplify (IrNode.Alt(List.rev acc)))
            | (k: IdlKind) :: rest ->
                let discProp = {
                    Name = disc
                    Value = IrNode.ConstJson(JStr k.Tag)
                    Required = true
                }

                match lowerObject ctx depth [ k.Tag ] [ discProp ] k.Fields with
                | Error e -> Error e
                | Ok obj -> loop (obj :: acc) rest

        loop [] kinds

    and private lowerNodeBody (ctx: LowerCtx) (depth: int) : Result<IrNode, StructuredError> =
        let idl = ctx.Idl
        let kinds = admittedKinds ctx.Symbols idl

        let idVal =
            match lookupFieldSymbols ctx.Symbols [ "Node" ] "id" with
            | None -> IrNode.StringAny
            | Some syms -> simplify (IrNode.StringEnum syms)

        let idProp = {
            Name = "id"
            Value = idVal
            Required = true
        }

        match idl.Wire.NodeEnvelope with
        | NodeEnvelopeShape.NestedKind ->
            match lowerKindsTagged ctx depth kinds with
            | Error e -> Error e
            | Ok kindUnion ->
                let kindProp = {
                    Name = "kind"
                    Value = kindUnion
                    Required = true
                }

                lowerObject ctx depth [ "Node" ] [ idProp; kindProp ] idl.NodeFields
        | NodeEnvelopeShape.FlatKind ->
            let disc = idl.Wire.Discriminator

            let rec loop acc =
                function
                | [] -> Ok(simplify (IrNode.Alt(List.rev acc)))
                | (k: IdlKind) :: rest ->
                    let discProp = {
                        Name = disc
                        Value = IrNode.ConstJson(JStr k.Tag)
                        Required = true
                    }

                    match
                        expandFields ctx depth [ k.Tag ] k.Fields, expandFields ctx depth [ "Node" ] idl.NodeFields
                    with
                    | Error e, _
                    | _, Error e -> Error e
                    | Ok kChoices, Ok envChoices ->
                        let objs = [
                            for kp in kChoices do
                                for ep in envChoices do
                                    let ordered = orderProps idl.Wire.KeyOrder (discProp :: idProp :: kp @ ep)
                                    yield IrNode.Object ordered
                        ]

                        loop (List.rev objs @ acc) rest

            loop [] kinds

    let private lowerSpec (spec: IdlConstraintSpec) : Result<LoweredGrammar, StructuredError> =
        if spec.MaxDepth < 1 || spec.MaxDepth > 24 then
            Error(StructuredError.InvalidMaxDepth(spec.MaxDepth, 24))
        else
            let idl = spec.Idl.Idl

            match validateSymbols idl spec.Symbols with
            | Error e -> Error e
            | Ok() ->
                let resolveTargetRoot =
                    match spec.Root with
                    | StructuredRoot.Node -> Ok([ TNode ], fun ctx -> lowerType ctx spec.MaxDepth None 0 TNode)
                    | StructuredRoot.Kind -> Ok([ TKind ], fun ctx -> lowerType ctx spec.MaxDepth None 0 TKind)
                    | StructuredRoot.Op -> Ok([ TOp ], fun ctx -> lowerType ctx spec.MaxDepth None 0 TOp)
                    | StructuredRoot.Type target -> Ok([ target ], fun ctx -> lowerType ctx spec.MaxDepth None 0 target)
                    | StructuredRoot.Record recordName ->
                        let t = TRecord(recordName, [])
                        Ok([ t ], fun ctx -> lowerType ctx spec.MaxDepth None 0 t)
                    | StructuredRoot.Union unionName ->
                        let t = TUnion(unionName, [])
                        Ok([ t ], fun ctx -> lowerType ctx spec.MaxDepth None 0 t)
                    | StructuredRoot.MethodArguments(contractName, methodId) ->
                        match idl.Contracts |> List.tryFind (fun c -> c.Name = contractName) with
                        | None ->
                            Error(
                                StructuredError.GrammarCompilationFailed(sprintf "unknown contract '%s'" contractName)
                            )
                        | Some c ->
                            match c.Methods |> List.tryFind (fun m -> m.Id = methodId) with
                            | None ->
                                Error(
                                    StructuredError.GrammarCompilationFailed(
                                        sprintf "unknown contract method '%s.%s'" contractName methodId
                                    )
                                )
                            | Some m ->
                                let argFields: IdlField list =
                                    m.Arguments
                                    |> List.map (fun a -> {
                                        Name = a.Name
                                        Type = a.Type
                                        Opt = a.Opt
                                        Aliases = []
                                        Presence = None
                                        Annotations = Annotations.Empty
                                        Keyed = false
                                    })

                                let seeds = m.Arguments |> List.map _.Type
                                let owner = contractName + "." + methodId
                                Ok(seeds, fun ctx -> lowerObject ctx spec.MaxDepth [ owner ] [] argFields)

                match resolveTargetRoot with
                | Error e -> Error e
                | Ok(seeds, runRoot) ->
                    let graph = analyzeRecursion idl seeds

                    let ctx: LowerCtx = {
                        Idl = idl
                        Symbols = spec.Symbols
                        Graph = graph
                        Memo = Map.empty
                        OrderedDefs = ResizeArray()
                    }

                    match runRoot ctx with
                    | Error e -> Error e
                    | Ok rawRoot ->
                        let root = simplify rawRoot

                        if root = IrNode.Empty then
                            Error(
                                StructuredError.GrammarCompilationFailed(
                                    sprintf
                                        "no finite wire inhabitant satisfies root %A within maxDepth=%d and active symbol bindings"
                                        spec.Root
                                        spec.MaxDepth
                                )
                            )
                        else
                            let defMap = ctx.OrderedDefs |> Seq.toList |> Map.ofList
                            let mutable reachable: Set<string> = Set.empty

                            let rec mark (n: IrNode) =
                                match n with
                                | IrNode.Ref d ->
                                    if not (reachable.Contains d) then
                                        reachable <- reachable.Add d

                                        match Map.tryFind d defMap with
                                        | Some body -> mark body
                                        | None -> ()
                                | IrNode.Array(item, _, _) -> mark item
                                | IrNode.Tuple items -> List.iter mark items
                                | IrNode.MapObject v -> mark v
                                | IrNode.Object props -> props |> List.iter (fun p -> mark p.Value)
                                | IrNode.Alt bs -> List.iter mark bs
                                | _ -> ()

                            mark root

                            let liveDefs =
                                ctx.OrderedDefs
                                |> Seq.toList
                                |> List.filter (fun (name, _) -> reachable.Contains name)

                            Ok {
                                MaxDepth = spec.MaxDepth
                                Whitespace = spec.Whitespace
                                Defs = liveDefs
                                Root = root
                            }

    // -----------------------------------------------------------------------
    // Strict JSON Schema emitter
    // -----------------------------------------------------------------------

    let rec private emitSchemaNode (node: IrNode) : JVal =
        match node with
        | IrNode.Empty -> JBool false
        | IrNode.ConstJson(JStr s) -> JObj [ "type", JStr "string"; "const", JStr s ]
        | IrNode.ConstJson j -> JObj [ "const", j ]
        | IrNode.StringAny -> JObj [ "type", JStr "string" ]
        | IrNode.StringEnum syms -> JObj [ "type", JStr "string"; "enum", JArr(syms |> List.map JStr) ]
        | IrNode.StringScalar kind ->
            let pat =
                match kind with
                | StringScalarKind.Int64 -> StructuredLexical.scalarRegexPattern TInt64 |> Option.defaultValue ""
                | StringScalarKind.Decimal -> StructuredLexical.scalarRegexPattern TDecimal |> Option.defaultValue ""
                | StringScalarKind.Bytes -> StructuredLexical.scalarRegexPattern TBytes |> Option.defaultValue ""
                | StringScalarKind.TimeOfDay ->
                    StructuredLexical.scalarRegexPattern TTimeOfDay |> Option.defaultValue ""
                | StringScalarKind.Duration -> StructuredLexical.scalarRegexPattern TDuration |> Option.defaultValue ""
                | StringScalarKind.Hosted fmt -> StructuredLexical.hostedFormatRegexPattern fmt

            JObj [ "type", JStr "string"; "pattern", JStr pat ]
        | IrNode.Int32 ->
            JObj [
                "type", JStr "integer"
                "minimum", JInt -2147483648
                "maximum", JInt 2147483647
            ]
        | IrNode.Float ->
            JObj [
                "anyOf",
                JArr [
                    JObj [ "type", JStr "number" ]
                    JObj [
                        "type", JStr "string"
                        "enum", JArr [ JStr "NaN"; JStr "Infinity"; JStr "-Infinity" ]
                    ]
                ]
            ]
        | IrNode.FloatNumericOnly -> JObj [ "type", JStr "number" ]
        | IrNode.Bool -> JObj [ "type", JStr "boolean" ]
        | IrNode.Array(item, minItems, unique) ->
            let extras =
                (if minItems > 0 then [ "minItems", JInt minItems ] else [])
                @ (if unique then [ "uniqueItems", JBool true ] else [])

            JObj([ "type", JStr "array"; "items", emitSchemaNode item ] @ extras)
        | IrNode.Tuple [] -> JObj [ "type", JStr "array"; "maxItems", JInt 0 ]
        | IrNode.Tuple items ->
            JObj [
                "type", JStr "array"
                "prefixItems", JArr(items |> List.map emitSchemaNode)
                "minItems", JInt items.Length
                "maxItems", JInt items.Length
            ]
        | IrNode.MapObject value -> JObj [ "type", JStr "object"; "additionalProperties", emitSchemaNode value ]
        | IrNode.Object props ->
            let properties = props |> List.map (fun p -> p.Name, emitSchemaNode p.Value)
            let required = props |> List.filter _.Required |> List.map (fun p -> JStr p.Name)

            JObj [
                "type", JStr "object"
                "properties", JObj properties
                "required", JArr required
                "additionalProperties", JBool false
            ]
        | IrNode.Alt branches -> JObj [ "anyOf", JArr(branches |> List.map emitSchemaNode) ]
        | IrNode.Ref defName -> JObj [ "$ref", JStr("#/$defs/" + defName) ]

    let private emitStrictJsonSchema (lowered: LoweredGrammar) : JVal =
        let defs = lowered.Defs |> List.map (fun (name, body) -> name, emitSchemaNode body)
        let rootBody = emitSchemaNode lowered.Root

        let rootPairs =
            match rootBody with
            | JObj fs -> fs
            | other -> [ "anyOf", JArr [ other ] ]

        let docPairs =
            ("$schema", JStr "https://json-schema.org/draft/2020-12/schema") :: rootPairs
            @ (if List.isEmpty defs then [] else [ "$defs", JObj defs ])

        JObj docPairs

    // -----------------------------------------------------------------------
    // Context-free grammar emitter (GBNF, XGrammar EBNF, LLGuidance Lark-JSON)
    // -----------------------------------------------------------------------

    type private BuildState = {
        Whitespace: WhitespaceMode
        DefRuleNames: Map<string, string>
        mutable NextHelperId: int
        ExtraRules: ResizeArray<CfgRule>
    }

    let private freshRule (st: BuildState) (prefix: string) (body: CfgExpr) : string =
        let idx = st.NextHelperId
        st.NextHelperId <- idx + 1
        let name = sprintf "%s_%d" prefix idx
        st.ExtraRules.Add { Name = name; Body = body }
        name

    let private wsExpr (st: BuildState) : CfgExpr =
        match st.Whitespace with
        | WhitespaceMode.Compact -> CfgExpr.EmptySeq
        | WhitespaceMode.StandardJson -> CfgExpr.Ref "ws"

    let private mkSeq (items: CfgExpr list) : CfgExpr =
        let filtered =
            items
            |> List.collect (function
                | CfgExpr.EmptySeq -> []
                | CfgExpr.Seq inner -> inner
                | other -> [ other ])

        match filtered with
        | [] -> CfgExpr.EmptySeq
        | [ one ] -> one
        | many -> CfgExpr.Seq many

    let rec private emitConstJVal (st: BuildState) (j: JVal) : CfgExpr =
        let ws = wsExpr st

        match j with
        | JStr _
        | JInt _
        | JBool _
        | JFloat _ -> CfgExpr.Literal(Canonical.write Rendering.CrossHost j)
        | JArr [] -> mkSeq [ CfgExpr.Literal "["; ws; CfgExpr.Literal "]" ]
        | JArr(first :: rest) ->
            let tail =
                rest
                |> List.collect (fun item -> [ ws; CfgExpr.Literal ","; ws; emitConstJVal st item ])

            mkSeq (
                [ CfgExpr.Literal "["; ws; emitConstJVal st first ]
                @ tail
                @ [ ws; CfgExpr.Literal "]" ]
            )
        | JObj [] -> mkSeq [ CfgExpr.Literal "{"; ws; CfgExpr.Literal "}" ]
        | JObj pairs ->
            let sorted = pairs |> List.sortWith (fun (a, _) (b, _) -> ScalarText.compare a b)

            let prop (k: string, v: JVal) =
                mkSeq [
                    CfgExpr.Literal(StructuredLexical.jsonQuotedLiteral k)
                    ws
                    CfgExpr.Literal ":"
                    ws
                    emitConstJVal st v
                ]

            match sorted with
            | [] -> mkSeq [ CfgExpr.Literal "{"; ws; CfgExpr.Literal "}" ]
            | first :: rest ->
                let tail = rest |> List.collect (fun kv -> [ ws; CfgExpr.Literal ","; ws; prop kv ])
                mkSeq ([ CfgExpr.Literal "{"; ws; prop first ] @ tail @ [ ws; CfgExpr.Literal "}" ])

    let private buildOrderedSubsetChain (st: BuildState) (prefix: string) (elemExprs: CfgExpr list) : string =
        let arr = List.toArray elemExprs
        let mutable nextRuleName = ""

        for idx = arr.Length - 1 downto 0 do
            let item = arr[idx]

            let body =
                if idx = arr.Length - 1 then
                    item
                else
                    let ws = wsExpr st

                    CfgExpr.Alt [
                        mkSeq [
                            item
                            CfgExpr.Opt(mkSeq [ ws; CfgExpr.Literal ","; ws; CfgExpr.Ref nextRuleName ])
                        ]
                        CfgExpr.Ref nextRuleName
                    ]

            nextRuleName <- freshRule st prefix body

        nextRuleName

    let rec private emitIr (st: BuildState) (node: IrNode) : CfgExpr =
        let ws = wsExpr st

        match node with
        | IrNode.Empty -> CfgExpr.Literal "__UNINHABITED__"
        | IrNode.ConstJson j -> emitConstJVal st j
        | IrNode.StringAny -> CfgExpr.Ref "p_str"
        | IrNode.StringEnum syms ->
            let lits =
                syms
                |> List.map (fun s -> CfgExpr.Literal(StructuredLexical.jsonQuotedLiteral s))

            match lits with
            | [ one ] -> one
            | many -> CfgExpr.Alt many
        | IrNode.StringScalar kind ->
            match kind with
            | StringScalarKind.Int64 -> CfgExpr.Ref "p_int64"
            | StringScalarKind.Decimal -> CfgExpr.Ref "p_decimal"
            | StringScalarKind.Bytes -> CfgExpr.Ref "p_bytes"
            | StringScalarKind.TimeOfDay -> CfgExpr.Ref "p_time"
            | StringScalarKind.Duration -> CfgExpr.Ref "p_duration"
            | StringScalarKind.Hosted fmt ->
                match fmt with
                | HostedFormat.Date -> CfgExpr.Ref "p_date"
                | HostedFormat.DateTime -> CfgExpr.Ref "p_datetime"
                | HostedFormat.Uuid -> CfgExpr.Ref "p_uuid"
        | IrNode.Int32 -> CfgExpr.Ref "p_int32"
        | IrNode.Float -> CfgExpr.Ref "p_float"
        | IrNode.FloatNumericOnly -> CfgExpr.Ref "p_float_num"
        | IrNode.Bool -> CfgExpr.Ref "p_bool"
        | IrNode.Ref defName ->
            let rName =
                Map.tryFind defName st.DefRuleNames
                |> Option.defaultValue ("d_" + defName.ToLowerInvariant())

            CfgExpr.Ref rName
        | IrNode.Alt branches ->
            let bs = branches |> List.map (emitIr st)

            match bs with
            | [ one ] -> one
            | many -> CfgExpr.Alt many
        | IrNode.Tuple [] -> mkSeq [ CfgExpr.Literal "["; ws; CfgExpr.Literal "]" ]
        | IrNode.Tuple items ->
            match items |> List.map (emitIr st) with
            | [] -> mkSeq [ CfgExpr.Literal "["; ws; CfgExpr.Literal "]" ]
            | first :: rest ->
                let tail = rest |> List.collect (fun x -> [ ws; CfgExpr.Literal ","; ws; x ])
                mkSeq ([ CfgExpr.Literal "["; ws; first ] @ tail @ [ ws; CfgExpr.Literal "]" ])
        | IrNode.Array(IrNode.StringEnum syms, minItems, true) when syms.Length <= 24 ->
            let lits =
                syms
                |> List.map (fun s -> CfgExpr.Literal(StructuredLexical.jsonQuotedLiteral s))

            if List.isEmpty lits then
                mkSeq [ CfgExpr.Literal "["; ws; CfgExpr.Literal "]" ]
            else
                let chain = buildOrderedSubsetChain st "set_tail" lits

                if minItems > 0 then
                    mkSeq [ CfgExpr.Literal "["; ws; CfgExpr.Ref chain; ws; CfgExpr.Literal "]" ]
                else
                    mkSeq [
                        CfgExpr.Literal "["
                        ws
                        CfgExpr.Opt(mkSeq [ CfgExpr.Ref chain; ws ])
                        CfgExpr.Literal "]"
                    ]
        | IrNode.Array(IrNode.ConstJson(JStr s), minItems, true) ->
            let lit = CfgExpr.Literal(StructuredLexical.jsonQuotedLiteral s)

            if minItems > 0 then
                mkSeq [ CfgExpr.Literal "["; ws; lit; ws; CfgExpr.Literal "]" ]
            else
                mkSeq [ CfgExpr.Literal "["; ws; CfgExpr.Opt(mkSeq [ lit; ws ]); CfgExpr.Literal "]" ]
        | IrNode.Array(item, minItems, _) ->
            let elem = emitIr st item
            let tail = CfgExpr.Star(mkSeq [ ws; CfgExpr.Literal ","; ws; elem ])

            if minItems <= 0 then
                mkSeq [
                    CfgExpr.Literal "["
                    ws
                    CfgExpr.Opt(mkSeq [ elem; tail; ws ])
                    CfgExpr.Literal "]"
                ]
            else
                let mutable reqElems = [ elem ]

                for _ = 2 to minItems do
                    reqElems <- reqElems @ [ ws; CfgExpr.Literal ","; ws; elem ]

                mkSeq ([ CfgExpr.Literal "["; ws ] @ reqElems @ [ tail; ws; CfgExpr.Literal "]" ])
        | IrNode.MapObject value ->
            let valExpr = emitIr st value
            let entry = mkSeq [ CfgExpr.Ref "p_str"; ws; CfgExpr.Literal ":"; ws; valExpr ]
            let tail = CfgExpr.Star(mkSeq [ ws; CfgExpr.Literal ","; ws; entry ])

            mkSeq [
                CfgExpr.Literal "{"
                ws
                CfgExpr.Opt(mkSeq [ entry; tail; ws ])
                CfgExpr.Literal "}"
            ]
        | IrNode.Object [] -> mkSeq [ CfgExpr.Literal "{"; ws; CfgExpr.Literal "}" ]
        | IrNode.Object props ->
            let propExpr (p: IrProp) =
                mkSeq [
                    CfgExpr.Literal(StructuredLexical.jsonQuotedLiteral p.Name)
                    ws
                    CfgExpr.Literal ":"
                    ws
                    emitIr st p.Value
                ]

            match props |> List.tryFindIndex _.Required with
            | Some firstReqIdx ->
                let parts =
                    props
                    |> List.mapi (fun i p ->
                        let pe = propExpr p

                        if i < firstReqIdx then
                            CfgExpr.Opt(mkSeq [ pe; ws; CfgExpr.Literal ","; ws ])
                        elif i = firstReqIdx then
                            pe
                        elif p.Required then
                            mkSeq [ ws; CfgExpr.Literal ","; ws; pe ]
                        else
                            CfgExpr.Opt(mkSeq [ ws; CfgExpr.Literal ","; ws; pe ]))

                mkSeq ([ CfgExpr.Literal "{"; ws ] @ parts @ [ ws; CfgExpr.Literal "}" ])
            | None ->
                let chain = buildOrderedSubsetChain st "obj_tail" (props |> List.map propExpr)

                mkSeq [
                    CfgExpr.Literal "{"
                    ws
                    CfgExpr.Opt(mkSeq [ CfgExpr.Ref chain; ws ])
                    CfgExpr.Literal "}"
                ]

    let private sanitizeLowerRuleName (index: int) (raw: string) : string =
        let cleaned =
            raw.ToCharArray()
            |> Array.map (fun c ->
                if (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') then
                    string c
                elif c >= 'A' && c <= 'Z' then
                    string (char (int c + 32))
                else
                    "_")
            |> String.concat ""

        sprintf "d%d_%s" index cleaned

    let private buildCfgRules (lowered: LoweredGrammar) : CfgRule list =
        let defRuleNames =
            lowered.Defs
            |> List.mapi (fun idx (name, _) -> name, sanitizeLowerRuleName idx name)
            |> Map.ofList

        let st: BuildState = {
            Whitespace = lowered.Whitespace
            DefRuleNames = defRuleNames
            NextHelperId = 0
            ExtraRules = ResizeArray()
        }

        let defRules =
            lowered.Defs
            |> List.map (fun (name, body) -> {
                Name = defRuleNames[name]
                Body = emitIr st body
            })

        let ws = wsExpr st

        let rootRule = {
            Name = "root"
            Body = mkSeq [ ws; emitIr st lowered.Root; ws ]
        }

        let floatNumericOnly =
            match StructuredLexical.floatCfg with
            | CfgExpr.Alt(withFrac :: int53 :: _) -> CfgExpr.Alt [ withFrac; int53 ]
            | other -> other

        let primitiveCatalog: (string * CfgExpr) list = [
            "ws", StructuredLexical.whitespaceRule lowered.Whitespace
            "p_str", StructuredLexical.jsonStringRule "p_char"
            "p_char", StructuredLexical.jsonStringCharCfg
            "p_int32", StructuredLexical.int32Cfg
            "p_float", StructuredLexical.floatCfg
            "p_float_num", floatNumericOnly
            "p_bool", StructuredLexical.boolCfg
            "p_int64", StructuredLexical.int64StringCfg
            "p_decimal", StructuredLexical.decimalStringCfg
            "p_bytes", StructuredLexical.bytesStringCfg
            "p_time", StructuredLexical.timeOfDayStringCfg
            "p_duration", StructuredLexical.durationStringCfg
            "p_date", StructuredLexical.hostedFormatCfg HostedFormat.Date
            "p_datetime", StructuredLexical.hostedFormatCfg HostedFormat.DateTime
            "p_uuid", StructuredLexical.hostedFormatCfg HostedFormat.Uuid
        ]

        let allCandidates =
            [ rootRule ]
            @ defRules
            @ (st.ExtraRules |> Seq.toList)
            @ (primitiveCatalog |> List.map (fun (n, b) -> { Name = n; Body = b }))

        let candidateMap = allCandidates |> List.map (fun r -> r.Name, r.Body) |> Map.ofList
        let mutable reachable: Set<string> = Set.empty

        let rec markExpr (e: CfgExpr) =
            match e with
            | CfgExpr.Ref name ->
                if not (reachable.Contains name) then
                    reachable <- reachable.Add name

                    match Map.tryFind name candidateMap with
                    | Some body -> markExpr body
                    | None -> ()
            | CfgExpr.Seq xs
            | CfgExpr.Alt xs -> List.iter markExpr xs
            | CfgExpr.Opt inner
            | CfgExpr.Star inner
            | CfgExpr.Plus inner -> markExpr inner
            | CfgExpr.EmptySeq
            | CfgExpr.Literal _
            | CfgExpr.CharClass _ -> ()

        reachable <- reachable.Add "root"
        markExpr rootRule.Body
        allCandidates |> List.filter (fun r -> reachable.Contains r.Name)

    let private escapeEbnfStringChar (c: char) : string =
        match c with
        | '"' -> "\\\""
        | '\\' -> "\\\\"
        | '\n' -> "\\n"
        | '\r' -> "\\r"
        | '\t' -> "\\t"
        | _ when int c < 0x20 || int c = 0x7F -> sprintf "\\x%02X" (int c)
        | _ -> string c

    let private escapeEbnfLiteral (s: string) : string =
        "\""
        + (s.ToCharArray() |> Array.map escapeEbnfStringChar |> String.concat "")
        + "\""

    let private escapeCodeInClass (code: int) : string =
        match char code with
        | ']' -> "\\]"
        | '\\' -> "\\\\"
        | '-' -> "\\-"
        | '^' -> "\\^"
        | '\n' -> "\\n"
        | '\r' -> "\\r"
        | '\t' -> "\\t"
        | _ when code < 0x20 || code = 0x7F -> sprintf "\\x%02X" code
        | _ when code > 0x7F -> sprintf "\\u%04X" code
        | c -> string c

    let private isUtf16UnescapedBmpRange (ranges: CharRange list) : bool =
        ranges |> List.exists (fun r -> r.Hi = 0xD7FF)

    let private isUtf16SurrogatePairSeq (expr: CfgExpr) : bool =
        match expr with
        | CfgExpr.Seq [ CfgExpr.CharClass(false, [ r1 ]); CfgExpr.CharClass(false, [ r2 ]) ] ->
            r1.Lo = 0xD800 && r2.Lo = 0xDC00
        | _ -> false

    let private renderCharClassEbnf (negated: bool) (ranges: CharRange list) : string =
        if not negated && isUtf16UnescapedBmpRange ranges then
            "[^\"\\\\\\x00-\\x1F]"
        else
            let prefix = if negated then "[^" else "["

            let body =
                ranges
                |> List.map (fun r ->
                    if r.Lo = r.Hi then
                        escapeCodeInClass r.Lo
                    else
                        escapeCodeInClass r.Lo + "-" + escapeCodeInClass r.Hi)
                |> String.concat ""

            prefix + body + "]"

    let private gbnfRuleName (hyphenate: bool) (name: string) : string =
        if hyphenate && name <> "root" then
            name.Replace('_', '-')
        else
            name

    let rec private renderEbnfExpr (hyphenate: bool) (prec: int) (expr: CfgExpr) : string =
        let wrap needed s =
            if prec > needed then "(" + s + ")" else s

        match expr with
        | CfgExpr.EmptySeq -> "\"\""
        | CfgExpr.Literal s -> escapeEbnfLiteral s
        | CfgExpr.CharClass(neg, ranges) -> renderCharClassEbnf neg ranges
        | CfgExpr.Ref name -> gbnfRuleName hyphenate name
        | CfgExpr.Opt inner -> renderEbnfExpr hyphenate 3 inner + "?"
        | CfgExpr.Star inner -> renderEbnfExpr hyphenate 3 inner + "*"
        | CfgExpr.Plus inner -> renderEbnfExpr hyphenate 3 inner + "+"
        | CfgExpr.Seq items ->
            let nonSurrogate = items |> List.filter (not << isUtf16SurrogatePairSeq)

            match nonSurrogate with
            | [] -> "\"\""
            | [ one ] -> renderEbnfExpr hyphenate prec one
            | many -> many |> List.map (renderEbnfExpr hyphenate 2) |> String.concat " " |> wrap 2
        | CfgExpr.Alt branches ->
            let cleaned = branches |> List.filter (not << isUtf16SurrogatePairSeq)

            match cleaned with
            | [] -> "\"\""
            | [ one ] -> renderEbnfExpr hyphenate prec one
            | many -> many |> List.map (renderEbnfExpr hyphenate 1) |> String.concat " | " |> wrap 1

    let private renderGbnf (rules: CfgRule list) : string =
        rules
        |> List.map (fun r -> sprintf "%s ::= %s" (gbnfRuleName true r.Name) (renderEbnfExpr true 0 r.Body))
        |> String.concat "\n"

    let private renderXGrammar (rules: CfgRule list) : string =
        rules
        |> List.map (fun r -> sprintf "%s ::= %s" r.Name (renderEbnfExpr false 0 r.Body))
        |> String.concat "\n"

    let private escapeLarkRegexCode (code: int) : string =
        match char code with
        | '/' -> "\\/"
        | ']' -> "\\]"
        | '\\' -> "\\\\"
        | '-' -> "\\-"
        | '^' -> "\\^"
        | '\n' -> "\\n"
        | '\r' -> "\\r"
        | '\t' -> "\\t"
        | _ when code < 0x20 || code = 0x7F -> sprintf "\\x%02x" code
        | _ when code > 0x7F -> sprintf "\\u%04x" code
        | c -> string c

    let private renderLarkCharClass (negated: bool) (ranges: CharRange list) : string =
        if not negated && isUtf16UnescapedBmpRange ranges then
            "/[^\"\\\\\\x00-\\x1f]/"
        else
            let prefix = if negated then "/[^" else "/["

            let body =
                ranges
                |> List.map (fun r ->
                    if r.Lo = r.Hi then
                        escapeLarkRegexCode r.Lo
                    else
                        escapeLarkRegexCode r.Lo + "-" + escapeLarkRegexCode r.Hi)
                |> String.concat ""

            prefix + body + "]/"

    let rec private renderLarkExpr (prec: int) (expr: CfgExpr) : string =
        let wrap needed s =
            if prec > needed then "(" + s + ")" else s

        match expr with
        | CfgExpr.EmptySeq -> "\"\""
        | CfgExpr.Literal s -> escapeEbnfLiteral s
        | CfgExpr.CharClass(neg, ranges) -> renderLarkCharClass neg ranges
        | CfgExpr.Ref name -> name
        | CfgExpr.Opt inner -> renderLarkExpr 3 inner + "?"
        | CfgExpr.Star inner -> renderLarkExpr 3 inner + "*"
        | CfgExpr.Plus inner -> renderLarkExpr 3 inner + "+"
        | CfgExpr.Seq items ->
            let nonSurrogate = items |> List.filter (not << isUtf16SurrogatePairSeq)

            match nonSurrogate with
            | [] -> "\"\""
            | [ one ] -> renderLarkExpr prec one
            | many -> many |> List.map (renderLarkExpr 2) |> String.concat " " |> wrap 2
        | CfgExpr.Alt branches ->
            let cleaned = branches |> List.filter (not << isUtf16SurrogatePairSeq)

            match cleaned with
            | [] -> "\"\""
            | [ one ] -> renderLarkExpr prec one
            | many -> many |> List.map (renderLarkExpr 1) |> String.concat " | " |> wrap 1

    let private renderLlGuidance (rules: CfgRule list) : string =
        let larkLines =
            "start: root"
            :: (rules |> List.map (fun r -> sprintf "%s: %s" r.Name (renderLarkExpr 0 r.Body)))

        let larkText = String.concat "\n" larkLines

        let topLevel =
            JObj [
                "grammars", JArr [ JObj [ "lark_grammar", JStr larkText; "name", JStr "root" ] ]
            ]

        Canonical.write Rendering.CrossHost topLevel

    /// Compile `spec` into a bounded-depth acyclic strict JSON Schema `JVal`.
    let compileStrictJsonSchema (spec: IdlConstraintSpec) : Result<JVal, StructuredError> =
        lowerSpec spec |> Result.map emitStrictJsonSchema

    /// Compile `spec` into a `llama.cpp` GBNF context-free grammar string.
    let compileGbnf (spec: IdlConstraintSpec) : Result<string, StructuredError> =
        lowerSpec spec |> Result.map (buildCfgRules >> renderGbnf)

    /// Compile `spec` into a `vLLM` / `SGLang` XGrammar EBNF grammar string.
    let compileXGrammar (spec: IdlConstraintSpec) : Result<string, StructuredError> =
        lowerSpec spec |> Result.map (buildCfgRules >> renderXGrammar)

    /// Compile `spec` into an LLGuidance `TopLevelGrammar` Lark-JSON grammar string.
    let compileLlGuidance (spec: IdlConstraintSpec) : Result<string, StructuredError> =
        lowerSpec spec |> Result.map (buildCfgRules >> renderLlGuidance)
