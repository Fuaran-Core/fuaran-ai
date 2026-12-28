// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

namespace Fuaran.AI

open System
open Fuaran.Core

/// Self-contained product join-semilattice element tracking inherited taint-propagating policy references
/// and monotone ad-hoc untrusted derivation across multi-turn model sessions without external trust-package coupling.
type SessionTaint = {
    /// Distinct taint-propagating policy references accumulated in the session context.
    PolicyRefs: Set<string>
    /// `true` when the session context incorporates ad-hoc scratch or untrusted external inputs.
    AdHocDerived: bool
}

/// Product join-semilattice operations, algebraic law checkers, and lossless `JDoc` codecs for `SessionTaint`.
[<RequireQualifiedAccess>]
[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module SessionTaint =

    /// Clean bottom element: zero policy references and `AdHocDerived = false`.
    let bottom: SessionTaint = {
        PolicyRefs = Set.empty
        AdHocDerived = false
    }

    /// Untrusted ad-hoc element: zero policy references and `AdHocDerived = true`.
    let adHoc: SessionTaint = {
        PolicyRefs = Set.empty
        AdHocDerived = true
    }

    let private normaliseRefs (refs: seq<string>) : Set<string> =
        if isNull (box refs) then
            Set.empty
        else
            refs
            |> Seq.filter (fun r -> not (String.IsNullOrWhiteSpace r))
            |> Seq.map (fun r -> r.Trim())
            |> Set.ofSeq

    /// Construct a `SessionTaint` carrying a single non-empty policy reference and `AdHocDerived = false`.
    let ofPolicyRef (policyRef: string) : SessionTaint = {
        PolicyRefs = normaliseRefs [ policyRef ]
        AdHocDerived = false
    }

    /// Construct a `SessionTaint` from a sequence of policy references with `AdHocDerived = false`.
    let ofPolicyRefs (policyRefs: seq<string>) : SessionTaint = {
        PolicyRefs = normaliseRefs policyRefs
        AdHocDerived = false
    }

    /// Construct a `SessionTaint` from explicit policy references and an `adHocDerived` flag.
    let create (policyRefs: seq<string>) (adHocDerived: bool) : SessionTaint = {
        PolicyRefs = normaliseRefs policyRefs
        AdHocDerived = adHocDerived
    }

    /// Return the distinct policy references carried by `taint` in ascending UTF-16 code-unit order.
    let policyRefs (taint: SessionTaint) : string list =
        taint.PolicyRefs
        |> Set.toList
        |> List.sortWith (fun a b -> String.CompareOrdinal(a, b))

    /// Return `true` when `taint` carries ad-hoc untrusted derivation taint.
    let hasAdHoc (taint: SessionTaint) : bool = taint.AdHocDerived

    /// Return `true` iff `taint` equals `bottom` (zero policy references and `AdHocDerived = false`).
    let isBottom (taint: SessionTaint) : bool =
        Set.isEmpty taint.PolicyRefs && not taint.AdHocDerived

    /// Return `true` when `taint` carries `policyRef`.
    let contains (policyRef: string) (taint: SessionTaint) : bool =
        if String.IsNullOrWhiteSpace policyRef then
            false
        else
            Set.contains (policyRef.Trim()) taint.PolicyRefs

    /// Least upper bound in the product lattice: union of policy references and logical OR of `AdHocDerived`.
    let join (left: SessionTaint) (right: SessionTaint) : SessionTaint = {
        PolicyRefs = Set.union left.PolicyRefs right.PolicyRefs
        AdHocDerived = left.AdHocDerived || right.AdHocDerived
    }

    /// Least upper bound over a sequence of `SessionTaint` values (`bottom` when empty).
    let joinAll (taints: seq<SessionTaint>) : SessionTaint =
        if isNull (box taints) then
            bottom
        else
            Seq.fold join bottom taints

    /// Product-lattice partial order (`left <= right` iff `join left right = right`).
    let below (left: SessionTaint) (right: SessionTaint) : bool = join left right = right

    /// Render `taint` canonically for diagnostics and algebraic law reporting.
    let render (taint: SessionTaint) : string =
        let refsText = String.concat "," (policyRefs taint)
        sprintf "{refs=[%s]; adHoc=%b}" refsText taint.AdHocDerived

    /// Check the join-semilattice laws over `samples` for `SessionTaint.join`, returning one message per failure.
    let joinLawFailures (samples: SessionTaint list) : string list = [
        for a in samples do
            if join bottom a <> a then
                yield sprintf "left-identity failed for %s" (render a)

            if join a bottom <> a then
                yield sprintf "right-identity failed for %s" (render a)

            if join a a <> a then
                yield sprintf "idempotence failed for %s" (render a)

            for b in samples do
                if join a b <> join b a then
                    yield sprintf "commutativity failed for %s and %s" (render a) (render b)

                if not (below a (join a b)) || not (below b (join a b)) then
                    yield sprintf "upper-bound failed for %s and %s" (render a) (render b)

                for c in samples do
                    if join (join a b) c <> join a (join b c) then
                        yield sprintf "associativity failed for %s, %s, %s" (render a) (render b) (render c)
    ]

    /// Encode `taint` into a canonical `JDoc` object (`{"policyRefs":[...],"adHocDerived":...}`).
    let encode (taint: SessionTaint) : JDoc =
        DObj [
            "policyRefs", DArr(policyRefs taint |> List.map DStr)
            "adHocDerived", DBool taint.AdHocDerived
        ]

    /// Decode a `SessionTaint` from a `JDoc` object.
    let decode: JDocDecoder<SessionTaint> =
        JDocDecoder.field "policyRefs" (JDocDecoder.list JDocDecoder.str)
        |> JDocDecoder.bind (fun refs ->
            JDocDecoder.field "adHocDerived" JDocDecoder.bool
            |> JDocDecoder.map (fun adHocFlag -> create refs adHocFlag))
