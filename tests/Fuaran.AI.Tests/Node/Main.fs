// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

/// Node test runner executing the shared `Fuaran.AI` suites under Fable.
module Fuaran.AI.Tests.NodeMain

open Fable.Core
open Fuaran.AI.Tests.Check

[<Emit("process.exitCode = $0")>]
let private exitWith (code: int) : unit = jsNative

exitWith 1

let private all = async {
    let mutable failed = 0
    let mutable count = 0

    for (label, cases) in Suites.shared NodeHost.host do
        let! f = runAll label cases
        failed <- failed + f
        count <- count + List.length cases

    return count, failed
}

Async.StartWithContinuations(
    all,
    (fun (count, failed) ->
        if failed > 0 then
            printfn "fable: %d of %d case(s) failed" failed count
        elif count = 0 then
            printfn "fable: no case ran"
        else
            printfn "fable: every shared case passed (%d)" count
            exitWith 0),
    (fun ex -> printfn "fable: the run raised %s" ex.Message),
    (fun _ -> printfn "fable: the run was cancelled")
)
