// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

/// Expecto test entry point on .NET (plus `--emit-idl` utility to render `spec/idl.json` from `ContractIdl`).
module Fuaran.AI.Tests.Program

open System.IO
open System.Text
open Expecto
open Fuaran.AI
open Fuaran.AI.Tests.Check

let private ofCases (label: string) (cases: Case list) : Test =
    testList label [
        for c in cases ->
            testCaseAsync
                c.Name
                (async {
                    let! failures = c.Run()

                    match failures with
                    | [] -> ()
                    | _ -> failtestf "%s" (String.concat "\n" failures)
                })
    ]

let private allTests () : Test =
    let repoHost = Host.host ()

    testList "Fuaran.AI" [
        for (label, cases) in Suites.shared repoHost do
            yield ofCases label cases
        yield ofCases "Package" PackageTests.cases
    ]

[<EntryPoint>]
let main argv =
    match List.ofArray argv with
    | [ "--emit-idl"; outPath ] ->
        match ContractIdl.check () with
        | Error faults ->
            for f in faults do
                eprintfn "%s" (Fuaran.Core.Idl.VocabularyFault.describe f)

            1
        | Ok _ ->
            let utf8NoBom = UTF8Encoding(false)
            File.WriteAllText(outPath, ContractIdl.render (), utf8NoBom)
            0
    | _ -> runTestsWithCLIArgs [] argv (allTests ())
