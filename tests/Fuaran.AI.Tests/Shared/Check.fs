// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

/// Host-neutral test case representation shared between Expecto on .NET and the Node runner under Fable.
module Fuaran.AI.Tests.Check

/// Minimal file-reading host seam supplied by .NET (`System.IO`) and Node (`fs`).
type RepoHost = {
    /// Absolute path to the repository root (with forward slashes).
    RootDir: string
    /// True when the repository-relative path exists on disk.
    Exists: string -> bool
    /// Read a repository-relative UTF-8 text file.
    ReadText: string -> string
}

/// One named test case returning any recorded failure messages.
type Case = {
    Name: string
    Run: unit -> Async<string list>
}

/// Build an asynchronous test case handed `expect description condition`.
let caseAsync (name: string) (body: (string -> bool -> unit) -> Async<unit>) : Case = {
    Name = name
    Run =
        fun () -> async {
            let failures = ResizeArray<string>()

            try
                do!
                    body (fun what holds ->
                        if not holds then
                            failures.Add what)
            with ex ->
                failures.Add(sprintf "raised: %s" ex.Message)

            return List.ofSeq failures
        }
}

/// Build a synchronous test case handed `expect description condition`.
let case (name: string) (body: (string -> bool -> unit) -> unit) : Case =
    caseAsync name (fun expect -> async { body expect })

/// Assert structural equality, naming expected and actual values on mismatch.
let equal (expect: string -> bool -> unit) (what: string) (expected: 'T) (actual: 'T) : unit =
    expect (sprintf "%s: expected %A, got %A" what expected actual) (expected = actual)

/// Extract `Ok` or fail the case naming the error.
let ok (what: string) (result: Result<'T, 'E>) : 'T =
    match result with
    | Ok value -> value
    | Error err -> failwithf "%s failed: %A" what err

/// Execute a list of cases sequentially, printing each verdict and returning the failure count.
let runAll (label: string) (cases: Case list) : Async<int> = async {
    let mutable failed = 0

    for c in cases do
        let! failures = c.Run()

        match failures with
        | [] -> printfn "PASS %s: %s" label c.Name
        | _ ->
            failed <- failed + 1
            printfn "FAIL %s: %s" label c.Name

            for f in failures do
                printfn "     %s" f

    printfn "%s: %d case(s), %d failed" label (List.length cases) failed
    return failed
}
