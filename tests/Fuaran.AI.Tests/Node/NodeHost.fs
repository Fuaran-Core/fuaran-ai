// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

/// Node file-reading host for running the shared `Fuaran.AI` test suites under Fable.
module Fuaran.AI.Tests.NodeHost

open Fable.Core
open Fuaran.AI.Tests.Check

[<Import("readFileSync", "fs")>]
let private readFileSync (_path: string, _encoding: string) : string = jsNative

[<Import("existsSync", "fs")>]
let private existsSync (_path: string) : bool = jsNative

[<Import("resolve", "path")>]
let private resolvePath (_path: string) : string = jsNative

[<Emit("process.cwd()")>]
let private cwd () : string = jsNative

let private absolute (path: string) : string =
    (resolvePath path).Replace(string (char 92), "/")

let rec private findRoot (dir: string) : string =
    if existsSync (dir + "/Fuaran.AI.slnx") then
        dir
    else
        let parent = absolute (dir + "/..")

        if parent = dir then
            failwith "could not locate Fuaran.AI.slnx above working directory"
        else
            findRoot parent

let host: RepoHost =
    let root = findRoot (absolute (cwd ()))

    {
        RootDir = root
        Exists = fun rel -> existsSync (root + "/" + rel)
        ReadText = fun rel -> readFileSync (root + "/" + rel, "utf-8")
    }
