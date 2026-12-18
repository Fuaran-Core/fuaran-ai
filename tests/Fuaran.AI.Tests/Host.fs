// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

/// .NET repository file-reading host for `Fuaran.AI.Tests`.
module Fuaran.AI.Tests.Host

open System
open System.IO
open System.Text
open Fuaran.AI.Tests.Check

let rec private findRoot (dir: DirectoryInfo) : DirectoryInfo =
    if File.Exists(Path.Combine(dir.FullName, "Fuaran.AI.slnx")) then
        dir
    else
        match dir.Parent with
        | null -> failwith "could not locate Fuaran.AI.slnx above AppContext.BaseDirectory"
        | parent -> findRoot parent

let internal rootDir = lazy (findRoot (DirectoryInfo AppContext.BaseDirectory))

let private utf8Strict = UTF8Encoding(false, true)

let host () : RepoHost =
    let root = rootDir.Value.FullName

    let resolve (relativePath: string) =
        Path.Combine(root, relativePath.Replace('/', Path.DirectorySeparatorChar))

    {
        RootDir = root.Replace(Path.DirectorySeparatorChar, '/')
        Exists = fun rel -> File.Exists(resolve rel)
        ReadText = fun rel -> File.ReadAllText(resolve rel, utf8Strict)
    }
