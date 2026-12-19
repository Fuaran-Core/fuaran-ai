// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

/// .NET-only package dependency ceiling, Fable source distribution, and CLR reflection boundary checks.
module Fuaran.AI.Tests.PackageTests

open System
open System.IO
open System.IO.Compression
open System.Xml.Linq
open Microsoft.FSharp.Reflection
open Fuaran.AI
open Fuaran.AI.Client
open Fuaran.AI.MVU
open Fuaran.AI.Structured
open Fuaran.AI.Tests.Check

let private attribute (name: string) (element: XElement) : string =
    match element.Attribute(XName.Get name) with
    | null -> failwith $"<{element.Name.LocalName}> has no {name} attribute"
    | found -> found.Value

let private version () : string =
    XDocument.Load(Path.Combine(Host.rootDir.Value.FullName, "Directory.Build.props")).Descendants(XName.Get "Version")
    |> Seq.map _.Value.Trim()
    |> Seq.tryHead
    |> Option.defaultWith (fun () -> failwith "Directory.Build.props declares no <Version>")

let private nupkgPath (packageId: string) : string =
    let path =
        Path.Combine(Host.rootDir.Value.FullName, "artifacts", "pack", $"{packageId}.{version ()}.nupkg")

    if not (File.Exists path) then
        failwith $"no packed nupkg at {path}; run the pack stage before running Fuaran.AI.Tests"

    path

let private nuspec (packageId: string) : XDocument =
    use zip = ZipFile.OpenRead(nupkgPath packageId)
    let entry = zip.Entries |> Seq.find (fun e -> e.FullName = $"{packageId}.nuspec")
    use stream = entry.Open()
    XDocument.Load stream

let private dependencyIds (packageId: string) : Set<string> =
    (nuspec packageId).Descendants()
    |> Seq.filter (fun e -> e.Name.LocalName = "dependency")
    |> Seq.map (attribute "id")
    |> Set.ofSeq

let cases: Case list = [
    case "Fuaran.AI.nupkg depends only on FSharp.Core, Fuaran.Core.Wire, and Fuaran.Core.Idl" (fun expect ->
        let expectedDeps =
            Set.ofList [ "FSharp.Core"; "Fuaran.Core.Wire"; "Fuaran.Core.Idl" ]

        let actualDeps = dependencyIds "Fuaran.AI"
        equal expect "Fuaran.AI nuspec dependency ceiling" expectedDeps actualDeps)

    case "Fuaran.AI.nupkg ships Fable project and every compiled F# source file under fable/" (fun expect ->
        use zip = ZipFile.OpenRead(nupkgPath "Fuaran.AI")
        let entryNames = zip.Entries |> Seq.map _.FullName |> Set.ofSeq

        expect "fable/Fuaran.AI.fsproj is packed" (Set.contains "fable/Fuaran.AI.fsproj" entryNames)

        let fsproj =
            XDocument.Load(Path.Combine(Host.rootDir.Value.FullName, "src", "Fuaran.AI", "Fuaran.AI.fsproj"))

        let compiledFiles =
            fsproj.Descendants(XName.Get "Compile")
            |> Seq.map (attribute "Include")
            |> List.ofSeq

        expect "Fuaran.AI.fsproj compiles F# sources" (not compiledFiles.IsEmpty)

        for file in compiledFiles do
            let normalized = "fable/" + file.Replace('\\', '/')
            expect (sprintf "nupkg contains %s" normalized) (Set.contains normalized entryNames))

    case "CLR reflection locks ModelCapabilities record fields to static public vendor facts only" (fun expect ->
        let fields =
            FSharpType.GetRecordFields typeof<ModelCapabilities>
            |> Array.map (fun p -> p.Name)
            |> List.ofArray

        let expectedFields = [
            "Provider"
            "ModelId"
            "ApiSurface"
            "ContextWindowTokens"
            "MaxOutputTokens"
            "InputModalities"
            "OutputModalities"
            "SupportsStreaming"
            "SupportsToolUse"
            "SupportsParallelToolCalls"
            "SupportsPromptCaching"
            "SupportsThinking"
            "SupportsEffort"
            "StructuredOutput"
            "GrammarSupport"
        ]

        equal expect "exact ModelCapabilities F# record fields" expectedFields fields

        for prop in FSharpType.GetRecordFields typeof<ModelCapabilities> do
            let lower = prop.Name.ToLowerInvariant()

            for banned in BoundaryTests.bannedPolicyTerms do
                expect
                    (sprintf "ModelCapabilities property '%s' must not carry routing/policy term '%s'" prop.Name banned)
                    (not (lower.Contains banned))

            expect
                (sprintf "ModelCapabilities property '%s' must not be a function or callback" prop.Name)
                (not (FSharpType.IsFunction prop.PropertyType)))

    case "Fuaran.AI.Client.nupkg depends only on FSharp.Core, Fuaran.AI, and Fuaran.Transport" (fun expect ->
        let expectedDeps = Set.ofList [ "FSharp.Core"; "Fuaran.AI"; "Fuaran.Transport" ]

        let actualDeps = dependencyIds "Fuaran.AI.Client"
        equal expect "Fuaran.AI.Client nuspec dependency ceiling" expectedDeps actualDeps)

    case "Fuaran.AI.Client.nupkg ships Fable project and every compiled F# source file under fable/" (fun expect ->
        use zip = ZipFile.OpenRead(nupkgPath "Fuaran.AI.Client")
        let entryNames = zip.Entries |> Seq.map _.FullName |> Set.ofSeq

        expect "fable/Fuaran.AI.Client.fsproj is packed" (Set.contains "fable/Fuaran.AI.Client.fsproj" entryNames)

        let fsproj =
            XDocument.Load(
                Path.Combine(Host.rootDir.Value.FullName, "src", "Fuaran.AI.Client", "Fuaran.AI.Client.fsproj")
            )

        let compiledFiles =
            fsproj.Descendants(XName.Get "Compile")
            |> Seq.map (attribute "Include")
            |> List.ofSeq

        expect "Fuaran.AI.Client.fsproj compiles F# sources" (not compiledFiles.IsEmpty)

        for file in compiledFiles do
            let normalized = "fable/" + file.Replace('\\', '/')
            expect (sprintf "client nupkg contains %s" normalized) (Set.contains normalized entryNames))

    case
        "CLR reflection locks ClientConfig record fields to pure endpoint and transport configuration only"
        (fun expect ->
            for prop in FSharpType.GetRecordFields typeof<ClientConfig> do
                let lower = prop.Name.ToLowerInvariant()

                for banned in BoundaryTests.bannedPolicyTerms do
                    expect
                        (sprintf "ClientConfig property '%s' must not carry routing/policy term '%s'" prop.Name banned)
                        (not (lower.Contains banned)))

    case "Fuaran.AI.MVU.nupkg depends only on FSharp.Core, Fuaran.AI, Fuaran.AI.Client, and Fuaran.MVU" (fun expect ->
        let expectedDeps =
            Set.ofList [ "FSharp.Core"; "Fuaran.AI"; "Fuaran.AI.Client"; "Fuaran.MVU" ]

        let actualDeps = dependencyIds "Fuaran.AI.MVU"
        equal expect "Fuaran.AI.MVU nuspec dependency ceiling" expectedDeps actualDeps)

    case "Fuaran.AI.MVU.nupkg ships Fable project and every compiled F# source file under fable/" (fun expect ->
        use zip = ZipFile.OpenRead(nupkgPath "Fuaran.AI.MVU")
        let entryNames = zip.Entries |> Seq.map _.FullName |> Set.ofSeq

        expect "fable/Fuaran.AI.MVU.fsproj is packed" (Set.contains "fable/Fuaran.AI.MVU.fsproj" entryNames)

        let fsproj =
            XDocument.Load(Path.Combine(Host.rootDir.Value.FullName, "src", "Fuaran.AI.MVU", "Fuaran.AI.MVU.fsproj"))

        let compiledFiles =
            fsproj.Descendants(XName.Get "Compile")
            |> Seq.map (attribute "Include")
            |> List.ofSeq

        expect "Fuaran.AI.MVU.fsproj compiles F# sources" (not compiledFiles.IsEmpty)

        for file in compiledFiles do
            let normalized = "fable/" + file.Replace('\\', '/')
            expect (sprintf "mvu nupkg contains %s" normalized) (Set.contains normalized entryNames))

    case
        "CLR reflection locks PlacementConfig record fields to structural agent, tool, option, and budget settings only"
        (fun expect ->
            for prop in FSharpType.GetRecordFields typeof<PlacementConfig> do
                let lower = prop.Name.ToLowerInvariant()

                for banned in BoundaryTests.bannedPolicyTerms do
                    expect
                        (sprintf
                            "PlacementConfig property '%s' must not carry routing/policy term '%s'"
                            prop.Name
                            banned)
                        (not (lower.Contains banned)))

    case
        "Fuaran.AI.Structured.nupkg depends only on FSharp.Core, Fuaran.Core.Wire, Fuaran.Core.Idl, and Fuaran.AI"
        (fun expect ->
            let expectedDeps =
                Set.ofList [ "FSharp.Core"; "Fuaran.Core.Wire"; "Fuaran.Core.Idl"; "Fuaran.AI" ]

            let actualDeps = dependencyIds "Fuaran.AI.Structured"
            equal expect "Fuaran.AI.Structured nuspec dependency ceiling" expectedDeps actualDeps)

    case "Fuaran.AI.Structured.nupkg ships Fable project and every compiled F# source file under fable/" (fun expect ->
        use zip = ZipFile.OpenRead(nupkgPath "Fuaran.AI.Structured")
        let entryNames = zip.Entries |> Seq.map _.FullName |> Set.ofSeq

        expect
            "fable/Fuaran.AI.Structured.fsproj is packed"
            (Set.contains "fable/Fuaran.AI.Structured.fsproj" entryNames)

        let fsproj =
            XDocument.Load(
                Path.Combine(Host.rootDir.Value.FullName, "src", "Fuaran.AI.Structured", "Fuaran.AI.Structured.fsproj")
            )

        let compiledFiles =
            fsproj.Descendants(XName.Get "Compile")
            |> Seq.map (attribute "Include")
            |> List.ofSeq

        expect "Fuaran.AI.Structured.fsproj compiles F# sources" (not compiledFiles.IsEmpty)

        for file in compiledFiles do
            let normalized = "fable/" + file.Replace('\\', '/')
            expect (sprintf "structured nupkg contains %s" normalized) (Set.contains normalized entryNames))

    case
        "CLR reflection locks Fuaran.AI.Structured public records against routing, retry-heuristic, and prompt-template fields"
        (fun expect ->
            let publicRecordTypes = [ typeof<SymbolTable>; typeof<IdlConstraintSpec>; typeof<NegotiatedConstraint> ]

            for recordType in publicRecordTypes do
                for prop in FSharpType.GetRecordFields recordType do
                    let lower = prop.Name.ToLowerInvariant()

                    for banned in BoundaryTests.bannedPolicyTerms do
                        expect
                            (sprintf "%s.%s must not carry routing/policy term '%s'" recordType.Name prop.Name banned)
                            (not (lower.Contains banned))

                    expect
                        (sprintf "%s.%s must not be a learned callback or heuristic function" recordType.Name prop.Name)
                        (not (FSharpType.IsFunction prop.PropertyType)))
]
