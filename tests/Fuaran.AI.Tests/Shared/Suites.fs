// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

/// Shared test suites executed on both .NET (Expecto) and Fable (Node).
module Fuaran.AI.Tests.Suites

open Fuaran.AI.Tests.Check

let shared (host: RepoHost) : (string * Case list) list = [
    "Contract", ContractTests.cases
    "Boundary", BoundaryTests.cases host
    "Corpus", CorpusTests.cases host
    "VendorWire", VendorWireTests.cases host
    "Client", ClientTests.cases host
    "MVU", MvuTests.cases
    "Structured", StructuredTests.cases host
]
