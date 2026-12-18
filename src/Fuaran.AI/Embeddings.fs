// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

namespace Fuaran.AI

open System

/// Identity stamp of an embedding model (`ProviderId`, `ModelId`, and vector `Dimensions`).
/// Changing any component invalidates cached or persisted vectors computed under a prior stamp.
type EmbeddingVersion = {
    ProviderId: string
    ModelId: string
    Dimensions: int
}

/// Companion operations for `EmbeddingVersion`.
[<RequireQualifiedAccess>]
module EmbeddingVersion =

    /// Canonical equality fingerprint in `providerId:modelId:dim=dimensions` form.
    let fingerprint (version: EmbeddingVersion) : string =
        sprintf "%s:%s:dim=%d" version.ProviderId version.ModelId version.Dimensions

    /// Parse a canonical `providerId:modelId:dim=dimensions` fingerprint back into `EmbeddingVersion`.
    let tryParseFingerprint (text: string) : EmbeddingVersion option =
        if String.IsNullOrWhiteSpace text then
            None
        else
            let dimMarker = ":dim="
            let dimIdx = text.LastIndexOf(dimMarker, StringComparison.Ordinal)

            if dimIdx <= 0 then
                None
            else
                let prefix = text.Substring(0, dimIdx)
                let dimText = text.Substring(dimIdx + dimMarker.Length)
                let firstColon = prefix.IndexOf(':')

                if firstColon <= 0 || firstColon >= prefix.Length - 1 then
                    None
                else
                    let providerId = prefix.Substring(0, firstColon)
                    let modelId = prefix.Substring(firstColon + 1)

                    match Int32.TryParse dimText with
                    | true, dims when dims > 0 ->
                        Some {
                            ProviderId = providerId
                            ModelId = modelId
                            Dimensions = dims
                        }
                    | _ -> None

/// Unified batch embedding request.
type EmbeddingRequest = {
    /// Target embedding model identifier.
    Model: string
    /// Ordered input texts to embed in one batch.
    Inputs: string list
    /// Optional output dimensionality override for Matryoshka-capable embedding models.
    Dimensions: int option
}

/// Single embedding vector in `float32` precision paired with its 0-based batch `Index`.
type EmbeddingVector = { Index: int; Values: float32 array }

/// Unified batch embedding response carrying the model's `EmbeddingVersion`, vectors, and optional token usage.
type EmbeddingResponse = {
    Version: EmbeddingVersion
    Vectors: EmbeddingVector list
    Usage: Usage option
}
