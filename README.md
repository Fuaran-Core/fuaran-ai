# Fuaran.AI

One ordered-block contract for calling model providers, static per-model capability metadata, pure wire codecs over `Fuaran.Core.JDoc` and `Fuaran.Core.Idl`, and a two-layer conformance corpus.

## Packages

- **`Fuaran.AI`** (`src/Fuaran.AI/`): ordered message content blocks (`Text`, `Image`, `ToolUse`, `ToolResult`, `Thinking`, `RedactedThinking`, `GovernedBlock`, `Unknown of JDoc`), unified `Usage` and `StopReason`, `ProviderError` with `RetryAfter`, `CallOptions` (including role-projected `CacheHint`s and `OutputConstraint` JSON Schema / grammar descriptors), static `ModelCapabilities` and `ModelCatalogue`, closed `StreamEvent`, unified `Embeddings` request/response types, lossless `JDoc` codecs, and the checked `Fuaran.Core.Idl` contract vocabulary (`spec/idl.json`).

Every packable project targets `net10.0`, references only `FSharp.Core` and published `Fuaran.Core.*` packages from `nuget.org`, and packs its F# sources under `fable/` for Fable compilation.

## Verification

Run the full repository gate locally with PowerShell 7, the .NET 10 SDK pinned in `global.json`, and Node 22+:

```powershell
pwsh ./verify.ps1
```

Apache-2.0. See `LICENSE`, `NOTICE`, `STABILITY.md`, and `DECISIONS.md`.
