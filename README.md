# Fuaran.AI

One ordered-block contract for calling model providers, static per-model capability metadata, pure wire codecs over `Fuaran.Core.JDoc` and `Fuaran.Core.Idl`, and a two-layer conformance corpus.

## Packages

- **`Fuaran.AI`** (`src/Fuaran.AI/`): ordered message content blocks (`Text`, `Image`, `ToolUse`, `ToolResult`, `Thinking`, `RedactedThinking`, `GovernedBlock`, `Unknown of JDoc`), unified `Usage` and `StopReason`, `ProviderError` with `RetryAfter`, `CallOptions` (including role-projected `CacheHint`s and `OutputConstraint` strict JSON Schema / grammar descriptors), static `ModelCapabilities` (with `GrammarSupport`) and `ModelCatalogue`, closed `StreamEvent`, unified `Embeddings` request/response types, pure vendor wire/SSE reducers (`Anthropic`, `OpenAIChat`, `OpenAIResponses`, `Gemini`), lossless `JDoc` codecs, and the checked `Fuaran.Core.Idl` contract vocabulary (`spec/idl.json`).
- **`Fuaran.AI.Client`** (`src/Fuaran.AI.Client/`): HTTP completion, incremental UTF-16 and UTF-8 `byte[]` SSE streaming, and `Retry-After`-preserving error classification over `Fuaran.Transport`.
- **`Fuaran.AI.MVU`** (`src/Fuaran.AI.MVU/`): keyed, diff-cancellable `Fuaran.MVU` streaming model-call resource under `Principal.Agent` attribution, deterministic zero-network transcript replay, and pure schema-gated reference placement loop.
- **`Fuaran.AI.Structured`** (`src/Fuaran.AI.Structured/`): fail-closed `GrammarSupport` capability negotiation, bounded-depth (`1 <= D <= 24`) `Fuaran.Core.Idl` + runtime `SymbolTable` lowering and pre-compiled grammar carriage onto Anthropic, OpenAI (Chat + Responses), Gemini, `llama.cpp` (`GBNF`), and `vLLM` / `SGLang` (`XGrammar`, `LLGuidance`, `guided_json`, `structural_tag`), and total `StructuredCallOutcome<'T>` response and stream decoding (`Decoded`, `ProviderRefusal`, `TruncatedAtMaxTokens`, `DecodeFailed`).

Every packable project targets `net10.0`, references only `FSharp.Core` and published `Fuaran.Core.*` packages from `nuget.org`, and packs its F# sources under `fable/` for Fable compilation.

## Verification

Run the full repository gate locally with PowerShell 7, the .NET 10 SDK pinned in `global.json`, and Node 22+:

```powershell
pwsh ./verify.ps1
```

Apache-2.0. See `LICENSE`, `NOTICE`, `STABILITY.md`, and `DECISIONS.md`.
