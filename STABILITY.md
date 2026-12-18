# Stability

The version record of `Fuaran.AI`. Every packable package in this repository ships at the `<Version>` declared in `Directory.Build.props`. Newest first.

## How a change moves the version

The public surface is every public type, union case, record field, and module function of `Fuaran.AI`, together with the canonical wire format documented in `spec/fuaran-ai.md` and `spec/idl.json`.

- **A new case on a closed union** (`StreamEvent`, `ModelOverrideOutcome`) or **a new field on a public record** (`Message`, `ToolDefinition`, `Usage`, `CallOptions`, `CallRequest`, `CallResponse`, `ModelCapabilities`, `EmbeddingVersion`, `EmbeddingRequest`, `EmbeddingVector`, `EmbeddingResponse`) breaks exhaustive matches or record construction and is breaking (moving the minor version while on `0.x`, and the major version from `1.0.0`).
- **Unions carrying `Unknown`** (`ContentBlock`, `ImageSource`, `ToolResultContent`, `MessageRole`, `ReasoningSplitSource`, `StopReason`, `EffortLevel`, `ThinkingMode`, `CacheScope`, `CacheTarget`, `ToolChoice`, `OutputConstraint`, `ProviderError`, `ProviderFamily`, `ApiSurface`, `Modality`, `StructuredOutputSupport`) preserve unrecognised wire payloads losslessly at runtime; adding a new F# union case still widens the F# match surface and follows the same version move rule.
- **A new module function or static catalogue entry** beside existing ones, without changing existing signatures or wire bytes, is additive.
- **A correction** that brings an implementation to its documented contract without moving any public signature is a patch.

A draft slot (untagged, unpublished) carries additive and initial-cut work without advancing its number until tagged and published.

## 0.1.0

A draft: not yet tagged or published. The initial foundation cut. It holds:

- **Ordered content blocks and messages** (`Fuaran.AI`): `MessageRole`, `ImageSource`, `WithheldCount`, `BlockProvenance`, `ToolResultContent`, `ContentBlock` (`Text`, `Image`, `ToolUse`, `ToolResult` with `isError` and optional `toolName`, `Thinking` with optional opaque `signature`, `RedactedThinking`, `GovernedBlock`, and `Unknown of JDoc`), `Message`, and `ToolDefinition`.
- **Outcomes and error taxonomy** (`Fuaran.AI`): `ReasoningSplitSource`, `Usage` (`InputTokens`, `OutputTokens`, `CacheReadTokens`, `CacheCreationTokens`, `ReasoningTokens`, `ReasoningSource`), `StopReason` (`Unknown of string`), `RetryAfter`, and `ProviderError` (carrying `RetryAfter` on rate-limit and transient-server refusals, plus `Unknown of JDoc`).
- **Call options, requests, and responses** (`Fuaran.AI`): `EffortLevel`, `ThinkingMode`, `CacheScope` (including `RoleProjected`), `CacheTarget`, `CacheHint`, `ToolChoice`, `OutputConstraint` (`JsonObject`, `JsonSchema`, `Grammar`, `Unknown`), `CallOptions`, `ModelOverrideOutcome`, `CallRequest`, and `CallResponse`.
- **Static model capabilities** (`Fuaran.AI`): `ProviderFamily`, `ApiSurface`, `Modality`, `StructuredOutputSupport`, `ModelCapabilities`, and `ModelCatalogue` (static public vendor facts only).
- **Streaming and embeddings** (`Fuaran.AI`): closed 7-case `StreamEvent` (`TextDelta`, `ToolUseStart`, `ToolInputDelta`, `ThinkingDelta`, `UsageDelta`, `MessageStop`, `StreamError`), `EventFrame`, `EmbeddingVersion` (with canonical fingerprint), `EmbeddingRequest`, `EmbeddingVector`, and `EmbeddingResponse`.
- **Lossless `JDoc` codecs and checked `Fuaran.Core.Idl` contract** (`Fuaran.AI.Codec`, `Fuaran.AI.ContractIdl`, `spec/idl.json`, `spec/fuaran-ai.md`) and two-layer conformance corpus (`corpus/golden/`, `corpus/captures/`).

Dependencies: `FSharp.Core` `10.1.300`, `Fuaran.Core.Wire` `0.48.0`, and `Fuaran.Core.Idl` `0.48.0`.
