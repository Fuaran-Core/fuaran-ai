# Stability

The version record of `Fuaran.AI`. Every packable package in this repository ships at the `<Version>` declared in `Directory.Build.props`. Newest first.

## How a change moves the version

The public surface is every public type, union case, record field, and module function of `Fuaran.AI`, `Fuaran.AI.Client`, `Fuaran.AI.MVU`, and `Fuaran.AI.Structured`, together with the canonical wire format documented in `spec/fuaran-ai.md` and `spec/idl.json`.

- **A new case on a closed union** (`StreamEvent`, `ModelOverrideOutcome`, `StreamTransportMode`, `ModelCallRun`, `ModelCallMessage`, `ModelCallMode`, `PlacementGateDecision`, `ToolDisposition`, `PlacementOutcome`, `PlacementPhase`, `PlacementMsg`, `GrammarFormat`, `WhitespaceMode`, `SymbolScope`, `StructuredRoot`, `CompiledConstraint`, `StructuredConstraint`, `StructuredError`, `StructuredCallOutcome`) or **a new field on a public record** (`SessionTaint`, `Message`, `ToolDefinition`, `Usage`, `CallOptions`, `CallRequest`, `CallResponse`, `ModelCapabilities`, `EmbeddingVersion`, `EmbeddingRequest`, `EmbeddingVector`, `EmbeddingResponse`, `ClientConfig`, `AgentIdentity`, `ModelCallSpec`, `PlacementWitness`, `PlacementBudget`, `PlacementConfig`, `PendingToolCall`, `PendingApproval`, `PlacementModel`, `SymbolTable`, `IdlConstraintSpec`, `NegotiatedConstraint`) or **a new member on a public interface** (`IModelClient`, `IEmbeddingsClient`) breaks exhaustive matches, record construction, or implementations and is breaking (moving the minor version while on `0.x`, and the major version from `1.0.0`).
- **Unions carrying `Unknown`** (`ContentBlock`, `ImageSource`, `ToolResultContent`, `MessageRole`, `ReasoningSplitSource`, `StopReason`, `EffortLevel`, `ThinkingMode`, `CacheScope`, `CacheTarget`, `ToolChoice`, `OutputConstraint`, `ProviderError`, `ProviderFamily`, `ApiSurface`, `Modality`, `StructuredOutputSupport`, `GrammarSupport`) preserve unrecognised wire payloads losslessly at runtime; adding a new F# union case still widens the F# match surface and follows the same version move rule.
- **A new module function or static catalogue entry** beside existing ones, without changing existing signatures or wire bytes, is additive.
- **A correction** that brings an implementation to its documented contract without moving any public signature is a patch.

A draft slot (untagged, unpublished) carries additive and initial-cut work without advancing its number until tagged and published.

## 0.3.0

Tagged `v0.3.0` and published to `nuget.org`. Adds total reverse vendor-request decoders (`readRequest`), the self-contained `SessionTaint` product join-semilattice, and monotonic `SessionTaint` threading through `Fuaran.AI.MVU.PlacementLoop`:

- **Total reverse vendor-request decoders and `SessionTaint` semilattice** (`Fuaran.AI`): `Anthropic.readRequest` / `readRequestJson`, `OpenAIChat.readRequest` / `readRequestJson`, `OpenAIResponses.readRequest` / `readRequestJson`, and `Gemini.readRequest` / `readRequestWith` / `readRequestJson` / `readRequestJsonWith` decoding outbound vendor wire JSON payloads back into typed `CallRequest` records (`System`, `Messages`, `ContentBlock.ToolUse`, `ContentBlock.ToolResult`, `Tools`, `CacheHints`, and `CallOptions`) with captured-corpus round-trip parity; plus `SessionTaint` (`{ PolicyRefs: Set<string>; AdHocDerived: bool }`) with join-semilattice operations, algebraic law checkers, and `JDoc` codecs.
- **Monotonic `SessionTaint` gating in `PlacementLoop`** (`Fuaran.AI.MVU`): `PlacementConfig.InitialTaint` (`PlacementConfig.withInitialTaint`), `PlacementModel.SessionTaint`, `PlacementWitness.DecideGate` receiving accumulated `SessionTaint` alongside `Principal.Agent`, `PlacementWitness.ClassifyToolOutput` and `PlacementWitness.ofTaintedDisposition`, and `PlacementMsg.SubmitTaintedUserBlocks` / `PlacementMsg.JoinSessionTaint`.

Dependencies:
- `Fuaran.AI`: `FSharp.Core` `10.1.300`, `Fuaran.Core.Wire` `0.48.0`, and `Fuaran.Core.Idl` `0.48.0`.
- `Fuaran.AI.Client`: `FSharp.Core` `10.1.300`, `Fuaran.AI` `0.3.0`, and `Fuaran.Transport` `0.2.1`.
- `Fuaran.AI.MVU`: `FSharp.Core` `10.1.300`, `Fuaran.AI` `0.3.0`, `Fuaran.AI.Client` `0.3.0`, and `Fuaran.MVU` `0.5.1`.
- `Fuaran.AI.Structured`: `FSharp.Core` `10.1.300`, `Fuaran.Core.Wire` `0.48.0`, `Fuaran.Core.Idl` `0.48.0`, and `Fuaran.AI` `0.3.0`.

## 0.2.0

Tagged `v0.2.0` and published to `nuget.org`. It adds `Fuaran.AI.Structured` and extends `Fuaran.AI` constrained-decoding capabilities and wire options:

- **Static grammar capability facts and constrained-decoding wire options** (`Fuaran.AI`): `GrammarSupport` (`StrictJsonSchema of maxDepth: int`, `ToolSchemaOnly`, `GbnfGrammar`, `XGrammar`, `LlGuidance`, `Unknown of JDoc`), `ModelCapabilities.GrammarSupport` (defaulting to `[]` when decoding `0.1.0` JSON payloads without `"grammarSupport"`), static self-hosted endpoint capability constructors (`ModelCatalogue.llamaCpp`, `ModelCatalogue.vllm`, `ModelCatalogue.sglang`), additive `OutputConstraint` cases (`StrictJsonSchema`, `GbnfGrammar`, `XGrammar`, `LlGuidance`, `StructuralTag`), vendor wire projections across `Anthropic`, `OpenAIChat` (including `llama.cpp` `"grammar"`, `vLLM` / `SGLang` `"guided_grammar"` with `"guided_decoding_backend"`, and `"structural_tag"`), `OpenAIResponses`, and `Gemini`, and normalized `StopReason.ContentFilter` classification on OpenAI Chat and OpenAI Responses `"refusal"` blocks and stream deltas.
- **Fail-closed constrained-decoding wire adapter and total outcome decoding** (`Fuaran.AI.Structured`): `GrammarFormat`, `WhitespaceMode`, `SymbolScope`, `SymbolTable` (including `ofMap` and `ofMapForIdl`), `StructuredRoot`, `CompiledConstraint` (accepting pre-compiled strict JSON Schema, GBNF, XGrammar, and LLGuidance artifacts directly), `IdlConstraintSpec`, `StructuredConstraint`, `StructuredError`, `NegotiatedConstraint`, `StructuredCallOutcome` (`Decoded`, `ProviderRefusal`, `TruncatedAtMaxTokens`, `DecodeFailed`, `TransportOrCapabilityError`), `IdlCompiler` (bounded-depth `1 <= D <= 24` lowering over `Fuaran.Core.Idl` `0.48.0`), `CapabilityNegotiator`, `StructuredStreamState`, `OutcomeDecoder`, and `StructuredCall`.

Dependencies:
- `Fuaran.AI`: `FSharp.Core` `10.1.300`, `Fuaran.Core.Wire` `0.48.0`, and `Fuaran.Core.Idl` `0.48.0`.
- `Fuaran.AI.Client`: `FSharp.Core` `10.1.300`, `Fuaran.AI` `0.2.0`, and `Fuaran.Transport` `0.2.1`.
- `Fuaran.AI.MVU`: `FSharp.Core` `10.1.300`, `Fuaran.AI` `0.2.0`, `Fuaran.AI.Client` `0.2.0`, and `Fuaran.MVU` `0.5.1`.
- `Fuaran.AI.Structured`: `FSharp.Core` `10.1.300`, `Fuaran.Core.Wire` `0.48.0`, `Fuaran.Core.Idl` `0.48.0`, and `Fuaran.AI` `0.2.0`.

## 0.1.0

Tagged `v0.1.0` and published to `nuget.org`. The initial foundation cut. It holds:

- **Ordered content blocks and messages** (`Fuaran.AI`): `MessageRole`, `ImageSource`, `WithheldCount`, `BlockProvenance`, `ToolResultContent`, `ContentBlock` (`Text`, `Image`, `ToolUse`, `ToolResult` with `isError` and optional `toolName`, `Thinking` with optional opaque `signature`, `RedactedThinking`, `GovernedBlock`, and `Unknown of JDoc`), `Message`, and `ToolDefinition`.
- **Outcomes and error taxonomy** (`Fuaran.AI`): `ReasoningSplitSource`, `Usage` (`InputTokens`, `OutputTokens`, `CacheReadTokens`, `CacheCreationTokens`, `ReasoningTokens`, `ReasoningSource`), `StopReason` (`Unknown of string`), `RetryAfter`, and `ProviderError` (carrying `RetryAfter` on rate-limit and transient-server refusals, plus `Unknown of JDoc`).
- **Call options, requests, and responses** (`Fuaran.AI`): `EffortLevel`, `ThinkingMode`, `CacheScope` (including `RoleProjected`), `CacheTarget`, `CacheHint`, `ToolChoice`, `OutputConstraint` (`JsonObject`, `JsonSchema`, `Grammar`, `Unknown`), `CallOptions`, `ModelOverrideOutcome`, `CallRequest`, and `CallResponse`.
- **Static model capabilities** (`Fuaran.AI`): `ProviderFamily`, `ApiSurface`, `Modality`, `StructuredOutputSupport`, `ModelCapabilities`, and `ModelCatalogue` (static public vendor facts only).
- **Streaming and embeddings** (`Fuaran.AI`): closed 7-case `StreamEvent` (`TextDelta`, `ToolUseStart`, `ToolInputDelta`, `ThinkingDelta`, `UsageDelta`, `MessageStop`, `StreamError`), `EventFrame`, `StreamAccumulator` (pure immutable stream-to-response assembly), `EmbeddingVersion` (with canonical fingerprint), `EmbeddingRequest`, `EmbeddingVector`, and `EmbeddingResponse`.
- **Pure vendor wire and SSE streaming reducers** (`Fuaran.AI`): `Anthropic` (`/v1/messages`), `OpenAIChat` (`/v1/chat/completions`, OpenAI-compatible origins, and `/v1/embeddings`), `OpenAIResponses` (`/v1/responses`), and `Gemini` (`generateContent`, `streamGenerateContent?alt=sse`, and `batchEmbedContents`).
- **Transport client, UTF-8 SSE framing, and `Retry-After` classification** (`Fuaran.AI.Client`): `SseFramerState`, `SseByteFramerState`, `SseFraming`, `ErrorClassifier`, `StreamTransportMode`, `ClientConfig`, `IModelClient`, `ModelClient`, `IEmbeddingsClient`, and `EmbeddingsClient` over `Fuaran.Transport`.
- **Cancellable MVU model-call resource and schema-gated reference placement loop** (`Fuaran.AI.MVU`): `AgentIdentity`, `ModelCallSpec`, `ModelCallRun`, `ModelCallMessage`, `ModelCallMode` (`Live` and deterministic zero-network `Replay` / `ofTranscriptMap`), `ModelCallResource` (`Shape.Stream` with `Trust.FromModel` stamping `Principal.Agent` attribution and immediate `CancellationToken` teardown on key diff), `ReferencePrompt` (minimal structural prompt boundary), `PlacementGateDecision`, `ToolDisposition` (`ContinueLoop` and `TurnEndingAnswer` with synthetic paired `ToolResult` and settled assistant history), `PlacementWitness`, `PlacementBudget`, `PlacementConfig`, `PendingToolCall`, `PendingApproval`, `PlacementOutcome`, `PlacementPhase`, `PlacementModel`, `PlacementMsg`, and `PlacementLoop` (`Fuaran.MVU` component and interpreter builders).
- **Lossless `JDoc` codecs and checked `Fuaran.Core.Idl` contract** (`Fuaran.AI.Codec`, `Fuaran.AI.ContractIdl`, `spec/idl.json`, `spec/fuaran-ai.md`) and two-layer conformance corpus (`corpus/golden/`, `corpus/captures/`).

Dependencies:
- `Fuaran.AI`: `FSharp.Core` `10.1.300`, `Fuaran.Core.Wire` `0.48.0`, and `Fuaran.Core.Idl` `0.48.0`.
- `Fuaran.AI.Client`: `FSharp.Core` `10.1.300`, `Fuaran.AI` `0.1.0`, and `Fuaran.Transport` `0.2.1`.
- `Fuaran.AI.MVU`: `FSharp.Core` `10.1.300`, `Fuaran.AI` `0.1.0`, `Fuaran.AI.Client` `0.1.0`, and `Fuaran.MVU` `0.5.1`.
