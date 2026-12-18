# Fuaran.AI Wire & IDL Specification (`v0.1.0`)

This document specifies the canonical JSON wire representation and `Fuaran.Core.Idl` schema (`spec/idl.json`) for `Fuaran.AI`.

## 1. Document carrier and forward compatibility

All wire payloads are read and written through `Fuaran.Core.JDoc` (`JDoc.read` and `JDoc.tryWrite`):

- JSON `null` values, exact number token spellings (`DNum`), and authored object member ordering inside foreign `JDoc` payloads (`Unknown`, tool `input`, `inputSchema`, `OutputConstraint.JsonSchema`, and `GovernedBlock` payloads) are preserved losslessly.
- Tagged canonical unions carry a `"$type"` string discriminator using snake_case wire tags.
- Every vendor-facing tagged union reserves an `Unknown of JDoc` fallback:
  - During **decode**, any JSON object whose `"$type"` is absent or unrecognised decodes to `Unknown doc` carrying the entire `JDoc` value verbatim; an explicit `{"$type": "unknown", "raw": <doc>}` unwraps to `Unknown <doc>`.
  - During **encode**, `Unknown raw` emits `raw` directly whenever `raw` is a `DObj` that does not carry a recognised canonical `"$type"` tag (nor `"unknown"`), and wraps `{"$type": "unknown", "raw": raw}` otherwise. Consequently, both `decode (encode v) = Ok v` and `encode (decode foreignDoc) = foreignDoc` hold without data loss.
- Closed unions (`StreamEvent`, `ModelOverrideOutcome`) reject unrecognised `"$type"` tags with `DecodeCode.UnknownTag`.

## 2. Core domain unions and records

### 2.1 Ordered content blocks (`ContentBlock`)

| `$type` | Fields | Notes |
|---|---|---|
| `"text"` | `text: string` | Plain text or markdown content. |
| `"image"` | `source: ImageSource` | `base64` (`mediaType`, `data`), `url` (`mediaType?`, `url`), or `Unknown`. |
| `"tool_use"` | `id: string`, `name: string`, `input: JDoc` | Structured tool invocation requested by an assistant turn. |
| `"tool_result"` | `toolUseId: string`, `toolName?: string`, `content: ToolResultContent`, `isError: bool` | Tool execution outcome returned in a user turn; `toolName` preserves name-keyed correlation across providers. |
| `"thinking"` | `text: string`, `signature?: string` | Model reasoning block with optional opaque vendor verification signature. |
| `"redacted_thinking"` | `data: string` | Opaque vendor-redacted reasoning payload preserved across turns. |
| `"governed_block"` | `summary: string`, `payload?: JDoc`, `provenance: BlockProvenance` | Provenance-bearing artefact (`kind`, `request`, `factIds`, `withheld`, `citations`, `attributes`) whose `summary` is provider-safe. |
| _(any other / foreign)_ | raw `JDoc` | Decoded as `ContentBlock.Unknown`. |

### 2.2 Outcomes: `Usage`, `StopReason`, and `ProviderError`

- **`Usage`**: `inputTokens: int`, `outputTokens: int`, `cacheReadTokens?: int`, `cacheCreationTokens?: int`, `reasoningTokens?: int`, `reasoningSource?: string` (`"native"` | `"derived"` | `"provider_detail"` | unknown string). Omitted optional fields decode to `None` (unreported, distinct from `0`).
- **`StopReason`**: `"end_turn"` | `"tool_use"` | `"max_tokens"` | `"stop_sequence"` | `"content_filter"` | `"pause_turn"` | any vendor string (`StopReason.Unknown`).
- **`RetryAfter`**: `{ "delayMs": int64 }` (encoded as canonical `int64` string or integer on read, written as canonical `int64` decimal string per `Fuaran.Core.Idl` `TInt64` cross-host precision discipline).
- **`ProviderError`**: `"configuration"`, `"authentication"`, `"rate_limited"` (with `retryAfter?`), `"transient_server"` (with `retryAfter?`), `"transient_network"`, `"permanent_client"`, `"malformed_response"`, `"stream_aborted"`, `"retries_exhausted"`, `"unsupported_capability"`, `"schema_unsupported"`, or `Unknown of JDoc`.

### 2.3 Call options, role-projected `CacheHint`s, and `OutputConstraint`

- **`CallOptions`**: `model?: string`, `maxTokens?: int`, `temperature?: float`, `effort?: string` (`"low"` | `"medium"` | `"high"` | `"max"` | unknown), `thinking?: ThinkingMode`, `cacheHints: CacheHint list`, `toolChoice?: ToolChoice`, `responseSchema?: OutputConstraint`, `stopSequences: string list`.
- **`CacheHint`**: `{ "target": CacheTarget, "scope": CacheScope, "ttlSeconds"?: int }` where `CacheTarget` addresses `"tools"`, `"system_block"` (`index`), or `"message_block"` (`messageIndex`, `blockIndex`), and `CacheScope` distinguishes `"shared"` prefixes from `"role_projected"` (`projectionDigest`) and `"ephemeral_turn"` breakpoints.
- **`OutputConstraint`**: `"json_object"`, `"json_schema"` (`name`, `description?`, `schema: JDoc`, `strict: bool`), `"grammar"` (`syntax`, `definition`), or `Unknown of JDoc`.

### 2.4 Static `ModelCapabilities`

`ModelCapabilities` records static public vendor metadata only:
`provider`, `modelId`, `apiSurface`, `contextWindowTokens`, `maxOutputTokens`, `inputModalities`, `outputModalities`, `supportsStreaming`, `supportsToolUse`, `supportsParallelToolCalls`, `supportsPromptCaching`, `supportsThinking`, `supportsEffort`, and `structuredOutput`.

### 2.5 Closed `StreamEvent` and unified `Embeddings`

- **`StreamEvent`** (closed 7-case union): `"text_delta"`, `"tool_use_start"`, `"tool_input_delta"`, `"thinking_delta"`, `"usage_delta"`, `"message_stop"`, `"stream_error"`.
- **`Embeddings`**: `EmbeddingVersion` (`providerId`, `modelId`, `dimensions`, fingerprint `"<providerId>:<modelId>:dim=<n>"`), `EmbeddingRequest` (`model`, `inputs`, `dimensions?`), `EmbeddingVector` (`index`, `values`), and `EmbeddingResponse` (`version`, `vectors`, `usage?`).

## 3. Conformance corpus (`corpus/`)

`corpus/manifest.json` indexes all conformance fixtures across:

1. **`corpus/golden/`** — canonical `Fuaran.AI` JSON vectors covering ordered blocks, unknown-block lossless preservation (`null`, exact numeric tokens, nested objects), `CallRequest`, `CallResponse`, `ProviderError` with `RetryAfter`, `ModelCapabilities`, `StreamEvent` sequences, and `Embeddings`.
2. **`corpus/captures/`** — secret-scrubbed recorded vendor payloads for Anthropic Messages (response + SSE stream), OpenAI Chat Completions (response + SSE stream), OpenAI Responses API (response + SSE stream), and Google Gemini `generateContent` (response + SSE stream).
