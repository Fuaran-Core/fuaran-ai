// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

namespace Fuaran.AI.Client

open System
open System.Threading
open Fuaran.Core
open Fuaran.AI
open Fuaran.Transport

/// How `IModelClient.Stream` pulls Server-Sent Events from `Fuaran.Transport.IHttpTransport`.
[<RequireQualifiedAccess>]
type StreamTransportMode =
    /// Stream UTF-16 text chunks through `HttpCall.streamWith` and `SseFraming.feedText` (compatible with every `IHttpTransport`, including `HttpTransport.ofSend`).
    | TextStream
    /// Pull raw UTF-8 `byte[]` chunks through `HttpCall.streamBytes` and `SseFraming.feedBytes`, abandoning the underlying `HttpByteStream` immediately on cancellation.
    | ByteStream

/// Configuration for a single vendor endpoint over `Fuaran.Transport`.
/// Pure protocol and transport configuration — contains zero model-selection routing, fallback chains, or prompt policy.
type ClientConfig = {
    /// Per-call credential accessor (never cached or logged by the client); return `None` only for unauthenticated local endpoints when `RequireApiKey = false`.
    ApiKey: unit -> string option
    /// True (default) when an absent/blank `ApiKey ()` fails closed locally with `ProviderError.Configuration`.
    RequireApiKey: bool
    /// Base origin URL (for example `"https://api.anthropic.com"` or an OpenAI-compatible gateway URL).
    BaseUrl: string
    /// Default model identifier used when `CallOptions.Model` is `None`.
    DefaultModel: string
    /// Additional static HTTP headers appended to every request.
    ExtraHeaders: (string * string) list
    /// Transport retry policy (`RetryPolicy.defaults` by default).
    RetryPolicy: RetryPolicy
    /// Overall per-call deadline (`RetryDecision.longest` by default).
    Deadline: TimeSpan
    /// Factory constructing the `RetryHost` (clock, sleeper, jitter, cancellation) for one call; override in tests for zero-wait deterministic virtual clocks.
    CreateRetryHost: CancellationToken -> RetryHost
    /// Text-chunk or byte-chunk SSE transport mode for `Stream` calls.
    StreamMode: StreamTransportMode
}

/// Companion constructors and modifiers for `ClientConfig`.
[<RequireQualifiedAccess>]
module ClientConfig =

    /// Create a default `ClientConfig` for `baseUrl`, `defaultModel`, and `apiKey` accessor.
    let create (baseUrl: string) (defaultModel: string) (apiKey: unit -> string option) : ClientConfig = {
        ApiKey = apiKey
        RequireApiKey = true
        BaseUrl = baseUrl
        DefaultModel = defaultModel
        ExtraHeaders = []
        RetryPolicy = RetryPolicy.defaults
        Deadline = RetryDecision.longest
        CreateRetryHost = RetryHost.system
        StreamMode = StreamTransportMode.TextStream
    }

    let withRetryPolicy (policy: RetryPolicy) (config: ClientConfig) : ClientConfig = {
        config with
            RetryPolicy = policy
    }

    let withDeadline (deadline: TimeSpan) (config: ClientConfig) : ClientConfig = { config with Deadline = deadline }

    let withRetryHost (createHost: CancellationToken -> RetryHost) (config: ClientConfig) : ClientConfig = {
        config with
            CreateRetryHost = createHost
    }

    let withExtraHeaders (headers: (string * string) list) (config: ClientConfig) : ClientConfig = {
        config with
            ExtraHeaders = headers
    }

    let withStreamMode (mode: StreamTransportMode) (config: ClientConfig) : ClientConfig = {
        config with
            StreamMode = mode
    }

    let withRequireApiKey (requireKey: bool) (config: ClientConfig) : ClientConfig = {
        config with
            RequireApiKey = requireKey
    }

/// Unified provider-neutral model completion and streaming client interface.
type IModelClient =
    abstract member Provider: ProviderFamily
    abstract member Surface: ApiSurface
    abstract member DefaultModel: string

    abstract member Complete:
        request: CallRequest * ?cancellationToken: CancellationToken -> Async<Result<CallResponse, ProviderError>>

    abstract member Stream:
        request: CallRequest * onEvent: (StreamEvent -> unit) * ?cancellationToken: CancellationToken ->
            Async<Result<CallResponse, ProviderError>>

/// Unified provider-neutral batch embeddings client interface.
type IEmbeddingsClient =
    abstract member ProviderId: string
    abstract member DefaultModel: string

    abstract member Embed:
        request: EmbeddingRequest * ?cancellationToken: CancellationToken ->
            Async<Result<EmbeddingResponse, ProviderError>>

module internal ClientExecution =

    let resolveToken (explicitOpt: CancellationToken option) : Async<CancellationToken> = async {
        match explicitOpt with
        | Some ct -> return ct
        | None -> return! Async.CancellationToken
    }

    /// Execute `work` observing `token` even if the caller started the outer `Async` without passing `token` to `Async.Start*`.
    let runWithCancellation (token: CancellationToken) (onCancelled: unit -> 'T) (work: Async<'T>) : Async<'T> =
        if token.IsCancellationRequested then
            async.Return(onCancelled ())
        else
            Async.FromContinuations(fun (cont, econt, _ccont) ->
                let settled = ref false

                let finish f =
                    if not settled.Value then
                        settled.Value <- true
                        f ()

                let reg = token.Register(fun () -> finish (fun () -> cont (onCancelled ())))

                let guarded = async {
                    try
                        let! res = work

                        finish (fun () ->
#if !FABLE_COMPILER
                            reg.Dispose()
#endif
                            if token.IsCancellationRequested then
                                cont (onCancelled ())
                            else
                                cont res)
                    with ex ->
                        finish (fun () ->
#if !FABLE_COMPILER
                            reg.Dispose()
#endif
                            if token.IsCancellationRequested then
                                cont (onCancelled ())
                            else
                                econt ex)
                }

                Async.StartImmediate(guarded, token))

    let resolveCredentials (config: ClientConfig) : Result<string option, ProviderError> =
        match config.ApiKey() with
        | Some key when not (String.IsNullOrWhiteSpace key) -> Ok(Some(key.Trim()))
        | _ when not config.RequireApiKey -> Ok None
        | _ -> Error(ProviderError.Configuration "Missing or empty provider API credential.")

    let resolveEffectiveModel
        (defaultModel: string)
        (options: CallOptions)
        : Result<string * ModelOverrideOutcome, ProviderError> =
        match options.Model with
        | Some m when not (String.IsNullOrWhiteSpace m) ->
            let clean = m.Trim()
            Ok(clean, ModelOverrideOutcome.OverrideHonoured clean)
        | _ ->
            if String.IsNullOrWhiteSpace defaultModel then
                Error(
                    ProviderError.Configuration
                        "Neither CallOptions.Model nor ClientConfig.DefaultModel specifies a non-empty model identifier."
                )
            else
                let clean = defaultModel.Trim()
                Ok(clean, ModelOverrideOutcome.ConfiguredModel clean)

    let mergeHeaders (baseHeaders: (string * string) list) (extra: (string * string) list) : (string * string) list =
        (baseHeaders, extra) ||> List.fold (fun acc (k, v) -> Headers.set k v acc)

    let serializeBody (doc: JDoc) : Result<string, ProviderError> =
        match JDoc.tryWrite doc with
        | Ok json -> Ok json
        | Error _ -> Error(ProviderError.Configuration "Failed to serialize request JDoc to JSON.")

    type VendorWireAdapter<'StreamState> = {
        Provider: ProviderFamily
        Surface: ApiSurface
        BuildUrl: string -> string -> bool -> string
        BuildHeaders: string option -> bool -> (string * string) list
        BuildRequest: string option -> bool -> CallRequest -> Result<JDoc, ProviderError>
        ReadResponse: string -> Result<CallResponse, ProviderError>
        InitialStreamState: 'StreamState
        StepStream: 'StreamState -> EventFrame -> 'StreamState * StreamEvent list
        FinalizeStream: 'StreamState -> 'StreamState * StreamEvent list
        StreamModel: 'StreamState -> string option
    }

    let makeModelClient
        (adapter: VendorWireAdapter<'StreamState>)
        (transport: IHttpTransport)
        (config: ClientConfig)
        : IModelClient =
        let complete (request: CallRequest) (token: CancellationToken) : Async<Result<CallResponse, ProviderError>> =
            runWithCancellation
                token
                (fun () -> Error(ProviderError.TransientNetwork "Operation cancelled."))
                (async {
                    match resolveCredentials config, resolveEffectiveModel config.DefaultModel request.Options with
                    | Error err, _ -> return Error err
                    | _, Error err -> return Error err
                    | Ok keyOpt, Ok(effectiveModel, modelOutcome) ->
                        match adapter.BuildRequest (Some config.DefaultModel) false request with
                        | Error err -> return Error err
                        | Ok reqDoc ->
                            match serializeBody reqDoc with
                            | Error err -> return Error err
                            | Ok bodyJson ->
                                let url = adapter.BuildUrl config.BaseUrl effectiveModel false
                                let headers = mergeHeaders (adapter.BuildHeaders keyOpt false) config.ExtraHeaders
                                let httpReq = HttpRequest.post url headers bodyJson

                                let call: HttpCall = {
                                    Request = httpReq
                                    IdempotencyKey = None
                                    Deadline = config.Deadline
                                }

                                let host = config.CreateRetryHost token

                                let! sendOutcome =
                                    HttpCall.sendWith
                                        ErrorClassifier.toTransportError
                                        host
                                        config.RetryPolicy
                                        transport
                                        call

                                match sendOutcome with
                                | Error retryFailure -> return Error(ErrorClassifier.ofRetryFailure [] retryFailure)
                                | Ok httpResp ->
                                    match adapter.ReadResponse httpResp.Body with
                                    | Error err -> return Error err
                                    | Ok parsed ->
                                        let finalModel = parsed.Model |> Option.orElse (Some effectiveModel)

                                        return
                                            Ok {
                                                parsed with
                                                    Model = finalModel
                                                    ModelOutcome = Some modelOutcome
                                            }
                })

        let stream
            (request: CallRequest)
            (onEvent: StreamEvent -> unit)
            (token: CancellationToken)
            : Async<Result<CallResponse, ProviderError>> =
            async {
                let accRef = ref StreamAccumulator.initial
                let activeCleanupRef: (unit -> unit) option ref = ref None

                let cancelledError () =
                    match activeCleanupRef.Value with
                    | Some cleanup -> cleanup ()
                    | None -> ()

                    let partial = StreamAccumulator.partialBlocks accRef.Value

                    if partial.IsEmpty then
                        Error(ProviderError.TransientNetwork "Operation cancelled.")
                    else
                        Error(ProviderError.StreamAborted(partial, "Operation cancelled."))

                return!
                    runWithCancellation
                        token
                        cancelledError
                        (async {
                            match
                                resolveCredentials config, resolveEffectiveModel config.DefaultModel request.Options
                            with
                            | Error err, _ -> return Error err
                            | _, Error err -> return Error err
                            | Ok keyOpt, Ok(effectiveModel, modelOutcome) ->
                                match adapter.BuildRequest (Some config.DefaultModel) true request with
                                | Error err -> return Error err
                                | Ok reqDoc ->
                                    match serializeBody reqDoc with
                                    | Error err -> return Error err
                                    | Ok bodyJson ->
                                        let url = adapter.BuildUrl config.BaseUrl effectiveModel true

                                        let headers =
                                            mergeHeaders (adapter.BuildHeaders keyOpt true) config.ExtraHeaders

                                        let httpReq = HttpRequest.post url headers bodyJson
                                        let host = config.CreateRetryHost token
                                        let vendorStateRef = ref adapter.InitialStreamState

                                        let processFrames (frames: EventFrame list) =
                                            for frame in frames do
                                                let nextVendorState, events =
                                                    adapter.StepStream vendorStateRef.Value frame

                                                vendorStateRef.Value <- nextVendorState

                                                for ev in events do
                                                    accRef.Value <- StreamAccumulator.step accRef.Value ev
                                                    onEvent ev

                                        let finalizeFrames () =
                                            let nextVendorState, tailEvents =
                                                adapter.FinalizeStream vendorStateRef.Value

                                            vendorStateRef.Value <- nextVendorState

                                            for ev in tailEvents do
                                                accRef.Value <- StreamAccumulator.step accRef.Value ev
                                                onEvent ev

                                        match config.StreamMode with
                                        | StreamTransportMode.TextStream ->
                                            let framerRef = ref SseFraming.initialText

                                            let call: HttpCall = {
                                                Request = httpReq
                                                IdempotencyKey = None
                                                Deadline = config.Deadline
                                            }

                                            let! streamOutcome =
                                                HttpCall.streamWith
                                                    ErrorClassifier.toTransportError
                                                    host
                                                    config.RetryPolicy
                                                    transport
                                                    call
                                                    (fun chunk ->
                                                        let nextFramer, frames =
                                                            SseFraming.feedText framerRef.Value chunk

                                                        framerRef.Value <- nextFramer
                                                        processFrames frames)

                                            match streamOutcome with
                                            | Error retryFailure ->
                                                let partial = StreamAccumulator.partialBlocks accRef.Value
                                                return Error(ErrorClassifier.ofRetryFailure partial retryFailure)
                                            | Ok _ ->
                                                finalizeFrames ()

                                                let finalModel =
                                                    adapter.StreamModel vendorStateRef.Value
                                                    |> Option.orElse (Some effectiveModel)

                                                return
                                                    StreamAccumulator.toResponse
                                                        finalModel
                                                        (Some modelOutcome)
                                                        accRef.Value

                                        | StreamTransportMode.ByteStream ->
                                            let byteReq = HttpByteRequest.ofText httpReq

                                            let byteCall: HttpByteCall = {
                                                HttpByteCall.Request = byteReq
                                                IdempotencyKey = None
                                                Deadline = config.Deadline
                                            }

                                            let! openedOutcome =
                                                HttpCall.streamBytes
                                                    ErrorClassifier.toTransportError
                                                    host
                                                    config.RetryPolicy
                                                    transport
                                                    byteCall

                                            match openedOutcome with
                                            | Error retryFailure ->
                                                return Error(ErrorClassifier.ofRetryFailure [] retryFailure)
                                            | Ok byteStream ->
                                                activeCleanupRef.Value <- Some byteStream.Abandon

                                                use _cancelReg =
#if FABLE_COMPILER
                                                    let _ = token.Register(fun () -> byteStream.Abandon())

                                                    { new IDisposable with
                                                        member _.Dispose() = ()
                                                    }
#else
                                                    token.Register(fun () -> byteStream.Abandon())
#endif

                                                let byteFramerRef = ref SseFraming.initialBytes
                                                let mutable readError: ProviderError option = None

                                                let rec pullLoop () = async {
                                                    if token.IsCancellationRequested || host.IsCancelled() then
                                                        byteStream.Abandon()
                                                        let partial = StreamAccumulator.partialBlocks accRef.Value

                                                        readError <-
                                                            Some(
                                                                if partial.IsEmpty then
                                                                    ProviderError.TransientNetwork
                                                                        "Operation cancelled."
                                                                else
                                                                    ProviderError.StreamAborted(
                                                                        partial,
                                                                        "Operation cancelled."
                                                                    )
                                                            )
                                                    else
                                                        let! nextChunkResult = async {
                                                            try
                                                                let! chunkOpt = byteStream.Next()
                                                                return Ok chunkOpt
                                                            with ex ->
                                                                return Error ex.Message
                                                        }

                                                        match nextChunkResult with
                                                        | Error msg ->
                                                            let partial = StreamAccumulator.partialBlocks accRef.Value

                                                            readError <-
                                                                Some(
                                                                    if partial.IsEmpty then
                                                                        ProviderError.TransientNetwork msg
                                                                    else
                                                                        ProviderError.StreamAborted(partial, msg)
                                                                )
                                                        | Ok None -> ()
                                                        | Ok(Some bytes) ->
                                                            let nextFramer, frames =
                                                                SseFraming.feedBytes byteFramerRef.Value bytes

                                                            byteFramerRef.Value <- nextFramer
                                                            processFrames frames
                                                            do! pullLoop ()
                                                }

                                                try
                                                    do! pullLoop ()
                                                finally
                                                    byteStream.Abandon()

                                                match readError with
                                                | Some err -> return Error err
                                                | None ->
                                                    finalizeFrames ()

                                                    let finalModel =
                                                        adapter.StreamModel vendorStateRef.Value
                                                        |> Option.orElse (Some effectiveModel)

                                                    return
                                                        StreamAccumulator.toResponse
                                                            finalModel
                                                            (Some modelOutcome)
                                                            accRef.Value
                        })
            }

        { new IModelClient with
            member _.Provider = adapter.Provider
            member _.Surface = adapter.Surface
            member _.DefaultModel = config.DefaultModel

            member _.Complete(request, ?cancellationToken) = async {
                let! token = resolveToken cancellationToken
                return! complete request token
            }

            member _.Stream(request, onEvent, ?cancellationToken) = async {
                let! token = resolveToken cancellationToken
                return! stream request onEvent token
            }
        }

/// Factory constructors for `IModelClient` over `Fuaran.Transport.IHttpTransport`.
[<RequireQualifiedAccess>]
module ModelClient =

    let private jsonHeaders (stream: bool) : (string * string) list = [
        "content-type", "application/json"
        "accept", (if stream then "text/event-stream" else "application/json")
    ]

    /// Create an Anthropic Messages (`POST /v1/messages`) `IModelClient`.
    let anthropic (transport: IHttpTransport) (config: ClientConfig) : IModelClient =
        let adapter: ClientExecution.VendorWireAdapter<Anthropic.StreamState> = {
            Provider = ProviderFamily.Anthropic
            Surface = ApiSurface.AnthropicMessages
            BuildUrl = fun baseUrl _model _stream -> Anthropic.messagesUrl baseUrl
            BuildHeaders =
                fun keyOpt stream ->
                    let auth =
                        match keyOpt with
                        | Some k -> [ "x-api-key", k ]
                        | None -> []

                    auth @ [ "anthropic-version", Anthropic.DefaultApiVersion ] @ jsonHeaders stream
            BuildRequest = Anthropic.buildRequestWith
            ReadResponse = Anthropic.readResponseJson
            InitialStreamState = Anthropic.initialStreamState
            StepStream = Anthropic.stepStream
            FinalizeStream = fun s -> s, []
            StreamModel = Anthropic.streamModel
        }

        ClientExecution.makeModelClient adapter transport config

    let private makeOpenAIChatFamily
        (family: ProviderFamily)
        (transport: IHttpTransport)
        (config: ClientConfig)
        : IModelClient =
        let adapter: ClientExecution.VendorWireAdapter<OpenAIChat.StreamState> = {
            Provider = family
            Surface = ApiSurface.OpenAIChatCompletions
            BuildUrl = fun baseUrl _model _stream -> OpenAIChat.chatCompletionsUrl baseUrl
            BuildHeaders =
                fun keyOpt stream ->
                    let auth =
                        match keyOpt with
                        | Some k -> [ "authorization", "Bearer " + k ]
                        | None -> []

                    auth @ jsonHeaders stream
            BuildRequest = OpenAIChat.buildRequestWith
            ReadResponse = OpenAIChat.readResponseJson
            InitialStreamState = OpenAIChat.initialStreamState
            StepStream = OpenAIChat.stepStream
            FinalizeStream = OpenAIChat.finalizeStream
            StreamModel = OpenAIChat.streamModel
        }

        ClientExecution.makeModelClient adapter transport config

    /// Create an OpenAI Chat Completions (`POST /v1/chat/completions`) `IModelClient`.
    let openAIChat (transport: IHttpTransport) (config: ClientConfig) : IModelClient =
        makeOpenAIChatFamily ProviderFamily.OpenAI transport config

    /// Create an OpenAI-compatible Chat Completions `IModelClient` for `providerId` against a custom `config.BaseUrl`.
    let openAICompatible (providerId: string) (transport: IHttpTransport) (config: ClientConfig) : IModelClient =
        let cleanId =
            if String.IsNullOrWhiteSpace providerId then
                "compatible"
            else
                providerId.Trim()

        makeOpenAIChatFamily (ProviderFamily.OpenAICompatible cleanId) transport config

    /// Create an OpenAI Responses API (`POST /v1/responses`) `IModelClient`.
    let openAIResponses (transport: IHttpTransport) (config: ClientConfig) : IModelClient =
        let adapter: ClientExecution.VendorWireAdapter<OpenAIResponses.StreamState> = {
            Provider = ProviderFamily.OpenAI
            Surface = ApiSurface.OpenAIResponses
            BuildUrl = fun baseUrl _model _stream -> OpenAIResponses.responsesUrl baseUrl
            BuildHeaders =
                fun keyOpt stream ->
                    let auth =
                        match keyOpt with
                        | Some k -> [ "authorization", "Bearer " + k ]
                        | None -> []

                    auth @ jsonHeaders stream
            BuildRequest = OpenAIResponses.buildRequestWith
            ReadResponse = OpenAIResponses.readResponseJson
            InitialStreamState = OpenAIResponses.initialStreamState
            StepStream = OpenAIResponses.stepStream
            FinalizeStream = fun s -> s, []
            StreamModel = OpenAIResponses.streamModel
        }

        ClientExecution.makeModelClient adapter transport config

    /// Create a Google Gemini (`generateContent` / `streamGenerateContent?alt=sse`) `IModelClient`.
    let gemini (transport: IHttpTransport) (config: ClientConfig) : IModelClient =
        let adapter: ClientExecution.VendorWireAdapter<Gemini.StreamState> = {
            Provider = ProviderFamily.Google
            Surface = ApiSurface.GeminiGenerateContent
            BuildUrl =
                fun baseUrl model stream ->
                    if stream then
                        Gemini.streamGenerateContentUrl baseUrl model
                    else
                        Gemini.generateContentUrl baseUrl model
            BuildHeaders =
                fun keyOpt stream ->
                    let auth =
                        match keyOpt with
                        | Some k -> [ "x-goog-api-key", k ]
                        | None -> []

                    auth @ jsonHeaders stream
            BuildRequest = Gemini.buildRequestWith
            ReadResponse = Gemini.readResponseJson
            InitialStreamState = Gemini.initialStreamState
            StepStream = Gemini.stepStream
            FinalizeStream = fun s -> s, []
            StreamModel = Gemini.streamModel
        }

        ClientExecution.makeModelClient adapter transport config

/// Factory constructors for `IEmbeddingsClient` over `Fuaran.Transport.IHttpTransport`.
[<RequireQualifiedAccess>]
module EmbeddingsClient =

    let private makeEmbeddingsClient
        (providerId: string)
        (buildUrl: string -> string -> string)
        (buildHeaders: string option -> (string * string) list)
        (buildReq: EmbeddingRequest -> Result<JDoc, ProviderError>)
        (readResp: string -> string -> Result<EmbeddingResponse, ProviderError>)
        (transport: IHttpTransport)
        (config: ClientConfig)
        : IEmbeddingsClient =
        let embed
            (request: EmbeddingRequest)
            (token: CancellationToken)
            : Async<Result<EmbeddingResponse, ProviderError>> =
            ClientExecution.runWithCancellation
                token
                (fun () -> Error(ProviderError.TransientNetwork "Operation cancelled."))
                (async {
                    let effectiveReq =
                        if
                            String.IsNullOrWhiteSpace request.Model
                            && not (String.IsNullOrWhiteSpace config.DefaultModel)
                        then
                            {
                                request with
                                    Model = config.DefaultModel.Trim()
                            }
                        else
                            request

                    match ClientExecution.resolveCredentials config with
                    | Error err -> return Error err
                    | Ok keyOpt ->
                        match buildReq effectiveReq with
                        | Error err -> return Error err
                        | Ok reqDoc ->
                            match ClientExecution.serializeBody reqDoc with
                            | Error err -> return Error err
                            | Ok bodyJson ->
                                let url = buildUrl config.BaseUrl effectiveReq.Model
                                let headers = ClientExecution.mergeHeaders (buildHeaders keyOpt) config.ExtraHeaders
                                let httpReq = HttpRequest.post url headers bodyJson

                                let call: HttpCall = {
                                    Request = httpReq
                                    IdempotencyKey = None
                                    Deadline = config.Deadline
                                }

                                let host = config.CreateRetryHost token

                                let! sendOutcome =
                                    HttpCall.sendWith
                                        ErrorClassifier.toTransportError
                                        host
                                        config.RetryPolicy
                                        transport
                                        call

                                match sendOutcome with
                                | Error retryFailure -> return Error(ErrorClassifier.ofRetryFailure [] retryFailure)
                                | Ok httpResp -> return readResp effectiveReq.Model httpResp.Body
                })

        { new IEmbeddingsClient with
            member _.ProviderId = providerId
            member _.DefaultModel = config.DefaultModel

            member _.Embed(request, ?cancellationToken) = async {
                let! token = ClientExecution.resolveToken cancellationToken
                return! embed request token
            }
        }

    /// Create an OpenAI Embeddings (`POST /v1/embeddings`) `IEmbeddingsClient`.
    let openAI (transport: IHttpTransport) (config: ClientConfig) : IEmbeddingsClient =
        makeEmbeddingsClient
            "openai"
            (fun baseUrl _model -> OpenAIChat.embeddingsUrl baseUrl)
            (fun keyOpt ->
                let auth =
                    match keyOpt with
                    | Some k -> [ "authorization", "Bearer " + k ]
                    | None -> []

                auth @ [ "content-type", "application/json"; "accept", "application/json" ])
            OpenAIChat.buildEmbeddingRequest
            (OpenAIChat.readEmbeddingResponseJson "openai")
            transport
            config

    /// Create an OpenAI-compatible Embeddings (`POST /v1/embeddings`) `IEmbeddingsClient` for `providerId`.
    let openAICompatible (providerId: string) (transport: IHttpTransport) (config: ClientConfig) : IEmbeddingsClient =
        let cleanId =
            if String.IsNullOrWhiteSpace providerId then
                "compatible"
            else
                providerId.Trim()

        makeEmbeddingsClient
            cleanId
            (fun baseUrl _model -> OpenAIChat.embeddingsUrl baseUrl)
            (fun keyOpt ->
                let auth =
                    match keyOpt with
                    | Some k -> [ "authorization", "Bearer " + k ]
                    | None -> []

                auth @ [ "content-type", "application/json"; "accept", "application/json" ])
            OpenAIChat.buildEmbeddingRequest
            (OpenAIChat.readEmbeddingResponseJson cleanId)
            transport
            config

    /// Create a Google Gemini (`POST /v1beta/models/<id>:batchEmbedContents`) `IEmbeddingsClient`.
    let gemini (transport: IHttpTransport) (config: ClientConfig) : IEmbeddingsClient =
        makeEmbeddingsClient
            "google"
            Gemini.batchEmbedContentsUrl
            (fun keyOpt ->
                let auth =
                    match keyOpt with
                    | Some k -> [ "x-goog-api-key", k ]
                    | None -> []

                auth @ [ "content-type", "application/json"; "accept", "application/json" ])
            Gemini.buildEmbeddingRequest
            Gemini.readEmbeddingResponseJson
            transport
            config
