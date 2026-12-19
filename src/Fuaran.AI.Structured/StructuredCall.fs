// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

namespace Fuaran.AI.Structured

open Fuaran.Core
open Fuaran.AI

/// High-level fail-closed constrained-decoding facade coupling capability negotiation, wire building, and total decoding.
[<RequireQualifiedAccess>]
module StructuredCall =

    let negotiate
        (capabilities: ModelCapabilities)
        (constraintSpec: StructuredConstraint)
        (request: CallRequest)
        : Result<NegotiatedConstraint, StructuredError> =
        CapabilityNegotiator.negotiate capabilities constraintSpec request

    let buildRequest
        (capabilities: ModelCapabilities)
        (constraintSpec: StructuredConstraint)
        (request: CallRequest)
        : Result<NegotiatedConstraint * JDoc, StructuredError> =
        CapabilityNegotiator.buildVendorRequest capabilities constraintSpec request

    let buildStreamRequest
        (capabilities: ModelCapabilities)
        (constraintSpec: StructuredConstraint)
        (request: CallRequest)
        : Result<NegotiatedConstraint * JDoc, StructuredError> =
        CapabilityNegotiator.buildVendorStreamRequest capabilities constraintSpec request

    let decodeResponse
        (decoder: JDocDecoder<'T>)
        (negotiated: NegotiatedConstraint option)
        (response: CallResponse)
        : StructuredCallOutcome<'T> =
        OutcomeDecoder.decodeResponse decoder negotiated response

    let decodeJValResponse
        (decodeJVal: JVal -> Result<'T, string>)
        (negotiated: NegotiatedConstraint option)
        (response: CallResponse)
        : StructuredCallOutcome<'T> =
        OutcomeDecoder.decodeJValResponse decodeJVal negotiated response

    let decodeStream
        (decoder: JDocDecoder<'T>)
        (negotiated: NegotiatedConstraint option)
        (model: string option)
        (events: StreamEvent list)
        : StructuredCallOutcome<'T> =
        OutcomeDecoder.foldStream OutcomeDecoder.initialStreamState events
        |> OutcomeDecoder.finalizeStream decoder negotiated model

    let decodeJValStream
        (decodeJVal: JVal -> Result<'T, string>)
        (negotiated: NegotiatedConstraint option)
        (model: string option)
        (events: StreamEvent list)
        : StructuredCallOutcome<'T> =
        OutcomeDecoder.foldStream OutcomeDecoder.initialStreamState events
        |> OutcomeDecoder.finalizeJValStream decodeJVal negotiated model

    /// Execute a non-streaming constrained call, failing closed before invoking `complete` if capability negotiation refuses.
    let completeAsync
        (complete: CallRequest -> Async<Result<CallResponse, ProviderError>>)
        (capabilities: ModelCapabilities)
        (constraintSpec: StructuredConstraint)
        (decoder: JDocDecoder<'T>)
        (request: CallRequest)
        : Async<StructuredCallOutcome<'T>> =
        async {
            match CapabilityNegotiator.negotiate capabilities constraintSpec request with
            | Error err -> return StructuredCallOutcome.TransportOrCapabilityError err
            | Ok negotiated ->
                let! callResult = complete negotiated.Request

                return
                    match callResult with
                    | Error err ->
                        StructuredCallOutcome.TransportOrCapabilityError(StructuredError.ProviderCallFailed err)
                    | Ok response -> OutcomeDecoder.decodeResponse decoder (Some negotiated) response
        }

    /// Execute a streaming constrained call, failing closed before invoking `stream` if capability negotiation refuses.
    let streamAsync
        (stream: CallRequest -> (StreamEvent -> unit) -> Async<Result<CallResponse, ProviderError>>)
        (capabilities: ModelCapabilities)
        (constraintSpec: StructuredConstraint)
        (decoder: JDocDecoder<'T>)
        (onEvent: StreamEvent -> unit)
        (request: CallRequest)
        : Async<StructuredCallOutcome<'T>> =
        async {
            match CapabilityNegotiator.negotiate capabilities constraintSpec request with
            | Error err -> return StructuredCallOutcome.TransportOrCapabilityError err
            | Ok negotiated ->
                let acc = ref OutcomeDecoder.initialStreamState

                let! streamResult =
                    stream negotiated.Request (fun evt ->
                        acc.Value <- OutcomeDecoder.stepStream acc.Value evt
                        onEvent evt)

                return
                    match streamResult with
                    | Ok response -> OutcomeDecoder.decodeResponse decoder (Some negotiated) response
                    | Error(ProviderError.MalformedResponse _) ->
                        OutcomeDecoder.finalizeStream
                            decoder
                            (Some negotiated)
                            negotiated.Request.Options.Model
                            acc.Value
                    | Error err ->
                        StructuredCallOutcome.TransportOrCapabilityError(StructuredError.ProviderCallFailed err)
        }
