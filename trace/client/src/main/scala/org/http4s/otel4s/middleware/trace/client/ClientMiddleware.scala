/*
 * Copyright 2023 http4s.org
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package org.http4s
package otel4s.middleware
package trace
package client

import cats.effect.MonadCancelThrow
import cats.effect.Outcome
import cats.effect.Resource
import cats.effect.syntax.resource._
import cats.syntax.applicative._
import cats.syntax.flatMap._
import cats.syntax.functor._
import fs2.Stream
import org.http4s.client.Client
import org.http4s.client.Middleware
import org.http4s.otel4s.middleware.ErrorClassifier
import org.http4s.otel4s.middleware.PerRequestFilter
import org.typelevel.otel4s.Attributes
import org.typelevel.otel4s.trace.SpanKind
import org.typelevel.otel4s.trace.StatusCode
import org.typelevel.otel4s.trace.Tracer
import org.typelevel.otel4s.trace.TracerProvider

import scala.annotation.nowarn

/** A middleware for wrapping [[org.http4s.client.Client HTTP `Client`s]].
  *
  * Middlewares built with [[ClientMiddleware.builder]] add tracing.
  */
trait ClientMiddleware[F[_]] extends Middleware[F] {

  @deprecated("use `wrapClient` instead", since = "http4s-otel4s-middleware 0.14.0")
  final def wrap(client: Client[F]): Client[F] = wrapClient(client)

  /** @return the given [[org.http4s.client.Client `Client`]] modified with
    *         this middleware's functionality
    */
  def wrapClient(client: Client[F]): Client[F]

  /** @return the given [[org.http4s.client.Client `Client`]] modified with
    *         this middleware's functionality
    */
  final def apply(client: Client[F]): Client[F] = wrapClient(client)

  /** @return a middleware that modifies [[org.http4s.client.Client `Client`s]]
    *         using `that` middleware, and the resulting `Client` using this
    *         middleware
    */
  final def wrapMiddleware(that: Middleware[F]): ClientMiddleware[F] =
    client => wrapClient(that(client))
}

object ClientMiddleware {
  private[this] class Impl[F[_]: MonadCancelThrow](
      tracer: Tracer[F],
      spanDataProvider: SpanDataProvider,
      errorClassifier: ErrorClassifier,
      perRequestPropagationFilter: PerRequestFilter,
      perRequestTracingFilter: PerRequestFilter,
  ) extends ClientMiddleware[F] {
    def wrapClient(client: Client[F]): Client[F] =
      Client[F] { (req: Request[F]) => // Resource[F, Response[F]]
        tracer.meta.isEnabled.toResource.flatMap { tracerEnabled =>
          val reqPrelude = req.requestPrelude
          if (
            !tracerEnabled ||
            !perRequestTracingFilter(reqPrelude).isEnabled
          ) {
            client.run(req)
          } else {
            val reqNoBody = req.withBodyStream(Stream.empty)
            val shared = spanDataProvider.processSharedData(reqNoBody)
            val spanName = spanDataProvider.spanName(reqNoBody, shared)
            val reqAttributes = spanDataProvider.requestAttributes(reqNoBody, shared)

            MonadCancelThrow[Resource[F, *]].uncancelable { poll =>
              for {
                res <- tracer
                  .spanBuilder(spanName)
                  .withSpanKind(SpanKind.Client)
                  .addAttributes(reqAttributes)
                  .build
                  .resource
                span = res.span
                trace = res.trace
                traceHeaders <-
                  if (perRequestPropagationFilter(reqPrelude).isEnabled) {
                    // propagate onto empty headers because propagators can
                    // theoretically erase all the headers, even though they
                    // really shouldn't
                    Resource.eval(tracer.propagate(Headers.empty)).mapK(trace)
                  } else Resource.pure[F, Headers](Headers.empty)
                newReq = req.withHeaders(req.headers ++ traceHeaders)

                resp <- poll(client.run(newReq).mapK(trace)).guaranteeCase {
                  case Outcome.Succeeded(fa) =>
                    fa.evalMap { resp =>
                      val respAttributes =
                        spanDataProvider.responseAttributes(resp.withBodyStream(Stream.empty))
                      val isError = errorClassifier.isError(reqPrelude, resp.responsePrelude)
                      val errorAttributes =
                        if (isError)
                          spanDataProvider.errorAttributes(reqPrelude, resp.responsePrelude)
                        else Attributes.empty

                      span.addAttributes(respAttributes ++ errorAttributes) >> span
                        .setStatus(StatusCode.Error)
                        .whenA(isError)
                    }

                  case Outcome.Errored(e) =>
                    Resource.eval {
                      span.addAttributes(spanDataProvider.exceptionAttributes(e))
                    }

                  case Outcome.Canceled() =>
                    Resource.unit
                }
              } yield resp
            }
          }
        }
      }
  }

  /** A builder for [[`ClientMiddleware`]]s that add tracing. */
  final class Builder[F[_]: MonadCancelThrow] private[ClientMiddleware] (
      spanDataProvider: SpanDataProvider,
      errorClassifier: ErrorClassifier,
      perRequestPropagationFilter: PerRequestFilter,
      perRequestTracingFilter: PerRequestFilter,
  )(implicit tracerProvider: TracerProvider[F]) {
    private[this] def copy(
        errorClassifier: ErrorClassifier = this.errorClassifier,
        perRequestPropagationFilter: PerRequestFilter = this.perRequestPropagationFilter,
        perRequestTracingFilter: PerRequestFilter = this.perRequestTracingFilter,
    ): Builder[F] =
      new Builder(
        spanDataProvider = this.spanDataProvider,
        errorClassifier = errorClassifier,
        perRequestPropagationFilter = perRequestPropagationFilter,
        perRequestTracingFilter = perRequestTracingFilter,
      )

    /** Sets how to determine whether the status of a response represents an
      * error (default: [[ErrorClassifier.default]]).
      *
      * @example
      * {{{
      * // a `404` response is an expected outcome of this client's requests
      * builder.withErrorClassifier(ErrorClassifier.default.excluding(Status.NotFound))
      * }}}
      */
    def withErrorClassifier(errorClassifier: ErrorClassifier): Builder[F] =
      copy(errorClassifier = errorClassifier)

    @nowarn("cat=deprecation")
    private[ClientMiddleware] def withErrorClassifier(
        errorClassifier: org.http4s.otel4s.middleware.trace.ErrorClassifier
    ): Builder[F] = copy(errorClassifier = errorClassifier)

    /** Sets a filter that determines whether each request should propagate
      * tracing and other context information to the server (default: always
      * enabled).
      */
    def withPerRequestPropagationFilter(
        perRequestPropagationFilter: PerRequestFilter
    ): Builder[F] =
      copy(perRequestPropagationFilter = perRequestPropagationFilter)

    @nowarn("cat=deprecation")
    private[ClientMiddleware] def withPerRequestPropagationFilter(
        perRequestPropagationFilter: org.http4s.otel4s.middleware.trace.PerRequestFilter
    ): Builder[F] = copy(perRequestPropagationFilter = perRequestPropagationFilter)

    /** Sets a filter that determines whether each request and its response
      * should be traced (default: always enabled).
      */
    def withPerRequestTracingFilter(
        perRequestTracingFilter: PerRequestFilter
    ): Builder[F] =
      copy(perRequestTracingFilter = perRequestTracingFilter)

    @nowarn("cat=deprecation")
    private[ClientMiddleware] def withPerRequestTracingFilter(
        perRequestTracingFilter: org.http4s.otel4s.middleware.trace.PerRequestFilter
    ): Builder[F] = copy(perRequestTracingFilter = perRequestTracingFilter)

    /** @return a middleware that can wrap
      *         [[org.http4s.client.Client `Client`s]] to add tracing
      */
    def build: F[ClientMiddleware[F]] =
      ClientMiddleware.tracer[F].map(buildWithTracer)

    /** Like [[build]], but uses the given tracer instead of acquiring one
      * from the `TracerProvider`, so the middleware is built without an
      * effect.
      *
      * @note [[build]] uses the tracer from [[ClientMiddleware.tracer]];
      *       prefer that one, so spans keep this library's instrumentation
      *       scope, unless you have a reason to deviate from it.
      *
      * @return a middleware that can wrap
      *         [[org.http4s.client.Client `Client`s]] to add tracing
      */
    def buildWithTracer(tracer: Tracer[F]): ClientMiddleware[F] =
      new Impl(
        tracer = tracer,
        spanDataProvider = spanDataProvider,
        errorClassifier = errorClassifier,
        perRequestPropagationFilter = perRequestPropagationFilter,
        perRequestTracingFilter = perRequestTracingFilter,
      )
  }

  /** @return the tracer that [[Builder.build]] uses: one with this
    *         library's instrumentation scope (name, version and schema URL).
    *         Acquire it once and pass it to [[Builder.buildWithTracer]] to
    *         build any number of middlewares without an effect.
    */
  def tracer[F[_]](implicit tracerProvider: TracerProvider[F]): F[Tracer[F]] =
    tracerProvider
      .tracer("org.http4s.otel4s.middleware.client")
      .withVersion(org.http4s.otel4s.middleware.BuildInfo.version)
      .withSchemaUrl("https://opentelemetry.io/schemas/1.30.0")
      .get

  /** @return a [[`Builder`]] that uses the given [[`SpanDataProvider`]]
    * @see [[ClientSpanDataProvider.openTelemetry]] for creating OpenTelemetry-
    *      compliant providers
    */
  def builder[F[_]: MonadCancelThrow: TracerProvider](
      spanDataProvider: SpanDataProvider
  ): Builder[F] =
    new Builder(
      spanDataProvider = spanDataProvider,
      errorClassifier = ErrorClassifier.default,
      perRequestPropagationFilter = PerRequestFilter.alwaysEnabled,
      perRequestTracingFilter = PerRequestFilter.alwaysEnabled,
    )
}
