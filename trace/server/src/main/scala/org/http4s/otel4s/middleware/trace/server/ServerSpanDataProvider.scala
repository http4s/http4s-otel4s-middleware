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
package otel4s.middleware.trace
package server

import org.http4s.headers.Forwarded
import org.http4s.otel4s.middleware.TypedAttributes
import org.http4s.otel4s.middleware.server.OriginalScheme
import org.http4s.otel4s.middleware.server.RouteClassifier
import org.http4s.otel4s.middleware.trace.redact.HeaderRedactor
import org.typelevel.otel4s.Attribute
import org.typelevel.otel4s.Attributes

/** Utility for creating built-in [[`SpanDataProvider`]]s for a server. */
object ServerSpanDataProvider {

  /** `Attribute` emission configuration. */
  private[this] final case class AttributeConfig(
      includeClientPort: Boolean = false,
      includeClientAddress: Boolean = true,
      includeNetworkPeerAddress: Boolean = true,
      includeUserAgentOriginal: Boolean = true,
      httpRequestHeaders: Option[HeaderRedactor] = None,
      httpResponseHeaders: Option[HeaderRedactor] = None,
  )

  /** Data shared by OpenTelemetry span name and request `Attributes`. */
  private[this] final case class OtelData(
      httpRequestMethod: Attribute[String],
      httpRoute: Option[Attribute[String]],
  ) {
    val requestMethodIsUnknown: Boolean =
      httpRequestMethod == TypedServerTraceAttributes.httpRequestMethodOther
  }

  /** An immutable builder for configuring a [[`SpanDataProvider`]] consistent
    * with OpenTelemetry semantic conventions.
    */
  sealed trait OpenTelemetryBuilder { self: SpanDataProvider =>

    /** Replaces the default known methods for attributes and span names. Matching is case-sensitive;
      * an empty set maps every method to `_OTHER` and uses `HTTP` in span names.
      * Use `TypedAttributes.DefaultKnownMethods` to extend the defaults.
      */
    def withKnownMethods(methods: Set[Method]): SpanDataProvider with OpenTelemetryBuilder

    /** Sets how to determine the route within the application from a request. */
    def withRouteClassifier(
        routeClassifier: RouteClassifier
    ): SpanDataProvider with OpenTelemetryBuilder

    /** Opts into providing the `client.port` `Attribute` for spans. */
    def optIntoClientPort: SpanDataProvider with OpenTelemetryBuilder

    /** Stops providing the `client.address` and `client.port` `Attribute`s for spans.
      * Takes precedence over `optIntoClientPort`, regardless of call order.
      * Use `optOutOfNetworkPeerAddress` as well to omit the caller's address on direct connections.
      * Header capture is configured separately.
      */
    def optOutOfClientAddress: SpanDataProvider with OpenTelemetryBuilder

    /** Stops providing the `network.peer.address` and `network.peer.port` `Attribute`s for spans.
      * Behind a proxy, these attributes describe the proxy rather than the original caller.
      */
    def optOutOfNetworkPeerAddress: SpanDataProvider with OpenTelemetryBuilder

    /** Stops providing the `user_agent.original` `Attribute` for spans.
      * Header capture is configured separately.
      */
    def optOutOfUserAgentOriginal: SpanDataProvider with OpenTelemetryBuilder

    /** Opts into providing the `http.request.header.<key>` `Attribute`s for
      * spans, the headers for which will be redacted by the given `redactor`.
      */
    def optIntoHttpRequestHeaders(
        redactor: HeaderRedactor
    ): SpanDataProvider with OpenTelemetryBuilder

    /** Opts into providing the `http.response.header.<key>` `Attribute`s for
      * spans, the headers for which will be redacted by the given `redactor`.
      */
    def optIntoHttpResponseHeaders(
        redactor: HeaderRedactor
    ): SpanDataProvider with OpenTelemetryBuilder
  }

  // https://opentelemetry.io/docs/specs/semconv/http/http-spans/#http-server-semantic-conventions
  private[this] final class OtelProvider(
      pathAndQueryRedactor: PathAndQueryRedactor,
      routeClassifier: RouteClassifier,
      attributeConfig: AttributeConfig,
      knownMethods: Set[Method],
  ) extends SpanDataProvider
      with OpenTelemetryBuilder {
    type Shared = OtelData

    def processSharedData[F[_]](request: Request[F]): OtelData =
      OtelData(
        httpRequestMethod =
          TypedServerTraceAttributes.httpRequestMethod(request.method, knownMethods),
        httpRoute = TypedServerTraceAttributes.httpRoute(request, routeClassifier),
      )

    def spanName[F[_]](request: Request[F], sharedProcessedData: OtelData): String = {
      val method =
        if (sharedProcessedData.requestMethodIsUnknown) "HTTP"
        else sharedProcessedData.httpRequestMethod.value
      sharedProcessedData.httpRoute
        .fold(method)(attr => s"$method ${attr.value}")
    }

    def requestAttributes[F[_]](request: Request[F], sharedProcessedData: OtelData): Attributes = {
      val b = Attributes.newBuilder
      val forwarded = request.headers.get[Forwarded]
      val scheme = OriginalScheme(request, forwarded)

      b += sharedProcessedData.httpRequestMethod
      b ++= TypedServerTraceAttributes.urlPath(request.uri.path, pathAndQueryRedactor)
      b ++= TypedServerTraceAttributes.urlScheme(scheme)
      // `error.type` handled by `responseAttributes` and `exceptionAttributes`
      if (sharedProcessedData.requestMethodIsUnknown) {
        b += TypedServerTraceAttributes.httpRequestMethodOriginal(request.method)
      }
      // `http.response.status_code` handled by `responseAttributes`
      b ++= sharedProcessedData.httpRoute
      // `network.protocol.name` not required because http4s only supports http
      //   and `Request#httpVersion` is always populated/available
      // `server.port` handled later with server.address
      b ++= TypedServerTraceAttributes.urlQuery(request.uri.query, pathAndQueryRedactor)
      // `client.port` handled here (see below)
      if (attributeConfig.includeClientAddress) {
        if (attributeConfig.includeClientPort) {
          TypedServerTraceAttributes.clientAddressAndPortForBuilder(request, forwarded)(b)
        } else b ++= TypedServerTraceAttributes.clientAddress(request, forwarded)
      }
      if (attributeConfig.includeNetworkPeerAddress) {
        request.remote.foreach { socketAddress =>
          b += TypedServerTraceAttributes.networkPeerAddress(socketAddress.host)
          b += TypedServerTraceAttributes.networkPeerPort(socketAddress.port)
        }
      }
      b += TypedServerTraceAttributes.networkProtocolVersion(request.httpVersion)
      // `server.port` handled here (see above)
      TypedServerTraceAttributes.serverAddressAndPortForBuilder(request, forwarded, scheme)(b)
      if (attributeConfig.includeUserAgentOriginal)
        b ++= TypedServerTraceAttributes.userAgentOriginal(request.headers)
      // `client.port` handled earlier with `client.address`
      // `http.request.body.size` not available to opt into at this time
      attributeConfig.httpRequestHeaders.foreach { redactor =>
        TypedServerTraceAttributes
          .httpRequestHeadersForBuilder(request.headers, redactor)(b)
      }
      // `http.request.size` not available to opt into at this time
      // `http.response.body.size` not available to opt into at this time
      // `http.response.header.<key>`s handled by `responseAttributes`
      // `http.response.size` not available to opt into at this time
      // `network.local.address` not available to opt into at this time
      // `network.local.port` not available to opt into at this time
      // `network.transport` not available to opt into at this time
      // `user_agent.synthetic.type` not available to opt into at this time

      b.result()
    }

    def responseAttributes[F[_]](response: Response[F]): Attributes = {
      val b = Attributes.newBuilder

      // `error.type` for a response status is provided by `errorAttributes`,
      // which the caller invokes only for statuses it considers to be errors;
      // `error.type` for a `Throwable` is provided by `exceptionAttributes`
      b += TypedServerTraceAttributes.httpResponseStatusCode(response.status)
      attributeConfig.httpResponseHeaders.foreach { redactor =>
        TypedServerTraceAttributes
          .httpResponseHeadersForBuilder(response.headers, redactor)(b)
      }

      b.result()
    }

    def exceptionAttributes(cause: Throwable): Attributes =
      Attributes(TypedServerTraceAttributes.errorType(cause))

    override def errorAttributes(request: RequestPrelude, response: ResponsePrelude): Attributes =
      Attributes(TypedServerTraceAttributes.errorType(response.status))

    private[this] def copy(
        routeClassifier: RouteClassifier = this.routeClassifier,
        attributeConfig: AttributeConfig = this.attributeConfig,
        knownMethods: Set[Method] = this.knownMethods,
    ): OtelProvider =
      new OtelProvider(
        this.pathAndQueryRedactor,
        routeClassifier,
        attributeConfig,
        knownMethods,
      )
    def withKnownMethods(methods: Set[Method]): OtelProvider =
      copy(knownMethods = methods)

    def withRouteClassifier(routeClassifier: RouteClassifier): OtelProvider =
      copy(routeClassifier = routeClassifier)
    def optIntoClientPort: OtelProvider =
      copy(attributeConfig = attributeConfig.copy(includeClientPort = true))
    def optOutOfClientAddress: OtelProvider =
      copy(attributeConfig = attributeConfig.copy(includeClientAddress = false))
    def optOutOfNetworkPeerAddress: OtelProvider =
      copy(attributeConfig = attributeConfig.copy(includeNetworkPeerAddress = false))
    def optOutOfUserAgentOriginal: OtelProvider =
      copy(attributeConfig = attributeConfig.copy(includeUserAgentOriginal = false))
    def optIntoHttpRequestHeaders(redactor: HeaderRedactor): OtelProvider =
      copy(attributeConfig = attributeConfig.copy(httpRequestHeaders = Some(redactor)))
    def optIntoHttpResponseHeaders(redactor: HeaderRedactor): OtelProvider =
      copy(attributeConfig = attributeConfig.copy(httpResponseHeaders = Some(redactor)))
  }

  /** @param redactor a redactor with which to sanitize requests' path and
    *                 query before using them as values for `Attribute`s.
    * @return a configurable [[`SpanDataProvider`]] following OpenTelemetry
    *         semantic conventions
    * @see [[https://opentelemetry.io/docs/specs/semconv/http/http-spans/#http-server]]
    */
  def openTelemetry(redactor: PathAndQueryRedactor): SpanDataProvider with OpenTelemetryBuilder =
    new OtelProvider(
      redactor,
      RouteClassifier.indeterminate,
      AttributeConfig(),
      TypedAttributes.DefaultKnownMethods,
    )
}
