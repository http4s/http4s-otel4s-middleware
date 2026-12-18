# Tracing and propagation

## Span names and attributes

`ClientSpanDataProvider.openTelemetry` and `ServerSpanDataProvider.openTelemetry` provide span
names and attributes that follow the OpenTelemetry HTTP semantic conventions. Client spans have
kind `Client`. Server spans have kind `Server`.

Span names contain a known request method and a URL template or route when configured, such as
`GET /users/{id}`. Unknown methods use `HTTP` in span names and `_OTHER` in the method
attribute.

Providers supply names, request attributes, response attributes and exception attributes.
Implement `SpanDataProvider` for custom behavior, or use the OpenTelemetry provider's builder
methods to add attributes. Header capture is disabled by default.

## URL and header redaction

A client provider needs a `UriRedactor`. A server provider needs a path and query redactor.
These control which parts of a URL appear in span attributes. For example:

```scala mdoc:silent
import org.http4s.otel4s.middleware.trace.client.{ClientSpanDataProvider, UriRedactor}
import org.http4s.otel4s.middleware.trace.redact.{HeaderRedactor, QueryRedactor}

val redactor = new UriRedactor.OnlyRedactUserInfo with QueryRedactor.RedactSensitive {
  override def sensitiveQueryParameters: Set[String] =
    QueryRedactor.DefaultSensitiveQueryParameters ++ Set("access_token", "api_key")
}
val spanDataProvider = ClientSpanDataProvider.openTelemetry(redactor)
  .optIntoHttpRequestHeaders(HeaderRedactor.default)
```

`OnlyRedactUserInfo` masks URI credentials but keeps paths, query values and fragments. Adding
`RedactSensitive` also masks values for selected query keys. Matching is **case-sensitive**.
Overriding `sensitiveQueryParameters` replaces the defaults, so extend the set when you want to
preserve them. Only the selected keys are masked. Check whether paths, fragments or other query
parameters contain sensitive values too.

Server providers accept a redactor such as `new PathRedactor.NeverRedact with
QueryRedactor.RedactSensitive {}`. If paths contain sensitive data, provide a redactor that
masks it. Redaction changes the span attributes. The HTTP request sent to the service stays the
same.

## Personal data

Server spans include `client.address`, `network.peer.address`, `network.peer.port`, and
`user_agent.original` by default. To omit these caller attributes from both the sampler and
finished spans, configure the server provider:

```scala mdoc:silent
import org.http4s.otel4s.middleware.trace.redact.PathRedactor
import org.http4s.otel4s.middleware.trace.server.ServerSpanDataProvider

val privateServerProvider = ServerSpanDataProvider
  .openTelemetry(new PathRedactor.NeverRedact with QueryRedactor.RedactSensitive {})
  .optOutOfClientAddress
  .optOutOfNetworkPeerAddress
  .optOutOfUserAgentOriginal
```

`optOutOfClientAddress` omits `client.address` and `client.port`. It takes precedence over
`optIntoClientPort` in either call order. `optOutOfNetworkPeerAddress` independently omits
`network.peer.address` and `network.peer.port`. Behind a reverse proxy, this lets you omit the
original caller's address while keeping the proxy's address for diagnostics. On direct
connections, the peer is the caller, so use both address opt-outs to omit the caller's IP.

`optOutOfUserAgentOriginal` omits `user_agent.original` independently. All three options work
with `ServerMiddleware` and `ServerInstrumentation` and leave other attributes unchanged.

The [HTTP server semantic conventions](https://opentelemetry.io/docs/specs/semconv/http/http-spans/#http-server)
classify the default caller attributes as Recommended and `client.port` as Opt-In.
[Recommended attributes may be disabled](https://opentelemetry.io/docs/specs/semconv/general/attribute-requirement-level/#recommended).
Server metrics do not include these caller attributes.

Header capture is configured separately. `HeaderRedactor.default` allows `Forwarded` and
`X-Forwarded-For` unredacted, so opting into request headers with that redactor still records
addresses as `http.request.header.*`. Use a header allowlist that excludes those headers.
Explicitly allowing `User-Agent` also records it despite the user-agent opt-out. Custom
providers and URL attributes can contain personal data too; these options only suppress the
listed built-in attributes.

To skip health-check spans based on a path or user agent, use a `PerRequestFilter` before span
creation. See [Filtering and errors](filtering.md).

## Context across a request

With combined client and server instrumentation, context flows like this:

```text
caller span
  └─ client HTTP span ── propagated request headers ──► server HTTP span
       request/response body effects                    app/response body effects
```

Client request propagation is enabled by default for traced requests. The server extracts the
incoming context, including baggage. Configure propagators on your otel4s backend. The
middleware uses those propagators to read and write context headers.

Request and response body effects keep the HTTP context even when they run later. The code that
consumes the body keeps its own context. Use the meter provider, tracer provider and context
manager from the same telemetry instance.

If the tracing filter disables tracing for a request, the combined middleware also skips context
injection on the client and context extraction on the server. Disabling only the propagation
filter still allows the client to create a local span. Metrics use a separate filter. See
[Filtering and errors](filtering.md).

## Response propagation

Server response propagation is disabled by default. Use
`ServerTracingConfig.withReversePropagationFilter` to choose which responses get context
headers. This setting does not affect context extraction from incoming requests. Other response
headers stay unchanged.

## When spans end

The combined middleware ends its span after recording metrics, once the body finishes or an
unread client response is released.

The tracing-only builders end spans at different points. Client spans end when the response
resource is released. Server spans end when the app returns a response. See [Streaming
lifecycle](streaming-lifecycle.md) before choosing an API.
