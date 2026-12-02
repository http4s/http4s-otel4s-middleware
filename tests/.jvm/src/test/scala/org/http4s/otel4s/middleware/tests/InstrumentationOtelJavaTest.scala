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

package org.http4s.otel4s.middleware.tests

import cats.effect.IO
import cats.effect.Ref
import cats.effect.Resource
import fs2.Stream
import io.opentelemetry.api.baggage.Baggage
import io.opentelemetry.api.baggage.propagation.W3CBaggagePropagator
import io.opentelemetry.api.trace.propagation.W3CTraceContextPropagator
import io.opentelemetry.sdk.trace.data.SpanData
import munit.CatsEffectSuite
import org.http4s.Headers
import org.http4s.HttpApp
import org.http4s.Request
import org.http4s.Response
import org.http4s.client.Client
import org.http4s.otel4s.middleware.client.ClientInstrumentation
import org.http4s.otel4s.middleware.client.ClientTracingConfig
import org.http4s.otel4s.middleware.metrics.client.ClientMetricsConfig
import org.http4s.otel4s.middleware.metrics.server.ServerMetricsConfig
import org.http4s.otel4s.middleware.server.ServerInstrumentation
import org.http4s.otel4s.middleware.server.ServerTracingConfig
import org.http4s.otel4s.middleware.trace.client.ClientSpanDataProvider
import org.http4s.otel4s.middleware.trace.client.UriRedactor
import org.http4s.otel4s.middleware.trace.server.ServerSpanDataProvider
import org.http4s.syntax.literals._
import org.typelevel.ci.CIStringSyntax
import org.typelevel.otel4s.Attribute
import org.typelevel.otel4s.context.ContextManager
import org.typelevel.otel4s.metrics.MeterProvider
import org.typelevel.otel4s.oteljava.context.Context
import org.typelevel.otel4s.oteljava.testkit.trace.EventExpectation
import org.typelevel.otel4s.oteljava.testkit.trace.SpanContextExpectation
import org.typelevel.otel4s.oteljava.testkit.trace.SpanExpectation
import org.typelevel.otel4s.oteljava.testkit.trace.SpanExpectations
import org.typelevel.otel4s.oteljava.testkit.trace.StatusExpectation
import org.typelevel.otel4s.oteljava.testkit.trace.TracesTestkit
import org.typelevel.otel4s.trace.SpanContext
import org.typelevel.otel4s.trace.Tracer
import org.typelevel.otel4s.trace.TracerProvider

class InstrumentationOtelJavaTest extends CatsEffectSuite {
  private val redactor = new UriRedactor.OnlyRedactUserInfo {}
  private val remoteTrace = "0123456789abcdef0123456789abcdef"
  private val remoteSpan = "0123456789abcdef"

  private def testkit: Resource[IO, TracesTestkit[IO]] =
    TracesTestkit.inMemory[IO](
      _.addTextMapPropagators(
        W3CTraceContextPropagator.getInstance,
        W3CBaggagePropagator.getInstance,
      )
    )

  test("server current span records app and streaming mutations with the Java backend") {
    testkit.use { kit =>
      implicit val contextManager: ContextManager[IO] = kit.contextManager
      implicit val tracerProvider: TracerProvider[IO] = kit.tracerProvider
      implicit val meterProvider: MeterProvider[IO] = MeterProvider.noop[IO]
      for {
        tracer <- tracerProvider.get("test")
        wrap <- ServerInstrumentation.middleware[IO](
          ServerMetricsConfig.default,
          ServerTracingConfig(ServerSpanDataProvider.openTelemetry(redactor)),
        )
        mark = (phase: String) =>
          kit.localContext.ask[Context].flatMap { context =>
            IO(
              assertEquals(
                Baggage.fromContext(context.underlying).getEntryValue("tenant"),
                "request",
              )
            )
          } >> record(tracer, phase)
        request = Request[IO](headers =
          Headers(
            "traceparent" -> s"00-$remoteTrace-$remoteSpan-01",
            "baggage" -> "tenant=request",
          )
        ).withBodyStream(
          Stream
            .exec(mark("request"))
            .onFinalize(mark("request-cleanup"))
        )
        app = wrap(HttpApp[IO] { req =>
          mark("app") >> req.body.compile.drain.as(
            Response[IO]().withBodyStream(
              (Stream.exec(mark("body")) ++ Stream.emit(1.toByte))
                .onFinalize(mark("body-cleanup"))
            )
          )
        })
        _ <- tracer.span("caller").use { caller =>
          for {
            response <- app(request)
            _ <- assertCurrent(tracer, caller.context)
            unfinished <- kit.finishedSpans
            _ = assertEquals(unfinished, Nil)
            _ <- tracer.span("consumer").use { consumer =>
              response.body.evalMap(_ => assertCurrent(tracer, consumer.context)).compile.drain
            }
            _ <- assertCurrent(tracer, caller.context)
            outside <- kit.localContext.ask[Context]
            _ = assertEquals(Baggage.fromContext(outside.underlying).getEntryValue("tenant"), null)
          } yield ()
        }
        spans <- kit.finishedSpans
      } yield assertSpans(
        spans,
        withRecordedPhases(
          SpanExpectation
            .server("GET")
            .spanContext(SpanContextExpectation.any.traceIdHex(remoteTrace))
            .parentSpanContext(
              SpanContextExpectation.any.traceIdHex(remoteTrace).spanIdHex(remoteSpan).remote(true)
            ),
          List("app", "request", "request-cleanup", "body", "body-cleanup"),
        ),
      )
    }
  }

  test("client current span records acquisition and streaming mutations with the Java backend") {
    testkit.use { kit =>
      implicit val contextManager: ContextManager[IO] = kit.contextManager
      implicit val tracerProvider: TracerProvider[IO] = kit.tracerProvider
      implicit val meterProvider: MeterProvider[IO] = MeterProvider.noop[IO]
      for {
        tracer <- tracerProvider.get("test")
        received <- Ref.of[IO, Headers](Headers.empty)
        wrap <- ClientInstrumentation.middleware[IO](
          ClientMetricsConfig.default,
          ClientTracingConfig(ClientSpanDataProvider.openTelemetry(redactor)),
        )
        mark = (phase: String) => record(tracer, phase)
        client = wrap(Client[IO] { request =>
          Resource.eval(
            mark("acquire") >> received.set(request.headers) >> request.body.compile.drain.as(
              Response[IO]().withBodyStream(
                (Stream.exec(mark("body")) ++ Stream.emit(1.toByte))
                  .onFinalize(mark("body-cleanup"))
              )
            )
          )
        })
        request = Request[IO](uri = uri"https://example.test/items").withBodyStream(
          Stream
            .exec(mark("request"))
            .onFinalize(mark("request-cleanup"))
        )
        parent <- tracer.span("caller").use { caller =>
          client
            .run(request)
            .use { response =>
              for {
                _ <- assertCurrent(tracer, caller.context)
                unfinished <- kit.finishedSpans
                _ = assertEquals(unfinished, Nil)
                _ <- tracer.span("consumer").use { consumer =>
                  response.body.evalMap(_ => assertCurrent(tracer, consumer.context)).compile.drain
                }
                _ <- assertCurrent(tracer, caller.context)
              } yield ()
            }
            .as(caller.context)
        }
        spans <- kit.finishedSpans
        headers <- received.get
      } yield assertSpans(
        spans,
        withRecordedPhases(
          SpanExpectation
            .client("GET")
            .spanContext(SpanContextExpectation.any.traceIdHex(parent.traceIdHex))
            .parentSpanContextExact(parent)
            .where("request headers propagate the recording HTTP span") { span =>
              headers
                .get(ci"traceparent")
                .map(_.head.value)
                .contains(
                  s"00-${span.getTraceId}-${span.getSpanId}-${span.getSpanContext.getTraceFlags.asHex}"
                )
            },
          List("acquire", "request", "request-cleanup", "body", "body-cleanup"),
        ),
      )
    }
  }

  private def record(tracer: Tracer[IO], phase: String): IO[Unit] =
    tracer.currentSpanOrThrow.flatMap { span =>
      span.addAttribute(Attribute(s"test.$phase", "recorded")) >> span.addEvent(phase)
    }

  private def assertCurrent(tracer: Tracer[IO], expected: SpanContext): IO[Unit] =
    tracer.currentSpanContext.map(current => assertEquals(current, Some(expected)))

  private def withRecordedPhases(
      expected: SpanExpectation,
      phases: List[String],
  ): SpanExpectation =
    expected.hasEnded
      .status(StatusExpectation.unset)
      .attributesSubset(phases.map(phase => Attribute(s"test.$phase", "recorded")): _*)
      .exactlyEvents(EventExpectation.name(phases.head), phases.tail.map(EventExpectation.name): _*)

  private def assertSpans(spans: List[SpanData], expected: SpanExpectation): Unit = {
    assertEquals(spans.size, 3)
    SpanExpectations
      .checkAllDistinct(
        spans,
        expected,
        SpanExpectation.internal("caller").noParentSpanContext.attributesEmpty.eventCount(0),
        SpanExpectation.internal("consumer").attributesEmpty.eventCount(0),
      )
      .fold(mismatches => fail(SpanExpectations.format(mismatches)), identity)
  }
}
