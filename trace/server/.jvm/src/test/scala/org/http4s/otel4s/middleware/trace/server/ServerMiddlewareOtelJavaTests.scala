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
package otel4s.middleware.trace.server

import cats.effect.IO
import fs2.Stream
import munit.CatsEffectSuite
import org.typelevel.otel4s.Attribute
import io.opentelemetry.api.common.AttributeKey
import org.typelevel.otel4s.oteljava.testkit.trace.TracesTestkit
import org.typelevel.otel4s.trace.Tracer

class ServerMiddlewareOtelJavaTests extends CatsEffectSuite {

  test("can add attributes to the server span inside the middleware") {
    TracesTestkit.inMemory[IO]().use { testkit =>
      testkit.tracerProvider.get("test").flatMap { implicit tracer: Tracer[IO] =>
        val reqAttr = Attribute("request_id", "req-123")
        val bodyAttr = Attribute("altitude", "36,000 feet")

        val app: HttpApp[IO] = HttpApp[IO] { _ =>
          tracer.currentSpanOrThrow.flatMap(_.addAttribute(reqAttr)) *>
            IO.pure(
              Response[IO](Status.Ok).withBodyStream(
                Stream.eval(tracer.currentSpanOrThrow.flatMap(_.addAttribute(bodyAttr))).drain
              )
            )
        }

        val tracedApp = ServerMiddleware.default[IO].buildHttpApp(app)

        for {
          resp <- tracedApp.run(Request[IO]())
          _ <- resp.body.compile.drain
          spans <- testkit.finishedSpans
        } yield {
          val attributes = spans.head.getAttributes
          assertEquals(attributes.get(AttributeKey.stringKey(reqAttr.key.name)), reqAttr.value)
          assertEquals(attributes.get(AttributeKey.stringKey(bodyAttr.key.name)), bodyAttr.value)
        }
      }
    }
  }
}
