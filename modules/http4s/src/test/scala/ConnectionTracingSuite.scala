// Copyright (c) 2016-2025 Association of Universities for Research in Astronomy, Inc. (AURA)
// Copyright (c) 2016-2025 Grackle Contributors
//
// Licensed under the Apache License, Version 2.0 (the "License");
// you may not use this file except in compliance with the License.
// You may obtain a copy of the License at
//
//   http://www.apache.org/licenses/LICENSE-2.0
//
// Unless required by applicable law or agreed to in writing, software
// distributed under the License is distributed on an "AS IS" BASIS,
// WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
// See the License for the specific language governing permissions and
// limitations under the License.

package grackle.http4s

import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

import cats.effect.IO
import cats.effect.testkit.TestControl
import cats.syntax.all.*
import fs2.Stream
import io.circe.Json
import io.circe.parser.decode
import io.opentelemetry.api.common.AttributeKey as JAttributeKey
import io.opentelemetry.api.trace.{SpanKind, StatusCode}
import io.opentelemetry.sdk.trace.data.SpanData
import munit.CatsEffectSuite
import org.typelevel.log4cats.Logger
import org.typelevel.otel4s.semconv.experimental.attributes.GraphqlExperimentalAttributes.GraphqlOperationTypeValue
import org.typelevel.otel4s.trace.Tracer

import grackle.{Mapping, Result}

// Spans of operations over an in-process web-socket connection.
class ConnectionTracingSuite extends CatsEffectSuite {

  implicit val logger: Logger[IO] = BaseSuite.logger

  private def subscribe(id: String, query: String): FromClient =
    decode[FromClient](s"""{"id":"$id","type":"subscribe","payload":{"query":"$query"}}""")
      .fold(throw _, identity)

  // Runs `script` on an initialized connection under a `socket` span, which stands in for the
  // span current when the server reads a frame. Runs on the virtual clock. Returns all finished
  // spans.
  private def complete(id: String): FromClient =
    decode[FromClient](s"""{"id":"$id","type":"complete"}""").fold(throw _, identity)

  private def spansFrom(mapping: Mapping[IO])(
      script: Connection[IO] => IO[Unit]): IO[List[SpanData]] =
    TestControl.executeEmbed {
      TestService.tracesTestkit.use { tk =>
        tk.tracerProvider.get("test").flatMap { implicit tracer =>
          for {
            _ <- BaseSuite.connectionResource(TestService(mapping)).use {
              case (conn, _) =>
                Tracer[IO].span("socket").surround {
                  conn.receive(FromClient.ConnectionInit()) >>
                    script(conn) >>
                    IO.sleep(200.millis)
                }
            }
            spans <- tk.finishedSpans
          } yield spans
        }
      }
    }

  // Like `spansFrom`, with the messages as the script.
  private def spansOn(mapping: Mapping[IO])(ms: FromClient*): IO[List[SpanData]] =
    spansFrom(mapping)(conn => ms.toList.traverse_(conn.receive))

  private def spansOf(ms: FromClient*): IO[List[SpanData]] =
    spansOn(TestMapping)(ms*)

  private val OperationId = JAttributeKey.stringKey("connection.fromclient.id")
  private val ErrorType = JAttributeKey.stringKey("error.type")
  private val Canceled = JAttributeKey.booleanKey("graphql.routes.canceled")

  test("The span of a web-socket operation carries the operation id of the client.") {
    spansOf(subscribe("op-1", "query { echo(s: \\\"a\\\") }")).map { spans =>
      val op = spans
        .find(_.getName == "query")
        .getOrElse(fail(s"no query span in ${spans.map(_.getName)}"))
      assertEquals(op.getAttributes.get(OperationId), "op-1")
    }
  }

  // No server span from http4s encloses a web-socket operation, so the root span is the server span.
  test("The root span of a web-socket operation is a server span.") {
    spansOf(subscribe("op-1", "query { echo(s: \\\"a\\\") }")).map { spans =>
      val op = spans
        .find(_.getName == "query")
        .getOrElse(fail(s"no query span in ${spans.map(_.getName)}"))
      assertEquals(op.getKind, SpanKind.SERVER)
    }
  }

  test("The enclosing span does not get the operation id.") {
    spansOf(subscribe("op-1", "query { echo(s: \\\"a\\\") }")).map { spans =>
      val socket = spans.find(_.getName == "socket").getOrElse(fail("no socket span"))
      assertEquals(Option(socket.getAttributes.get(OperationId)), None)
    }
  }

  test(
    "Each event of a web-socket subscription carries the operation id as graphql.subscription.id."
  ) {
    spansOf(subscribe("sub-1", "subscription { echo(s: \\\"a\\\") }")).map { spans =>
      val events = spans.filter(_.getName == "GraphQL Subscription Event")
      assertEquals(events.length, 3)
      assert(
        events.forall(
          _.getAttributes.get(JAttributeKey.stringKey("graphql.subscription.id")) == "sub-1"
        )
      )
      val root = spans.find(_.getName == "subscription").getOrElse(fail("no subscription span"))
      assert(events.forall(_.getParentSpanId == root.getSpanId))
    }
  }

  test("A compile error over a web socket ends the root span with an error.") {
    spansOf(subscribe("op-2", "query { nope }")).map { spans =>
      // The document parses, so the root span takes the operation type as its name.
      val root = spans
        .find(_.getName == "query")
        .getOrElse(fail(s"no root span in ${spans.map(_.getName)}"))
      assertEquals(root.getStatus.getStatusCode, StatusCode.ERROR)
      assertEquals(root.getAttributes.get(OperationId), "op-2")
    }
  }

  test(
    "A duplicate operation id ends the root span of the duplicate with GRAPHQL_OPERATION_ID_IN_USE.") {
    spansOf(subscribe("op-5", "subscription { ticks }"), subscribe("op-5", "query { slow }"))
      .map { spans =>
        val roots = spans.filter(_.getAttributes.get(OperationId) == "op-5")
        // The close of the connection ends the first operation, with no error.
        assertEquals(roots.map(_.getName).toSet, Set("subscription", "query"))
        val first = roots.find(_.getName == "subscription").get
        val duplicate = roots.find(_.getName == "query").get
        assertEquals(first.getStatus.getStatusCode, StatusCode.UNSET)
        assertEquals(duplicate.getStatus.getStatusCode, StatusCode.ERROR)
        assertEquals(duplicate.getStatus.getDescription, "Operation id op-5 is already in use.")
        assertEquals(duplicate.getAttributes.get(ErrorType), "GRAPHQL_OPERATION_ID_IN_USE")
        assertEquals(
          duplicate.getEvents.asScala.toList.filter(_.getName == "graphql.error").length,
          1
        )
      }
  }

  test(
    "A query cancelled by a client complete does not end its execution span with an error.") {
    spansFrom(TestMapping) { conn =>
      conn.receive(subscribe("op-6", "query { slow }")) >>
        IO.sleep(100.millis) >>
        conn.receive(complete("op-6"))
    }.map { spans =>
      val exec = spans
        .find(_.getName == "GraphQL Operation Execution")
        .getOrElse(fail(s"no execution span in ${spans.map(_.getName)}"))
      assertEquals(exec.getStatus.getStatusCode, StatusCode.UNSET)
      assertEquals(Option(exec.getAttributes.get(Canceled)).map(_.booleanValue), Some(true))
      val root = spans.find(_.getName == "query").getOrElse(fail("no query span"))
      assertEquals(root.getStatus.getStatusCode, StatusCode.UNSET)
    }
  }

  test("A subscription event cancelled during delivery does not end its span with an error.") {
    TestControl.executeEmbed {
      TestService.tracesTestkit.use { tk =>
        tk.tracerProvider.get("test").flatMap { implicit tracer =>
          for {
            trace <- OperationTrace.start[IO](
              GraphQLMetrics.noop,
              RequestContext.empty,
              "subscription { ticks }",
              None,
              "sub-7".some,
              _ => None,
              org.typelevel.otel4s.trace.SpanKind.Server
            )
            fiber <- trace
              .subscription(GraphqlOperationTypeValue.Subscription)(
                Stream.emit(Result(Json.fromString("tick")))
              )
              .evalMap(_ => IO.never[Unit])
              .compile
              .drain
              .start
            _ <- IO.sleep(100.millis) >> fiber.cancel >> trace.end
            spans <- tk.finishedSpans
          } yield {
            val event = spans
              .find(_.getName == "GraphQL Subscription Event")
              .getOrElse(fail(s"no event span in ${spans.map(_.getName)}"))
            assertEquals(event.getStatus.getStatusCode, StatusCode.UNSET)
            assertEquals(
              Option(event.getAttributes.get(Canceled)).map(_.booleanValue),
              Some(true))
          }
        }
      }
    }
  }
}
