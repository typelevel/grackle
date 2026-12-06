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

import cats.effect.{Deferred, IO}
import cats.effect.testkit.TestControl
import cats.syntax.all.*
import io.circe.Json
import io.circe.parser.decode
import io.opentelemetry.api.common.{AttributeKey as JAttributeKey, Attributes as JAttributes}
import io.opentelemetry.sdk.metrics.data.MetricData
import munit.CatsEffectSuite
import org.http4s.Status
import org.typelevel.log4cats.Logger
import org.typelevel.otel4s.context.LocalProvider
import org.typelevel.otel4s.oteljava.context.Context
import org.typelevel.otel4s.oteljava.testkit.metrics.MetricsTestkit
import org.typelevel.otel4s.trace.Tracer

import grackle.{Mapping, Result}
import grackle.circe.CirceMapping
import grackle.syntax.*

// Query that waits for a gate, so tests can read the metrics while the request runs.
class GateMapping(gate: Deferred[IO, Unit]) extends CirceMapping[IO] {
  val schema = schema"""type Query { waits: String! }"""
  val QueryType = schema.ref("Query")
  val typeMappings = TypeMappings.unchecked(
    ObjectMapping(
      QueryType,
      List(
        RootEffect.computeJson("waits")((_, _) => gate.get.as(Result(Json.fromString("done"))))
      )
    )
  )
}

class GraphQLMetricsSuite extends CatsEffectSuite {

  implicit val tracer: Tracer[IO] = Tracer.noop[IO]

  private val Duration = "graphql.server.request.duration"
  private val Active = "graphql.server.request.active"
  private val ErrorCount = "graphql.server.response.error_count"

  private val OpType = JAttributeKey.stringKey("graphql.operation.type")
  private val ErrorType = JAttributeKey.stringKey("error.type")

  // Runs `use` against a service with in-memory metrics.
  private def withMetrics[A](mapping: Mapping[IO])(
      use: (GraphQLService[IO], MetricsTestkit[IO]) => IO[A]
  ): IO[A] = {
    implicit val localProvider: LocalProvider[IO, Context] =
      LocalProvider.fromLiftIO[IO, Context]
    MetricsTestkit.inMemory[IO]().use { tk =>
      tk.meterProvider.get("test").flatMap { implicit meter =>
        for {
          service <- GraphQLService.unvalidated(mapping)
          a <- use(service, tk)
        } yield a
      }
    }
  }

  // Runs `run`, then returns the collected metrics.
  private def metricsOf(mapping: Mapping[IO])(
      run: GraphQLService[IO] => IO[Unit]
  ): IO[List[MetricData]] =
    withMetrics(mapping)((service, tk) => run(service) >> tk.collectMetrics)

  // Compiles and runs a document.
  private def http(document: String)(service: GraphQLService[IO]): IO[Unit] =
    TestService.run(service, document)

  private def metric(ms: List[MetricData], name: String): MetricData =
    ms.find(_.getName == name).getOrElse(fail(s"no $name in ${ms.map(_.getName)}"))

  // Attributes, sum and count of each histogram point.
  private def histogram(ms: List[MetricData], name: String): List[(JAttributes, Double, Long)] =
    metric(ms, name)
      .getHistogramData
      .getPoints
      .asScala
      .toList
      .map(p => (p.getAttributes, p.getSum, p.getCount))

  private def sums(ms: List[MetricData], name: String): List[(JAttributes, Long)] =
    metric(ms, name)
      .getLongSumData
      .getPoints
      .asScala
      .toList
      .map(p => (p.getAttributes, p.getValue))

  private def subscribe(id: String, query: String): FromClient =
    decode[FromClient](s"""{"id":"$id","type":"subscribe","payload":{"query":"$query"}}""")
      .valueOr(throw _)

  // Runs the messages on an initialized web-socket connection, on the virtual clock. Returns the
  // metrics from before the connection closes.
  private def webSocketMetrics(ms: FromClient*): IO[List[MetricData]] = {
    implicit val logger: Logger[IO] = BaseSuite.logger
    TestControl.executeEmbed {
      withMetrics(TestMapping) { (service, tk) =>
        BaseSuite.connectionResource(service).use {
          case (conn, _) =>
            conn.receive(FromClient.ConnectionInit()) >>
              ms.toList.traverse_(conn.receive) >>
              IO.sleep(200.millis) >>
              tk.collectMetrics
        }
      }
    }
  }

  test("A query records its duration and zero errors, with the operation type.") {
    metricsOf(SemconvMapping)(http("query { ok }")).map { ms =>
      val List((attrs, _, count)) = histogram(ms, Duration): @unchecked
      assertEquals(attrs.get(OpType), "query")
      assertEquals(Option(attrs.get(ErrorType)), None)
      assertEquals(count, 1L)
      assertEquals(
        histogram(ms, ErrorCount).map(p => (p._1.get(OpType), p._2, p._3)),
        List(("query", 0.0, 1L))
      )
      assertEquals(sums(ms, Active).map(p => (p._1.get(OpType), p._2)), List(("query", 0L)))
    }
  }

  // On the virtual clock, the request takes exactly the time that `slow` sleeps.
  test("The duration of a request is in seconds.") {
    TestControl.executeEmbed(metricsOf(OutcomeMapping)(http("query { slow }"))).map { ms =>
      assertEquals(metric(ms, Duration).getUnit, "s")
      assertEquals(histogram(ms, Duration).map(_._2), List(0.05))
    }
  }

  test(
    "A validation failure records error.type, the errors, and the operation type of the document.") {
    metricsOf(SemconvMapping)(http("query { nope }")).map { ms =>
      val List((attrs, _, _)) = histogram(ms, Duration): @unchecked
      assertEquals(attrs.get(OpType), "query")
      assertEquals(attrs.get(ErrorType), "GRAPHQL_VALIDATION_FAILED")
      assertEquals(
        histogram(ms, ErrorCount).map(p => (p._1.get(OpType), p._2, p._3)),
        List(("query", 1.0, 1L)))
      // The document parses, so the request counts as active until it ends.
      assertEquals(sums(ms, Active).map(p => (p._1.get(OpType), p._2)), List(("query", 0L)))
    }
  }

  test("A syntax error records error.type and the errors, with no operation type.") {
    metricsOf(SemconvMapping)(http("query { nope")).map { ms =>
      val List((attrs, _, _)) = histogram(ms, Duration): @unchecked
      assertEquals(Option(attrs.get(OpType)), None)
      assertEquals(attrs.get(ErrorType), "GRAPHQL_PARSE_FAILED")
      assertEquals(histogram(ms, ErrorCount).map(p => (p._2, p._3)), List((1.0, 1L)))
      // A request that does not parse never counts as active.
      assertEquals(
        ms.find(_.getName == Active).toList.flatMap(_.getLongSumData.getPoints.asScala),
        Nil
      )
    }
  }

  test("A field error records the code of the error as error.type.") {
    metricsOf(SemconvMapping)(http("query { coded }")).map { ms =>
      val List((attrs, _, _)) = histogram(ms, Duration): @unchecked
      assertEquals(attrs.get(ErrorType), "FORBIDDEN")
      assertEquals(histogram(ms, ErrorCount).map(_._2), List(1.0))
    }
  }

  // The cap on error events of a span does not cap the metric.
  test("A response with 11 errors records all of them.") {
    metricsOf(SemconvMapping)(http("query { overCap }")).map { ms =>
      assertEquals(histogram(ms, ErrorCount).map(_._2), List(11.0))
    }
  }

  test("A subscription over HTTP counts as one error of the response.") {
    metricsOf(SemconvMapping) { service =>
      new HttpRouteHandler(
        service,
        RequestContext.empty,
        RoutesConfig.Default,
        ResponseMediaType.GraphQL)
        .oneOffGet("subscription { events }", None, None, None)
        .map(response => assertEquals(response.status, Status.UnprocessableContent))
    }.map { ms =>
      val List((attrs, _, _)) = histogram(ms, Duration): @unchecked
      assertEquals(attrs.get(ErrorType), "GRAPHQL_OPERATION_NOT_SUPPORTED")
      assertEquals(attrs.get(OpType), "subscription")
      assertEquals(histogram(ms, ErrorCount).map(_._2), List(1.0))
    }
  }

  test("A subscription records the error count of each event, and one duration.") {
    metricsOf(SemconvMapping)(http("subscription { events }")).map { ms =>
      val List((attrs, _, count)) = histogram(ms, Duration): @unchecked
      assertEquals(attrs.get(OpType), "subscription")
      assertEquals(Option(attrs.get(ErrorType)), None)
      assertEquals(count, 1L)
      // Three events, one of them with one error.
      assertEquals(
        histogram(ms, ErrorCount).map(p => (p._1.get(OpType), p._2, p._3)),
        List(("subscription", 1.0, 3L))
      )
    }
  }

  test("A running request counts as active until it ends.") {
    Deferred[IO, Unit].flatMap { gate =>
      withMetrics(new GateMapping(gate)) { (service, tk) =>
        for {
          fiber <- http("query { waits }")(service).start
          // The counter exists once the document compiles.
          _ <-
            tk.collectMetrics
              .map(
                _.exists(m => m.getName == Active && sums(List(m), Active).exists(_._2 == 1L)))
              .iterateUntil(identity)
          _ <- gate.complete(())
          _ <- fiber.joinWithNever
          after <- tk.collectMetrics.map(sums(_, Active))
        } yield assertEquals(after.map(_._2), List(0L))
      }
    }
  }

  test("The trace records its metrics once, however often it ends.") {
    metricsOf(SemconvMapping) { service =>
      service
        .startRequest(RequestContext.empty, "query { ok }", None)
        .flatMap(t => t.end >> t.end)
    }.map { ms => assertEquals(histogram(ms, Duration).map(_._3), List(1L)) }
  }

  test("A compiler that raises records error.type and one error.") {
    metricsOf(SemconvMapping)(http("query { throws }")(_).attempt.void).map { ms =>
      val List((attrs, _, _)) = histogram(ms, Duration): @unchecked
      assertEquals(attrs.get(ErrorType), "java.lang.IllegalStateException")
      assertEquals(histogram(ms, ErrorCount).map(_._2), List(1.0))
    }
  }

  test(
    "An error result that ends a subscription records error.type, and counts its errors once.") {
    metricsOf(SemconvMapping)(http("subscription { fails }")).map { ms =>
      val List((attrs, _, _)) = histogram(ms, Duration): @unchecked
      assertEquals(attrs.get(ErrorType), "java.lang.IllegalStateException")
      assertEquals(attrs.get(OpType), "subscription")
      // Two events, the second with one error. The end records no other value.
      assertEquals(histogram(ms, ErrorCount).map(p => (p._2, p._3)), List((1.0, 2L)))
    }
  }

  test("A subscription that raises records error.type, and one error at its end.") {
    metricsOf(OutcomeMapping)(http("subscription { throws }")(_).attempt.void).map { ms =>
      val List((attrs, _, _)) = histogram(ms, Duration): @unchecked
      assertEquals(attrs.get(ErrorType), "java.lang.RuntimeException")
      assertEquals(attrs.get(OpType), "subscription")
      // No event recorded a count, so this is the count of the end.
      assertEquals(histogram(ms, ErrorCount).map(p => (p._2, p._3)), List((1.0, 1L)))
    }
  }

  test("A duplicate operation id over a web socket records error.type and one error.") {
    webSocketMetrics(subscribe("1", "subscription { ticks }"), subscribe("1", "query { slow }"))
      .map { ms =>
        // The duplicate fails. The close of the connection then ends the first operation.
        assertEquals(
          histogram(ms, Duration)
            .map(p => (p._1.get(OpType), Option(p._1.get(ErrorType)), p._3))
            .toSet,
          Set(("subscription", None, 1L), ("query", "GRAPHQL_OPERATION_ID_IN_USE".some, 1L))
        )
        assertEquals(
          histogram(ms, ErrorCount).collect {
            case (attrs, sum, count) if attrs.get(OpType) == "query" => (sum, count)
          },
          List((1.0, 1L))
        )
        assertEquals(
          sums(ms, Active).map(p => (p._1.get(OpType), p._2)).toSet,
          Set(("subscription", 0L), ("query", 0L))
        )
      }
  }

  test("A web-socket subscription that the client completes at once ends its request.") {
    webSocketMetrics(subscribe("1", "subscription { ticks }"), FromClient.Complete("1")).map {
      ms =>
        assertEquals(
          sums(ms, Active).map(p => (p._1.get(OpType), p._2)),
          List(("subscription", 0L))
        )
        assertEquals(histogram(ms, Duration).map(_._3), List(1L))
    }
  }
}
