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

import scala.jdk.CollectionConverters.*

import cats.data.NonEmptyChain
import cats.effect.IO
import cats.syntax.all.*
import fs2.Stream
import io.circe.{Json, JsonObject}
import io.opentelemetry.api.common.AttributeKey as JAttributeKey
import io.opentelemetry.api.trace.{SpanKind, StatusCode}
import io.opentelemetry.sdk.trace.data.SpanData
import munit.CatsEffectSuite
import org.typelevel.otel4s.AnyValue
import org.typelevel.otel4s.oteljava.AttributeConverters.*
import org.typelevel.otel4s.trace.Tracer

import grackle.{Mapping, Problem, Result}
import grackle.Problem.PathSegment
import grackle.QueryCompiler.SelectElaborator
import grackle.circe.CirceMapping
import grackle.syntax.*

// Fields with each kind of GraphQL error.
object SemconvMapping extends CirceMapping[IO] {
  val schema = schema"""
    type Query {
      ok: String!, coded: String!, atCap: String!, overCap: String!,
      broken: String!, grackle: String!, throws: String!
    }
    type Subscription { events: String!, fails: String! }
  """
  val QueryType = schema.ref("Query")
  val SubscriptionType = schema.ref("Subscription")

  private val coded = Problem(
    "Not allowed.",
    locations = List((1, 9)),
    path = List(PathSegment.Name("coded")),
    extensions = JsonObject("code" -> Json.fromString("FORBIDDEN")).some
  )

  // A failure with the errors `e1` to `e<n>`.
  private def errors(n: Int): IO[Result[Json]] =
    IO.pure(Result.Failure(NonEmptyChain.fromSeq((1 to n).map(i => Problem(s"e$i"))).get))

  private val never: IO[Result[Json]] = IO.pure(Result(Json.fromString("never")))

  val typeMappings = TypeMappings.unchecked(
    ObjectMapping(
      QueryType,
      List(
        RootEffect.computeJson("ok")((_, _) => IO.pure(Result(Json.fromString("ok")))),
        RootEffect.computeJson("coded")((_, _) => IO.pure(Result.failure(coded))),
        // As many errors as `OperationTrace.MaxErrorEvents`, and one more.
        RootEffect.computeJson("atCap")((_, _) => errors(10)),
        RootEffect.computeJson("overCap")((_, _) => errors(11)),
        RootEffect.computeJson("broken")((_, _) =>
          IO.pure(Result.internalError(new IllegalStateException("boom")))),
        RootEffect.computeJson("grackle")((_, _) =>
          IO.pure(Result.internalError(GrackleException(coded)))),
        RootEffect.computeJson("throws")((_, _) => never)
      )
    ),
    ObjectMapping(
      SubscriptionType,
      List(
        RootStream.computeJson("events")((_, _) =>
          // A warning errors one event, and the subscription continues.
          Stream(
            Result(Json.fromString("a")),
            Result.Warning(NonEmptyChain.one(coded), Json.fromString("b")),
            Result(Json.fromString("c"))
          ).covary[IO]),
        // Internal errors are terminal on the web socket. Grackle turns field failures into
        // warnings, so this cannot give a failure.
        RootStream.computeJson("fails")((_, _) =>
          Stream(
            Result(Json.fromString("a")),
            Result.internalError[Json](new IllegalStateException("stream boom"))
          ).covary[IO])
      )
    )
  )

  // At compile time, `throws` raises like a throwing elaborator.
  override val selectElaborator = SelectElaborator {
    case (QueryType, "throws", _) => throw new IllegalStateException("compile boom")
  }
}

class SemconvSpanSuite extends CatsEffectSuite {

  private def str(name: String) = JAttributeKey.stringKey(name)

  private val Processing = str("graphql.processing.type")
  private val OpType = str("graphql.operation.type")
  private val OpName = str("graphql.operation.name")
  private val Hash = str("graphql.document.hash")
  private val ErrorType = str("error.type")
  private val ErrMessage = str("graphql.error.message")
  private val FieldPath = str("graphql.field.path")
  private val ErrCode = str("graphql.error.code")
  private val ExcType = str("exception.type")
  private val FullDoc = str(GraphQLService.FullDocumentKey.name)
  private val ErrCount = JAttributeKey.longKey("graphql.error.count")
  private val SubId = str("graphql.subscription.id")

  // Compiles and runs a document. Returns all finished spans.
  private def spansOf(
      document: String,
      operationName: Option[String] = None,
      mapping: Mapping[IO] = SemconvMapping
  ): IO[List[SpanData]] =
    TestService.tracesTestkit.use { tk =>
      tk.tracerProvider.get("test").flatMap { implicit tracer =>
        for {
          // A compile that raises fails the request, but the spans still finish.
          _ <- TestService.run(TestService(mapping), document, operationName).attempt
          spans <- tk.finishedSpans
        } yield spans
      }
    }

  private def root(spans: List[SpanData]): SpanData =
    spans
      .find(_.getAttributes.get(Processing) == "request")
      .getOrElse(fail(s"no root span in ${spans.map(_.getName)}"))

  private def named(spans: List[SpanData], name: String): SpanData =
    spans.find(_.getName == name).getOrElse(fail(s"no $name span in ${spans.map(_.getName)}"))

  private def errorEvents(span: SpanData) =
    span.getEvents.asScala.toList.filter(_.getName == "graphql.error")

  test("The root span is an internal span named after the operation type.") {
    spansOf("query Q { ok }", "Q".some).map { spans =>
      val r = root(spans)
      assertEquals(r.getName, "query")
      assertEquals(r.getKind, SpanKind.INTERNAL)
      assertEquals(r.getAttributes.get(OpType), "query")
      assertEquals(r.getAttributes.get(OpName), "Q")
      assertEquals(r.getAttributes.get(Hash), OperationTrace.documentHash("query Q { ok }"))
      assertEquals(r.getStatus.getStatusCode, StatusCode.UNSET)
      assertEquals(Option(r.getAttributes.get(ErrorType)), None)
    }
  }

  test("Validation and execution are child spans of the root span.") {
    spansOf("query { ok }").map { spans =>
      val r = root(spans)
      val v = named(spans, "GraphQL Document Validation")
      val e = named(spans, "GraphQL Operation Execution")
      assertEquals(v.getParentSpanId, r.getSpanId)
      assertEquals(e.getParentSpanId, r.getSpanId)
      assertEquals(v.getAttributes.get(Processing), "validate")
      assertEquals(e.getAttributes.get(Processing), "execute")
      assertEquals(e.getAttributes.get(OpType), "query")
    }
  }

  test("An empty operation name is omitted.") {
    spansOf("query { ok }", "".some).map { spans =>
      assertEquals(Option(root(spans).getAttributes.get(OpName)), None)
    }
  }

  test(
    "A syntax error fails the root span with GRAPHQL_PARSE_FAILED, no operation type, and an error event.") {
    spansOf("query { ok").map { spans =>
      val r = root(spans)
      assertEquals(r.getName, "GraphQL Operation")
      assertEquals(r.getStatus.getStatusCode, StatusCode.ERROR)
      assertEquals(r.getAttributes.get(ErrorType), "GRAPHQL_PARSE_FAILED")
      assertEquals(Option(r.getAttributes.get(OpType)), None)
      assertEquals(errorEvents(r).length, 1)
      assertEquals(
        named(spans, "GraphQL Document Validation").getStatus.getStatusCode,
        StatusCode.ERROR
      )
    }
  }

  test(
    "A validation error gives GRAPHQL_VALIDATION_FAILED, and the operation type of the document.") {
    spansOf("query {\n  nope\n}").map { spans =>
      val r = root(spans)
      assertEquals(r.getAttributes.get(ErrorType), "GRAPHQL_VALIDATION_FAILED")
      assertEquals(r.getName, "query")
      assertEquals(r.getAttributes.get(OpType), "query")
      val ev = errorEvents(r).head.getAttributes
      assert(ev.get(ErrMessage).contains("nope"), ev.get(ErrMessage))
      assertEquals(ev.get(OpType), "query")
      // An error with no path has no path attribute, not an empty one.
      assertEquals(Option(ev.get(FieldPath)), None)
    }
  }

  test("A failed compile takes the type of the operation that the operation name selects.") {
    spansOf("query A { ok } mutation B { nope }", "B".some).map { spans =>
      val r = root(spans)
      assertEquals(r.getStatus.getStatusCode, StatusCode.ERROR)
      assertEquals(r.getName, "mutation")
      assertEquals(r.getAttributes.get(OpType), "mutation")
    }
  }

  test("A failed compile that selects no operation gives no operation type.") {
    spansOf("query A { ok } query B { ok }").map { spans =>
      val r = root(spans)
      assertEquals(r.getStatus.getStatusCode, StatusCode.ERROR)
      assertEquals(r.getName, "GraphQL Operation")
      assertEquals(Option(r.getAttributes.get(OpType)), None)
    }
  }

  test("A field that needs authentication gives error.type UNAUTHENTICATED.") {
    spansOf("query { ok }", mapping = IntrospectionMapping[IO](SemconvMapping.schema)).map {
      spans =>
        val r = root(spans)
        assertEquals(r.getAttributes.get(ErrorType), "UNAUTHENTICATED")
        assertEquals(r.getAttributes.get(OpType), "query")
        val ev = errorEvents(r).head.getAttributes
        assertEquals(ev.get(ErrCode), "UNAUTHENTICATED")
        assertEquals(ev.get(ErrMessage), "Field 'ok' requires authentication.")
    }
  }

  test(
    "A failed compile parses the document once more at most, however often the trace asks.") {
    implicit val tracer: Tracer[IO] = Tracer.noop[IO]
    val count = new java.util.concurrent.atomic.AtomicInteger(0)
    val parses = { (doc: String) =>
      count.incrementAndGet()
      SemconvMapping.graphQLParser.parseText(doc).toOption
    }
    for {
      trace <- OperationTrace.start(
        GraphQLMetrics.noop[IO],
        RequestContext.empty,
        "query { nope }",
        None,
        None,
        parses,
        org.typelevel.otel4s.trace.SpanKind.Internal
      )
      _ <- trace.validation(
        _ => fail("no operation"),
        _ => trace.documentParses.value.toString)(
        IO.pure(Result.failure("nope"))
      )
      _ = (trace.documentParses.value, trace.documentParses.value)
      _ <- trace.end
    } yield assertEquals(count.get, 1)
  }

  test("A field error with a code sets error.type to the code, with the path on the event.") {
    spansOf("query { coded }").map { spans =>
      val r = root(spans)
      assertEquals(r.getStatus.getStatusCode, StatusCode.ERROR)
      assertEquals(r.getAttributes.get(ErrorType), "FORBIDDEN")
      assertEquals(r.getAttributes.get(ErrCount).longValue, 1L)
      val ev = errorEvents(r).head.getAttributes
      assertEquals(ev.get(ErrMessage), "Not allowed.")
      assertEquals(ev.get(FieldPath), "coded")
      assertEquals(
        ev.toScala.get(OperationTrace.DocumentLocations).map(_.value),
        AnyValue
          .seq(
            List(AnyValue.map(Map("line" -> AnyValue.long(1), "column" -> AnyValue.long(9)))))
          .some
      )
      assertEquals(ev.get(ErrCode), "FORBIDDEN")
      assertEquals(ev.get(OpType), "query")
      assertEquals(
        named(spans, "GraphQL Operation Execution").getAttributes.get(ErrorType),
        "FORBIDDEN"
      )
    }
  }

  test("A response with 10 errors gets an error event for each of them.") {
    spansOf("query { atCap }").map { spans =>
      val r = root(spans)
      assertEquals(
        errorEvents(r).map(_.getAttributes.get(ErrMessage)),
        (1 to 10).toList.map(i => s"e$i"))
      assertEquals(r.getAttributes.get(ErrCount).longValue, 10L)
      assertEquals(r.getAttributes.get(ErrorType), "GRAPHQL_EXECUTION_FAILED")
    }
  }

  test(
    "A response with 11 errors gets 10 error events, and graphql.error.count holds the total.") {
    spansOf("query { overCap }").map { spans =>
      val r = root(spans)
      assertEquals(
        errorEvents(r).map(_.getAttributes.get(ErrMessage)),
        (1 to 10).toList.map(i => s"e$i"))
      assertEquals(r.getAttributes.get(ErrCount).longValue, 11L)
    }
  }

  test("An internal error carries the exception on the same error event.") {
    spansOf("query { broken }").map { spans =>
      val r = root(spans)
      assertEquals(r.getAttributes.get(ErrorType), "java.lang.IllegalStateException")
      val evs = errorEvents(r)
      assertEquals(evs.length, 1)
      assertEquals(evs.head.getAttributes.get(ExcType), "java.lang.IllegalStateException")
      assertEquals(r.getEvents.asScala.count(_.getName == "exception"), 0)
    }
  }

  test("An internal error that holds GraphQL errors records them, not the exception.") {
    spansOf("query { grackle }").map { spans =>
      val r = root(spans)
      assertEquals(r.getAttributes.get(ErrorType), "FORBIDDEN")
      val evs = errorEvents(r).map(_.getAttributes)
      assertEquals(evs.map(_.get(ErrMessage)), List("Not allowed."))
      assertEquals(evs.map(_.get(ErrCode)), List("FORBIDDEN"))
      assertEquals(evs.map(e => Option(e.get(ExcType))), List(None))
    }
  }

  test("Each subscription result gets an event span, which holds the errors of that event.") {
    spansOf("subscription { events }").map { spans =>
      val r = root(spans)
      val events = spans.filter(_.getName == "GraphQL Subscription Event")
      assertEquals(r.getName, "subscription")
      assertEquals(events.length, 3)
      assert(events.forall(_.getParentSpanId == r.getSpanId))
      // Only the second event has an error. Its span holds the count and the type of that error.
      assertEquals(
        events.sortBy(_.getStartEpochNanos).map { e =>
          (
            e.getStatus.getStatusCode,
            Option(e.getAttributes.get(ErrCount)).map(_.longValue),
            Option(e.getAttributes.get(ErrorType)))
        },
        List(
          (StatusCode.UNSET, None, None),
          (StatusCode.ERROR, Some(1L), Some("FORBIDDEN")),
          (StatusCode.UNSET, None, None)
        )
      )
      assertEquals(errorEvents(r), Nil)
      assertEquals(r.getStatus.getStatusCode, StatusCode.UNSET)
      // A field error is not an internal error, so the document stays out.
      assertEquals(Option(r.getAttributes.get(FullDoc)), None)
      assertEquals(events.head.getAttributes.get(Processing), "subscription_event")
      assertEquals(Option(events.head.getAttributes.get(SubId)), None)
    }
  }

  test(
    "An error result that ends a subscription fails the root span, and its events stay on the event span."
  ) {
    spansOf("subscription { fails }").map { spans =>
      val r = root(spans)
      val events = spans.filter(_.getName == "GraphQL Subscription Event")
      assertEquals(events.length, 2)
      assertEquals(r.getStatus.getStatusCode, StatusCode.ERROR)
      assertEquals(r.getAttributes.get(ErrorType), "java.lang.IllegalStateException")
      assertEquals(errorEvents(r), Nil)
      assertEquals(events.flatMap(errorEvents).length, 1)
    }
  }

  test("A compiler that raises fails the root span with an error event.") {
    spansOf("query { throws }").map { spans =>
      val r = root(spans)
      assertEquals(r.getStatus.getStatusCode, StatusCode.ERROR)
      assertEquals(r.getAttributes.get(ErrorType), "java.lang.IllegalStateException")
      assertEquals(r.getAttributes.get(ErrCount).longValue, 1L)
      assertEquals(
        errorEvents(r).map(_.getAttributes.get(ExcType)),
        List("java.lang.IllegalStateException")
      )
      assertEquals(r.getAttributes.get(FullDoc), "query { throws }")
    }
  }

  // Known values, because the span tests compare the attribute with the result of `documentHash`.
  test("documentHash gives the SHA-256 hash of the document in hexadecimal, after sha256:.") {
    assertEquals(
      OperationTrace.documentHash(""),
      "sha256:e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
    )
    assertEquals(
      OperationTrace.documentHash("query { ok }"),
      "sha256:58fb3fac0e76acf3ea54c3dc2bf3ac803e4fe02a2fb792b10b70fba6f1fde8c8"
    )
  }

  test("fieldPath puts dots between names and brackets around indices.") {
    import PathSegment.{Index, Name}
    def path(segments: PathSegment*): String = OperationTrace.fieldPath(segments.toList)
    assertEquals(path(), "")
    assertEquals(path(Name("person")), "person")
    assertEquals(path(Name("person"), Index(0), Name("address")), "person[0].address")
    assertEquals(path(Name("grid"), Index(0), Index(1)), "grid[0][1]")
    // No dot before the first name, but one after a leading index.
    assertEquals(path(Index(0), Name("name")), "[0].name")
  }

  test("locationsJson gives Grackle's line and column objects.") {
    assertEquals(
      OperationTrace.locationsJson(Problem("e", locations = List((3, 7)))),
      Json.arr(Json.obj("line" -> Json.fromInt(3), "column" -> Json.fromInt(7))).some
    )
    assertEquals(OperationTrace.locationsJson(Problem("e")), none)
  }

  test("anyValue turns JSON into an array of maps with long values.") {
    assertEquals(
      OperationTrace.anyValue(
        Json.arr(Json.obj("line" -> Json.fromInt(3), "column" -> Json.fromInt(7)))
      ),
      AnyValue.seq(
        List(AnyValue.map(Map("line" -> AnyValue.long(3), "column" -> AnyValue.long(7))))
      )
    )
  }
}
