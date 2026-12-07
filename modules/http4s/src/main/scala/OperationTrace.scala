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

import java.nio.charset.StandardCharsets.UTF_8

import scala.concurrent.duration.FiniteDuration

import cats.{~>, Eval, FlatMap}
import cats.effect.{Ref, Temporal}
import cats.effect.Resource.ExitCase
import cats.syntax.all.*
import fs2.{Chunk, Stream}
import fs2.hashing.{HashAlgorithm, Hashing}
import io.circe.Json
import io.circe.syntax.*
import org.typelevel.otel4s.{AnyValue, Attribute, AttributeKey, Attributes}
import org.typelevel.otel4s.semconv.attributes.ErrorAttributes.ErrorType
import org.typelevel.otel4s.semconv.attributes.ExceptionAttributes.{
  ExceptionMessage,
  ExceptionType
}
import org.typelevel.otel4s.semconv.experimental.attributes.GraphqlExperimentalAttributes.*
import org.typelevel.otel4s.trace.{Span, SpanFinalizer, SpanKind, StatusCode, Tracer}

import grackle.{Ast, Operation, Problem, Result}
import grackle.Problem.PathSegment

/**
 * Telemetry of one GraphQL request: the root span (`graphql.server` in the semantic
 * conventions), its phase spans, and the request metrics. Errors are `graphql.error` events on
 * the span of the work that failed. Compile and execution errors go on the root span,
 * subscription event errors on the event span.
 *
 * The root span starts as `GraphQL Operation`, and takes the operation type as name once the
 * document compiles. A document that parses but does not compile still gives the root span the
 * type of the operation it selects. The caller must call `end`.
 *
 * @param parsedDocument
 *   the parsed document, if it parses. Lazy, because only the failure paths need it.
 * @see
 *   https://github.com/open-telemetry/semantic-conventions/pull/3515
 */
private[http4s] final class OperationTrace[F[_]] private (
    metrics: GraphQLMetrics[F],
    val ctx: RequestContext,
    val document: String,
    val operationName: Option[String],
    parsedDocument: Eval[Option[Ast.Document]],
    clientOperationId: Option[String],
    hashAttribute: Eval[Attribute[String]],
    nameAttribute: Option[Attribute[String]],
    span: Span[F],
    startedAt: FiniteDuration,
    state: Ref[F, OperationTrace.State]
)(implicit F: Temporal[F], T: Tracer[F]) {
  import OperationTrace.*

  /**
   * True if the document parses, to tell syntax errors from validation errors.
   */
  val documentParses: Eval[Boolean] = parsedDocument.map(_.isDefined)

  // The operation type of a document that parses but does not compile
  private def documentOperationType: Option[GraphqlOperationTypeValue] =
    parsedDocument.value.flatMap(operationTypeOf(_, operationName))

  /**
   * Runs `fa` under the root span. Needed because the root span is unmanaged.
   */
  private val inRoot: F ~> F =
    new (F ~> F) { def apply[A](fa: F[A]): F[A] = T.childScope(span.context)(fa) }

  private def operationAttributes(opType: GraphqlOperationTypeValue): Attributes =
    Attributes((List(GraphqlOperationType(opType), hashAttribute.value) ++ nameAttribute)*)

  private lazy val fullDocument: Attribute[String] =
    Attribute(GraphQLService.FullDocumentKey, truncate(document))

  private def recordFullDocument: F[Unit] =
    span.addAttribute(fullDocument)

  // An exception on the root span. It always carries the full document.
  private def recordThrowable(
      e: Throwable,
      opType: Option[GraphqlOperationTypeValue]): F[Unit] =
    recordFullDocument >> recordOnRoot(throwableErrors(e, opType))

  // Counts the request as active from here, because `request.active` needs the operation type on
  // both the increment and the decrement.
  private def identify(opType: GraphqlOperationTypeValue): F[Unit] = {
    val attr = GraphqlOperationType(opType)
    state.update(_.copy(opType = opType.some)) >>
      span.updateName(opType.value) >>
      span.addAttribute(attr) >>
      metrics.requestActive.inc(attr)
  }

  /**
   * Runs `compile` under a `GraphQL Document Validation` span. Compile errors go on the root
   * span, also when `compile` raises. `compileErrorType` gives the `error.type` of a compile
   * failure.
   */
  def validation(
      opType: Operation => GraphqlOperationTypeValue,
      compileErrorType: List[Problem] => String
  )(
      compile: F[Result[Operation]]
  ): F[Result[Operation]] =
    inRoot(validationSpan(compileErrorType)(compile))
      .onError { case e => recordThrowable(e, none) }
      .flatMap {
        case (r, errorType) =>
          (
            r match {
              case Result.Success(op) => identify(opType(op))
              case Result.Warning(ps, op) =>
                val t = opType(op)
                identify(t) >> recordOnRoot(problemErrors(ps.toList, t.some, ValidationFailed))
              case Result.Failure(ps) =>
                val t = documentOperationType
                t.traverse_(identify) >>
                  recordOnRoot(
                    problemErrors(ps.toList, t, errorType.getOrElse(ValidationFailed)))
              case Result.InternalError(err) =>
                val t = documentOperationType
                t.traverse_(identify) >> recordThrowable(err, t)
            }
          ).as(r)
      }

  // Runs `compile` under a `GraphQL Document Validation` span. Also returns the `error.type` of
  // a failure.
  private def validationSpan(compileErrorType: List[Problem] => String)(
      compile: F[Result[Operation]]): F[(Result[Operation], Option[String])] =
    T.spanBuilder(ValidationSpanName)
      .addAttributes(ProcessingType(ProcessingTypeValue.Validate), hashAttribute.value)
      .withFinalizationStrategy(CanceledIsNotError)
      .build
      .use { validation =>
        compile.flatMap { r =>
          val errorType = r match {
            case Result.Failure(ps) => compileErrorType(ps.toList).some
            case Result.InternalError(err) => throwableErrorType(err).some
            case _ => none
          }
          errorType.traverse_(markError(validation, _)).as((r, errorType))
        }
      }

  /**
   * Records a rejection, for example of a subscription over HTTP. The message is the only error
   * of the request.
   */
  def reject(message: String, errorType: String = OperationNotSupported): F[Unit] =
    state
      .get
      .flatMap(s => recordOnRoot(problemErrors(List(Problem(message)), s.opType, errorType)))

  /**
   * Runs a query or mutation under a `GraphQL Operation Execution` span. The root span gets the
   * full document on an internal error, a raise, or a run of `slowQueryAfter` or longer.
   */
  def execution(opType: GraphqlOperationTypeValue, slowQueryAfter: Option[FiniteDuration])(
      run: F[Result[Json]]
  ): F[Result[Json]] =
    inRoot(
      T.spanBuilder(ExecutionSpanName)
        .addAttributes(
          operationAttributes(opType) + ProcessingType(ProcessingTypeValue.Execute))
        .withFinalizationStrategy(CanceledIsNotError)
        .build
        .use { exec =>
          Temporal[F].timed(run).flatMap {
            case (elapsed, r) =>
              val slow = r.isInternalError || slowQueryAfter.exists(elapsed >= _)
              val errs = resultErrors(r, opType.some)
              errs.traverse_(e => markError(exec, e.errorType)) >>
                recordFullDocument.whenA(slow) >>
                errs.traverse_(recordOnRoot).as(r)
          }
        }
    ).onError { case e => recordThrowable(e, opType.some) }

  /**
   * Records the `results` of a subscription. Each result gets a `GraphQL Subscription Event`
   * span with its errors and its own `response.error_count`. The span covers delivery
   * downstream, but not the work Grackle did before the result arrived.
   *
   * Errors that end the stream also fail the root span. Raised exceptions go on it in full. A
   * terminal `Failure` or `InternalError` result only sets its status and `error.type`, because
   * its events and count stay on the event span and must not count twice.
   */
  def subscription(opType: GraphqlOperationTypeValue)(
      results: Stream[F, Result[Json]]
  ): Stream[F, Result[Json]] = {
    val opAttrs = opTypeAttributes(opType.some)
    val eventSpan =
      T.spanBuilder(SubscriptionEventSpanName)
        .addAttributes(
          operationAttributes(opType) + ProcessingType(ProcessingTypeValue.SubscriptionEvent) ++
            SubscriptionId.maybe(clientOperationId)
        )
        .withFinalizationStrategy(CanceledIsNotError)
        .build
        .resource
        .map(_.span)

    def record(event: Span[F], r: Result[Json]): F[Unit] = {
      val errs = resultErrors(r, opType.some)
      val terminal = r.isFailure || r.isInternalError
      recordFullDocument.whenA(r.isInternalError) >>
        errs.traverse_(e => recordOn(event, e, e.errorType, e.count, 0)) >>
        errs.traverse_(e => failRoot(e.errorType)).whenA(terminal) >>
        metrics.errorCount.record(errs.foldMap(_.count), opAttrs)
    }

    Stream.exec(state.update(_.copy(streaming = true))) ++
      results
        .flatMap(r =>
          Stream
            .resource(eventSpan)
            .flatMap(event => Stream.exec(record(event, r)) ++ Stream.emit(r)))
        .translate(inRoot)
        .onFinalizeCase {
          case ExitCase.Errored(e) => recordThrowable(e, opType.some)
          case _ => ().pure[F]
        }
  }

  /**
   * Ends the request with a transport error, for example a duplicate operation id.
   */
  def endWithError(errorType: String, description: String): F[Unit] =
    reject(description, errorType) >> span.setStatus(StatusCode.Error, description) >> end

  /**
   * Ends the root span and records the request metrics. Only the first call has an effect. A
   * subscription records `response.error_count` per event, so its end records one only for
   * errors that ended the subscription.
   */
  def end: F[Unit] =
    state.getAndUpdate(_.copy(ended = true)).flatMap { s =>
      F.monotonic
        .flatMap { now =>
          val opType = opTypeAttributes(s.opType)
          metrics
            .requestDuration
            .record(
              now - startedAt,
              opType ++ ErrorType.maybe(s.errorType)
            ) >>
            metrics.requestActive.dec(opType).whenA(s.opType.isDefined) >>
            metrics
              .errorCount
              .record(s.errorCount, opType)
              .whenA(!s.streaming || s.errorCount > 0) >>
            span.end
        }
        .unlessA(s.ended)
    }

  // Errors on the root span. The first error gives `error.type`. The count and the event cap are
  // per request.
  private def recordOnRoot(e: Errors): F[Unit] =
    state.flatModify { s =>
      val errorType = s.errorType.getOrElse(e.errorType)
      val errorCount = s.errorCount + e.count
      val next = s.copy(
        errorType = errorType.some,
        errorCount = errorCount,
        events = (s.events + e.events.length).min(MaxErrorEvents)
      )
      (next, recordOn(span, e, errorType, errorCount, s.events))
    }

  // Sets status and `error.type` on the root span for an error recorded elsewhere. Does not
  // change the error count.
  private def failRoot(errorType: String): F[Unit] =
    state.flatModify { s =>
      val t = s.errorType.getOrElse(errorType)
      (s.copy(errorType = t.some), markError(span, t))
    }

  // Adds `graphql.error` events and the error summary. The conventions set the status to `Error`
  // for a partial success too.
  private def recordOn(
      target: Span[F],
      e: Errors,
      errorType: String,
      total: Long,
      emitted: Int
  ): F[Unit] =
    e.events.take(MaxErrorEvents - emitted).traverse_(target.addEvent(ErrorEventName, _)) >>
      target.addAttribute(ErrorCount(total)) >>
      markError(target, errorType)

  private def problemErrors(
      problems: List[Problem],
      opType: Option[GraphqlOperationTypeValue],
      fallback: String
  ): Errors =
    Errors(
      problems.take(MaxErrorEvents).map(errorAttributes(_, opType)),
      problems.length.toLong,
      problems.headOption.flatMap(errorCode).getOrElse(fallback)
    )

  // One `graphql.error` event holds both the GraphQL error and the exception, not two events for
  // one cause.
  private def throwableErrors(
      err: Throwable,
      opType: Option[GraphqlOperationTypeValue]): Errors =
    err match {
      case GrackleException(ps @ (_ :: _)) => problemErrors(ps, opType, ExecutionFailed)
      case _ =>
        val message = Option(err.getMessage).getOrElse(err.getClass.getName)
        val event = Attributes(
          (List[Attribute[?]](
            ErrorMessage(message),
            ExceptionType(err.getClass.getName),
            ExceptionMessage(message)
          ) ++ GraphqlOperationType.maybe(opType) ++ nameAttribute)*
        )
        Errors(List(event), 1L, throwableErrorType(err))
    }

  private def resultErrors(
      r: Result[?],
      opType: Option[GraphqlOperationTypeValue]
  ): Option[Errors] =
    r match {
      case Result.Success(_) => none
      case Result.Warning(ps, _) => problemErrors(ps.toList, opType, ExecutionFailed).some
      case Result.Failure(ps) => problemErrors(ps.toList, opType, ExecutionFailed).some
      case Result.InternalError(err) => throwableErrors(err, opType).some
    }

  private def errorAttributes(
      p: Problem,
      opType: Option[GraphqlOperationTypeValue]): Attributes =
    Attributes.fromSpecific(
      List[Attribute[?]](ErrorMessage(p.message)) ++
        DocumentLocations.maybe(locationsJson(p)) ++
        FieldPath.maybe(Option.when(p.path.nonEmpty)(p.path)) ++
        ErrorCode.maybe(errorCode(p)) ++
        GraphqlOperationType.maybe(opType) ++
        nameAttribute
    )

}

private[http4s] object OperationTrace {

  /**
   * @param opType
   *   set once the document compiles. `request.active` counts the request from then on.
   * @param errorType
   *   `error.type` of the first error on the root span
   * @param errorCount
   *   number of errors on the root span
   * @param events
   *   number of `graphql.error` events on the root span
   * @param streaming
   *   true once a subscription stream started, so each event records its own error count
   * @param ended
   *   true once `end` ran
   */
  final case class State(
      opType: Option[GraphqlOperationTypeValue] = None,
      errorType: Option[String] = None,
      errorCount: Long = 0L,
      events: Int = 0,
      streaming: Boolean = false,
      ended: Boolean = false
  )

  /**
   * Errors of one result: event attributes, count, and `error.type`.
   */
  final case class Errors(events: List[Attributes], count: Long, errorType: String)

  /**
   * Starts the root span. `clientOperationId` also goes on each subscription event span.
   * `parse` runs at most once, and only on a failure path. `kind` is `Server` if no server span
   * of the transport encloses the root span, as over a web socket.
   */
  def start[F[_]](
      metrics: GraphQLMetrics[F],
      ctx: RequestContext,
      document: String,
      operationName: Option[String],
      clientOperationId: Option[String],
      parse: String => Option[Ast.Document],
      kind: SpanKind
  )(implicit F: Temporal[F], T: Tracer[F]): F[OperationTrace[F]] = {
    // Only span attributes use the hash. `addAttributes` does not evaluate its argument for a
    // no-op tracer, so the hash is lazy
    val hash = Eval.later(hashAttribute(document))
    // The conventions omit an empty operation name. Compilation still gets the name as sent.
    val name = GraphqlOperationName.maybe(operationName.filter(_.nonEmpty))
    def root = List(
      ProcessingType(ProcessingTypeValue.Request),
      hash.value) ++ name ++ ctx.attributes ++ OperationIdKey.maybe(clientOperationId)
    for {
      startedAt <- F.monotonic
      span <- T
        .spanBuilder(RootSpanName)
        .withSpanKind(kind)
        .addAttributes(root)
        .build
        .startUnmanaged
      state <- Ref.of[F, State](State())
    } yield new OperationTrace(
      metrics,
      ctx,
      document,
      operationName,
      Eval.later(parse(document)),
      clientOperationId,
      hash,
      name,
      span,
      startedAt,
      state
    )
  }

  /**
   * The type of the operation that a compile of `document` selects, by the rules of Grackle:
   * the operation called `operationName`, else the only operation. None if no operation is
   * selected.
   */
  def operationTypeOf(
      document: Ast.Document,
      operationName: Option[String]
  ): Option[GraphqlOperationTypeValue] = {
    val ops = document.collect { case op: Ast.OperationDefinition => op }
    val selected = operationName match {
      case Some(name) =>
        ops.collectFirst {
          case op: Ast.OperationDefinition.Operation if op.name.exists(_.value == name) => op
        }
      case None =>
        ops match {
          case List(op) => op.some
          case _ => none
        }
    }
    selected.map {
      case _: Ast.OperationDefinition.QueryShorthand => GraphqlOperationTypeValue.Query
      case op: Ast.OperationDefinition.Operation =>
        op.operationType match {
          case Ast.OperationType.Query => GraphqlOperationTypeValue.Query
          case Ast.OperationType.Mutation => GraphqlOperationTypeValue.Mutation
          case Ast.OperationType.Subscription => GraphqlOperationTypeValue.Subscription
        }
    }
  }

  /**
   * The `error.type` of an exception: the code of its first GraphQL error, else its class.
   */
  private def throwableErrorType(err: Throwable): String =
    err match {
      case GrackleException(p :: _) => errorCode(p).getOrElse(ExecutionFailed)
      case _ => err.getClass.getName
    }

  /**
   * Like the otel4s default, but a cancelled span only gets `graphql.routes.canceled`. A client
   * `complete` or a closed connection cancels an operation on purpose, which is not an error.
   */
  val CanceledIsNotError: SpanFinalizer.Strategy = {
    case ExitCase.Errored(e) =>
      SpanFinalizer.recordException(e) |+| SpanFinalizer.setStatus(StatusCode.Error)
    case ExitCase.Canceled => SpanFinalizer.addAttribute(Canceled(true))
  }

  /**
   * Sets `error.type` and the `Error` status on a span.
   */
  private def markError[F[_]: FlatMap](span: Span[F], errorType: String): F[Unit] =
    span.addAttribute(ErrorType(errorType)) >> span.setStatus(StatusCode.Error)

  val RootSpanName = "GraphQL Operation"
  val ValidationSpanName = "GraphQL Document Validation"
  val ExecutionSpanName = "GraphQL Operation Execution"
  val SubscriptionEventSpanName = "GraphQL Subscription Event"
  val ErrorEventName = "graphql.error"

  // The conventions cap error events per span, by default at 10.
  val MaxErrorEvents = 10

  // The `error.type` when an error has no `code` in its extensions.
  val ParseFailed = "GRAPHQL_PARSE_FAILED"
  val ValidationFailed = "GRAPHQL_VALIDATION_FAILED"
  val ExecutionFailed = "GRAPHQL_EXECUTION_FAILED"
  val OperationNotSupported = "GRAPHQL_OPERATION_NOT_SUPPORTED"
  // Duplicate web-socket operation id. The connection closes with 4409.
  val OperationIdInUse = "GRAPHQL_OPERATION_ID_IN_USE"

  /**
   * Values of `graphql.processing.type` recorded by this library.
   */
  sealed trait ProcessingTypeValue {
    def value: String
  }

  object ProcessingTypeValue {
    case object Request extends ProcessingTypeValue { val value = "request" }
    case object Validate extends ProcessingTypeValue { val value = "validate" }
    case object Execute extends ProcessingTypeValue { val value = "execute" }
    case object SubscriptionEvent extends ProcessingTypeValue {
      val value = "subscription_event"
    }
  }

  // otel4s 1.2.0 has no keys for the `graphql.*` attributes of semantic-conventions#3515. The key
  // types follow the conventions.
  val ProcessingType: AttributeKey[String] = AttributeKey("graphql.processing.type")
  val DocumentHash: AttributeKey[String] = AttributeKey("graphql.document.hash")
  val DocumentLocations: AttributeKey[AnyValue] = AttributeKey("graphql.document.locations")
  val FieldPath: AttributeKey[String] = AttributeKey("graphql.field.path")
  val ErrorMessage: AttributeKey[String] = AttributeKey("graphql.error.message")
  val ErrorCode: AttributeKey[String] = AttributeKey("graphql.error.code")
  val ErrorCount: AttributeKey[Long] = AttributeKey("graphql.error.count")
  val SubscriptionId: AttributeKey[String] = AttributeKey("graphql.subscription.id")

  /**
   * Set on a span that ended because its operation was cancelled.
   */
  val Canceled: AttributeKey[Boolean] = AttributeKey("graphql.routes.canceled")

  /**
   * Id the client gave the operation
   */
  val OperationIdKey: AttributeKey[String] = AttributeKey("connection.fromclient.id")

  private val MaxFullDocumentLength: Int = 64 * 1024

  private def truncate(doc: String): String =
    if (doc.lengthIs <= MaxFullDocumentLength) doc
    else
      s"${doc.take(MaxFullDocumentLength)}... (truncated at $MaxFullDocumentLength of ${doc.length} chars)"

  private def opTypeAttributes(opType: Option[GraphqlOperationTypeValue]): Attributes =
    Attributes(GraphqlOperationType.maybe(opType).toList*)

  implicit val processingTypeFrom: Attribute.From[ProcessingTypeValue, String] = _.value
  implicit val pathFrom: Attribute.From[List[PathSegment], String] = fieldPath(_)
  implicit val jsonFrom: Attribute.From[Json, AnyValue] = anyValue(_)

  /**
   * JSON as an `any` attribute value. Whole numbers become longs.
   */
  def anyValue(json: Json): AnyValue =
    json.fold[AnyValue](
      AnyValue.empty,
      AnyValue.boolean,
      n => n.toLong.fold[AnyValue](AnyValue.double(n.toDouble))(AnyValue.long),
      AnyValue.string,
      vs => AnyValue.seq(vs.map(anyValue)),
      obj => AnyValue.map(obj.toMap.view.mapValues(anyValue).toMap)
    )

  /**
   * SHA-256 hash of a document, as `sha256:<hex>`.
   */
  def documentHash(document: String): String =
    "sha256:" + Hashing
      .hashChunk(HashAlgorithm.SHA256, Chunk.array(document.getBytes(UTF_8)))
      .bytes
      .toByteVector
      .toHex

  def hashAttribute(document: String): Attribute[String] =
    DocumentHash(documentHash(document))

  /**
   * The `code` in the error extensions, if any.
   */
  def errorCode(p: Problem): Option[String] =
    p.extensions.flatMap(_("code")).flatMap(_.asString)

  /**
   * Error locations as Grackle encodes them: a JSON array of `{"line": l, "column": c}`.
   */
  def locationsJson(p: Problem): Option[Json] =
    p.asJson.hcursor.downField("locations").focus

  /**
   * Formats a response path, for example `person[0].address`.
   */
  def fieldPath(path: List[PathSegment]): String =
    path.foldLeft("") {
      case (acc, PathSegment.Index(i)) => s"$acc[$i]"
      case ("", PathSegment.Name(n)) => n
      case (acc, PathSegment.Name(n)) => s"$acc.$n"
    }

}
