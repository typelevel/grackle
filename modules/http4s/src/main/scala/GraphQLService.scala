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

import scala.concurrent.duration.FiniteDuration

import cats.Eval
import cats.effect.Temporal
import cats.syntax.all.*
import fs2.Stream
import io.circe.{Json, JsonObject}
import org.typelevel.otel4s.AttributeKey
import org.typelevel.otel4s.metrics.Meter
import org.typelevel.otel4s.semconv.experimental.attributes.GraphqlExperimentalAttributes.*
import org.typelevel.otel4s.trace.{SpanKind, Tracer}

import grackle.{ExecutableDocument, Mapping, Operation, Problem, Result}
import grackle.QueryCompiler.IntrospectionLevel
import grackle.ValidationFailure.Severity

/**
 * Runs GraphQL operations with otel4s spans and metrics, per the GraphQL semantic conventions
 * (semantic-conventions#3515). See `OperationTrace`.
 */
private[http4s] final class GraphQLService[F[_]: Tracer](
    val mapping: Mapping[F],
    metrics: GraphQLMetrics[F]
)(implicit F: Temporal[F]) {

  /**
   * Service for `other`, sharing the metric instruments.
   */
  def withMapping(other: Mapping[F]): GraphQLService[F] =
    new GraphQLService(other, metrics)

  def isSubscription(op: Operation): Boolean =
    mapping.schema.subscriptionType.exists(_ =:= op.rootTpe)

  def isMutation(op: Operation): Boolean =
    mapping.schema.mutationType.exists(_ =:= op.rootTpe)

  /**
   * `graphql.operation.type` of an operation.
   */
  def operationType(op: Operation): GraphqlOperationTypeValue =
    if (isSubscription(op)) GraphqlOperationTypeValue.Subscription
    else if (isMutation(op)) GraphqlOperationTypeValue.Mutation
    else GraphqlOperationTypeValue.Query

  private def compile(
      ctx: RequestContext,
      query: String,
      op: Option[String],
      vars: Option[JsonObject],
      level: IntrospectionLevel
  ): F[Result[Operation]] =
    F.unit.map { _ =>
      mapping
        .compiler
        .compile(
          query,
          op,
          vars.map(_.toJson),
          introspectionLevel = level,
          reportUnused = false,
          env = ctx.env
        )
    }

  private def parseDocument(document: String): Option[ExecutableDocument] =
    ExecutableDocument.parse(document, mapping.graphQLParser).toOption

  /**
   * `error.type` of a compile failure: `code` of the first error, else parse or validation
   * failure. Evaluates `documentParses` only without a `code`.
   */
  private def compileErrorType(documentParses: Eval[Boolean], problems: List[Problem]): String =
    problems
      .headOption
      .flatMap(OperationTrace.errorCode)
      .getOrElse(if (documentParses.value) OperationTrace.ValidationFailed
      else OperationTrace.ParseFailed)

  /**
   * Starts the root span of a request. Callers must call `OperationTrace.end`.
   *
   * @param ctx
   *   context of the request
   * @param document
   *   GraphQL document, as sent
   * @param operationName
   *   operation to run, as sent
   * @param clientOperationId
   *   operation id from a WebSocket client
   * @param kind
   *   `Internal` over HTTP, because the span of the HTTP server is the server span
   */
  def startRequest(
      ctx: RequestContext,
      document: String,
      operationName: Option[String],
      clientOperationId: Option[String] = None,
      kind: SpanKind = SpanKind.Internal
  ): F[OperationTrace[F]] =
    OperationTrace.start(
      metrics,
      ctx,
      document,
      operationName,
      clientOperationId,
      parseDocument,
      kind)

  /**
   * Runs `use` in a new request, then ends the request.
   */
  def request[A](
      ctx: RequestContext,
      document: String,
      operationName: Option[String]
  )(use: OperationTrace[F] => F[A]): F[A] =
    F.bracket(startRequest(ctx, document, operationName))(use)(_.end)

  /**
   * Compiles under a `GraphQL Document Validation` span. Grackle parses, validates and coerces
   * variables in one step, so one span covers all three.
   *
   * @param trace
   *   request to compile. Its `ctx.env` reaches all elaborators.
   * @param vars
   *   variable values
   * @param level
   *   allowed introspection
   */
  def parse(
      trace: OperationTrace[F],
      vars: Option[JsonObject],
      level: IntrospectionLevel): F[Result[Operation]] =
    trace.validation(operationType, compileErrorType(trace.documentParses, _))(
      compile(trace.ctx, trace.document, trace.operationName, vars, level)
    )

  /**
   * Runs a query or mutation.
   */
  def query(
      trace: OperationTrace[F],
      op: Operation,
      slowQueryAfter: Option[FiniteDuration]
  ): F[Result[Json]] =
    trace.execution(operationType(op), slowQueryAfter)(runQuery(trace.ctx, op))

  def subscribe(trace: OperationTrace[F], op: Operation): Stream[F, Result[Json]] =
    trace.subscription(operationType(op))(runInterpreter(trace.ctx, op))

  /**
   * Results of a WebSocket operation. Queries and mutations give one. Does not end the trace:
   * the caller must, also on cancellation before the stream starts.
   */
  def events(
      trace: OperationTrace[F],
      op: Operation,
      slowQueryAfter: Option[FiniteDuration]
  ): Stream[F, Result[Json]] =
    if (isSubscription(op)) subscribe(trace, op)
    else Stream.eval(query(trace, op, slowQueryAfter))

  private def runQuery(ctx: RequestContext, op: Operation): F[Result[Json]] =
    runInterpreter(ctx, op).compile.toList.map {
      case List(e) => e
      case other =>
        Result.internalError(
          GrackleException(Problem(s"Expected exactly one result, found ${other.length}."))
        )
    }

  private def runInterpreter(ctx: RequestContext, op: Operation): Stream[F, Result[Json]] =
    mapping.interpreter.run(op.query, op.rootTpe, ctx.env)

}

private[http4s] object GraphQLService {

  /**
   * Full document of an operation with an internal error, or of a slow query (see
   * `RoutesConfig.slowQueryAfter`). Capped at 64K characters.
   */
  val FullDocumentKey: AttributeKey[String] = AttributeKey("graphql.document.full")

  /**
   * Builds a service and validates its mapping. Raises `ValidationException` in `F` on failure.
   * Metric instruments come from `Meter[F]`.
   *
   * @param mapping
   *   mapping to serve
   * @param severity
   *   lowest failure severity that fails validation
   */
  def apply[F[_]: Tracer: Meter](
      mapping: Mapping[F],
      severity: Severity = Severity.Warning
  )(implicit F: Temporal[F]): F[GraphQLService[F]] =
    mapping.validateInto[F](severity) *>
      F.catchNonFatal(mapping.compiler) *>
      unvalidated(mapping)

  /**
   * Builds a service without validation, for mappings that you validate yourself. Metric
   * instruments come from `Meter[F]`.
   */
  def unvalidated[F[_]: Temporal: Tracer: Meter](mapping: Mapping[F]): F[GraphQLService[F]] =
    GraphQLMetrics[F].map(new GraphQLService[F](mapping, _))

}

private[http4s] case class GrackleException(problems: List[Problem]) extends Exception
private[http4s] object GrackleException {
  def apply(problem: Problem): GrackleException = apply(List(problem))
}
