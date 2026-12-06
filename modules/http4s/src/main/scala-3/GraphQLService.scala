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
import cats.data.NonEmptyChain
import cats.effect.{Resource, Temporal}
import cats.syntax.all.*
import fs2.Stream
import io.circe.{Json, JsonObject}
import org.typelevel.otel4s.AttributeKey
import org.typelevel.otel4s.metrics.Meter
import org.typelevel.otel4s.semconv.experimental.attributes.GraphqlExperimentalAttributes.*
import org.typelevel.otel4s.trace.{SpanKind, Tracer}

import grackle.{Ast, Mapping, Operation, Problem, Result}
import grackle.QueryCompiler.IntrospectionLevel
import grackle.ValidationFailure.Severity

/**
 * Runs GraphQL operations against `mapping` under otel4s spans, and records otel4s metrics.
 * Both follow the GraphQL semantic conventions of semantic-conventions#3515, see
 * `OperationTrace`.
 */
private[http4s] final class GraphQLService[F[_]: Tracer](
    val mapping: Mapping[F],
    metrics: GraphQLMetrics[F]
)(using F: Temporal[F]) {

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
   * The `graphql.operation.type` of an operation.
   */
  def operationType(op: Operation): GraphqlOperationTypeValue =
    if isSubscription(op) then GraphqlOperationTypeValue.Subscription
    else if isMutation(op) then GraphqlOperationTypeValue.Mutation
    else GraphqlOperationTypeValue.Query

  private def compile(
      ctx: RequestContext,
      query: String,
      op: Option[String],
      vars: Option[JsonObject],
      level: IntrospectionLevel
  ): F[Result[Operation]] =
    F.unit
      .map: _ =>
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

  /**
   * Compiles a document under a `GraphQL Document Validation` span. `ctx.env` reaches every
   * elaborator, and `level` gates introspection. Grackle parses, validates and coerces
   * variables in one step, so one span covers all three.
   */
  def parse(
      ctx: RequestContext,
      query: String,
      op: Option[String],
      vars: Option[JsonObject],
      level: IntrospectionLevel = IntrospectionLevel.Full
  ): F[Result[Operation]] =
    OperationTrace
      .validationSpan(
        OperationTrace.hashAttribute(query),
        compileErrorType(Eval.later(parses(query)), _))(
        compile(ctx, query, op, vars, level)
      )
      .map(_._1)

  /**
   * True if the GraphQL document parses. The HTTP routes use this to tell a syntax error, which
   * gives status 400, from a validation error, which gives status 422.
   */
  def parses(document: String): Boolean =
    parseDocument(document).isDefined

  private def parseDocument(document: String): Option[Ast.Document] =
    mapping.graphQLParser.parseText(document).toOption

  /**
   * The `error.type` of a compile failure: the `code` of the first error, else a parse or
   * validation failure. Evaluates `documentParses` only in the else case.
   */
  private def compileErrorType(documentParses: Eval[Boolean], problems: List[Problem]): String =
    problems
      .headOption
      .flatMap(OperationTrace.errorCode)
      .getOrElse(if documentParses.value then OperationTrace.ValidationFailed
      else OperationTrace.ParseFailed)

  /**
   * Starts the root span of a request. The caller must call `OperationTrace.end`.
   * `clientOperationId` is the id from a web-socket client. Over HTTP, the root span is
   * `Internal`, because the span of the HTTP server is the server span.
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
   * Runs `use` in a new request, and ends the request after `use`.
   */
  def request[A](
      ctx: RequestContext,
      document: String,
      operationName: Option[String]
  )(use: OperationTrace[F] => F[A]): F[A] =
    Resource.make(startRequest(ctx, document, operationName))(_.end).use(use)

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
   * Results of an operation over a web socket. A query or mutation gives one element. The
   * stream does not end the trace. The caller must, also on cancellation before the stream
   * starts.
   */
  def events(
      trace: OperationTrace[F],
      op: Operation,
      slowQueryAfter: Option[FiniteDuration]
  ): Stream[F, Result[Json]] =
    if isSubscription(op) then subscribe(trace, op)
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
   * The full document of an operation that ended in an internal error, or of a query that ran
   * for `RoutesConfig.slowQueryAfter` or longer, capped at 64K characters.
   */
  val FullDocumentKey: AttributeKey[String] = AttributeKey("graphql.document.full")

  /**
   * Builds a service and validates its mapping. It raises `ValidationException` in F when the
   * mapping has a failure of `severity` or greater. Metric instruments come from `Meter[F]`.
   */
  def apply[F[_]: Tracer: Meter](
      mapping: Mapping[F],
      severity: Severity = Severity.Warning
  )(using F: Temporal[F]): F[GraphQLService[F]] =
    mapping.validateInto[F](severity) *>
      F.catchNonFatal(mapping.compiler) *>
      unvalidated(mapping)

  /**
   * Builds a service and does not validate its mapping. Use it when the caller already
   * validated the mapping on its own terms. Metric instruments come from `Meter[F]`.
   */
  def unvalidated[F[_]: Temporal: Tracer: Meter](mapping: Mapping[F]): F[GraphQLService[F]] =
    GraphQLMetrics[F].map(new GraphQLService[F](mapping, _))

}

private[http4s] case class GrackleException(problems: List[Problem]) extends Exception
private[http4s] object GrackleException {
  def apply(problems: NonEmptyChain[Problem]): GrackleException = apply(problems.toList)
  def apply(problem: Problem): GrackleException = apply(List(problem))
}
