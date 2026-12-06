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

import java.nio.ByteBuffer
import java.nio.charset.CodingErrorAction
import java.nio.charset.StandardCharsets.UTF_8

import scala.concurrent.duration.*

import cats.data.{NonEmptyList, ValidatedNel}
import cats.effect.*
import cats.effect.std.Queue
import cats.implicits.*
import fs2.{Pipe, Stream}
import io.circe.*
import io.circe.syntax.*
import org.http4s.{
  Header,
  Headers,
  HttpRoutes,
  MediaType,
  Method,
  ParseFailure,
  QueryParamDecoder,
  QValue,
  Request,
  Response,
  Status
}
import org.http4s.circe.*
import org.http4s.dsl.Http4sDsl
import org.http4s.headers.{`Accept-Query`, `Content-Type`, Accept, Allow, Upgrade}
import org.http4s.server.websocket.WebSocketBuilder2
import org.http4s.websocket.WebSocketFrame
import org.http4s.websocket.WebSocketFrame.{Close, Text}
import org.typelevel.ci.CIString
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.syntax.*
import org.typelevel.otel4s.trace.Tracer

import grackle.{Operation, Result}
import grackle.QueryCompiler.IntrospectionLevel

private[http4s] object Routes {

  /**
   * Builds the state that all route sets share, once. Without a `WebSocketBuilder2`, there is
   * no web socket route.
   */
  def forService[F[_]: Async](
      service: GraphQLService[F],
      authenticator: Authenticator[F],
      config: RoutesConfig
  )(using L: Logger[F], T: Tracer[F]): Option[WebSocketBuilder2[F]] => HttpRoutes[F] = {

    val dsl = new Http4sDsl[F] {}
    import dsl._

    val GraphQLPath = RoutePath(config.graphQLPath)
    val WsPath = RoutePath(config.wsPath.getOrElse(config.graphQLPath))
    val GraphiQLPath = RoutePath(config.graphiqlPath.getOrElse(config.graphQLPath))

    val resolver = new AuthResolver[F](service, authenticator, config)

    // Warn (once) for misconfiguration of AnonymousPolicy and IntrospectionLevel.
    val warnOnce: F[Unit] =
      if config.anonymous == AnonymousPolicy.IntrospectionOnly && (config.introspection == IntrospectionLevel.Disabled || config.introspection == IntrospectionLevel.TypenameOnly)
      then
        val warned = Ref.unsafe[F, Boolean](false)
        warned
          .getAndSet(true)
          .flatMap(
            L.warn(
              "Anonymous clients are limited to introspection, but introspection is disabled. " +
                "Every anonymous request will be refused. Set RoutesConfig.anonymous to Deny or Allow, " +
                "or set RoutesConfig.introspection to Full."
            ).unlessA
          )
      else Async[F].unit

    // The handler depends on the resolver alone, so one instance serves every socket.
    val wsHandler = new WsRouteHandler(resolver, config.keepAlive)

    // The specification encodes the `variables` and the `extensions` parameters of a GET request
    // as a JSON object in a string.
    def jsonObjectDecoder(name: String): QueryParamDecoder[JsonObject] =
      QueryParamDecoder[String].emap { s =>
        parser.parse(s) match {
          case Left(ParsingFailure(msg, _)) =>
            ParseFailure(s"The `$name` parameter is not valid JSON", msg).asLeft
          case Right(json) =>
            json
              .asObject
              .toRight(
                ParseFailure(s"The `$name` parameter is not a JSON object", json.spaces2))
        }
      }

    object QueryMatcher extends QueryParamDecoderMatcher[String]("query")
    object OperationNameMatcher
        extends OptionalQueryParamDecoderMatcher[String]("operationName")
    object VariablesMatcher
        extends OptionalValidatingQueryParamDecoderMatcher[JsonObject]("variables")(
          using jsonObjectDecoder("variables"))
    object ExtensionsMatcher
        extends OptionalValidatingQueryParamDecoderMatcher[JsonObject]("extensions")(
          using jsonObjectDecoder("extensions"))

    // The specification requires a well-formed GraphQL response body for the GraphQL media type at
    // every status. An unexpected error gives status 500 with a generic message and no data. The
    // cause goes to the log, not to the client.
    def internalErrorResponse(t: ResponseMediaType)(err: Throwable): F[Response[F]] =
      L.error(err)("Internal error in GraphQL request handling.") *>
        t.errorResponse[F](InternalServerError, "Internal server error.").pure[F]

    // Select the media type of the response. The specification requires status 406 when the
    // server supports no media type that the client accepts. This is the error boundary of every
    // HTTP GraphQL route, because it is the first point that knows the media type of the response.
    def negotiated(req: Request[F])(use: ResponseMediaType => F[Response[F]]): F[Response[F]] =
      ResponseMediaType
        .negotiateOrError(req.headers)
        .fold(
          NotAcceptable(_),
          t => use(t).handleErrorWith(internalErrorResponse(t))
        )

    // Select the response media type, then build a handler for the authorized service.
    def withHandler(req: Request[F])(
        use: HttpRouteHandler[F] => F[Response[F]]): F[Response[F]] =
      warnOnce *> negotiated(req): t =>
        resolver.resolve(Credentials.Http(req)).flatMap {
          case Right((s, ctx)) => use(new HttpRouteHandler(s, ctx, config, t))
          case Left(message) => t.errorResponse[F](Forbidden, message).pure[F]
        }

    def graphiql(rootPath: Path, withWs: Boolean): F[Response[F]] =
      Ok(
        GraphiQL(
          rootPath.concat(GraphQLPath.path).toString,
          Option.when(withWs)(rootPath.concat(WsPath.path).toString)))
        .map(_.withContentType(`Content-Type`(MediaType.text.html)))

    def graphiqlShared(withWs: Boolean) =
      GraphiQLPath == GraphQLPath || (withWs && GraphiQLPath == WsPath)
    val wsShared = WsPath == GraphQLPath || WsPath == GraphiQLPath

    // The response to a GET request on the GraphQL path depends on the `Accept` header, so a
    // cache must not give it to a client that sends a different `Accept` header.
    val varyAccept = Header.Raw(CIString("Vary"), "Accept")

    // The methods that the GraphQL path supports.
    val allowed = Allow(Method.GET, Method.POST, Method.QUERY, Method.OPTIONS)

    // A browser prefers `text/html` to the GraphQL media types. A wildcard does not count as
    // `text/html`, so a GraphQL client that sends `*/*` still reaches the GraphQL routes.
    def prefersHtml(req: Request[F]): Boolean =
      req
        .headers
        .get[Accept]
        .exists: accept =>
          val html = accept
            .values
            .filter(e => MediaType.text.html.satisfiedBy(e.mediaRange))
            .map(_.qValue)
            .maximumOption
            .filter(_ > QValue.Zero)
          val graphQL = List(ResponseMediaType.GraphQLResponseJson, ResponseMediaType.Json)
            .flatMap(ResponseMediaType.priority(accept, _))
            .maximumOption
          html.exists(h => graphQL.forall(h > _))

    // A WebSocket handshake asks for the `websocket` protocol in the `Upgrade` header.
    val websocketProtocol = CIString("websocket")
    def isWebSocketUpgrade(req: Request[F]): Boolean =
      req.headers.get[Upgrade].exists(_.values.exists(_.name == websocketProtocol))

    // On a shared path, the span name tells a page load or a handshake from a GraphQL request.
    def graphiqlSpan(shared: Boolean) =
      if shared then s"GET $GraphiQLPath (graphiql)" else s"GET $GraphiQLPath"
    val wsSpan = if wsShared then s"GET $WsPath (websocket)" else s"GET $WsPath"

    // Web socket route. On a shared path, only a handshake matches, and this route comes first.
    def webSocketRoute(
        wsb: WebSocketBuilder2[F]): PartialFunction[Request[F], F[Response[F]]] = {
      case req @ GET -> WsPath() if !wsShared || isWebSocketUpgrade(req) =>
        T.span(wsSpan)
          .surround:
            debug"GET web socket: $req" *>
              warnOnce *> wsHandler.webSocketConnection(wsb)
    }

    def httpRoutes(withWs: Boolean): PartialFunction[Request[F], F[Response[F]]] = {

      // GraphiQL. On a shared path, only a browser comes here. The root path is the
      // path of the request without the segments of the GraphiQL path.
      case req @ GET -> GraphiQLPath() if !graphiqlShared(withWs) || prefersHtml(req) =>
        val shared = graphiqlShared(withWs)
        T.span(graphiqlSpan(shared))
          .surround:
            graphiql(
              Path(req.uri.path.segments.dropRight(GraphiQLPath.segments.length)).toAbsolute,
              withWs).map(r => if shared then r.putHeaders(varyAccept) else r)

      // GraphQL query is embedded in the URI query string when queried via GET
      case req @ GET -> GraphQLPath() :? QueryMatcher(query) +& OperationNameMatcher(
            op) +& VariablesMatcher(vars) +& ExtensionsMatcher(exts) =>
        T.span(s"GET $GraphQLPath")
          .surround:
            debug"GET one off: query=$query, op=$op, vars=$vars, exts=$exts" *>
              withHandler(req)(_.oneOffGet(query, op, vars, exts)).map(_.putHeaders(varyAccept))

      // A GET request without a `query` parameter is not a well-formed GraphQL-over-HTTP request.
      // The specification asks for status 422.
      case req @ GET -> GraphQLPath() =>
        T.span(s"GET $GraphQLPath")
          .surround:
            debug"GET one off: no query parameter" *>
              negotiated(req): t =>
                t.errorResponse[F](
                  UnprocessableContent,
                  "The request must have a `query` parameter."
                ).putHeaders(varyAccept)
                  .pure[F]

      // GraphQL query is embedded in a Json request body when queried via POST
      case req @ POST -> GraphQLPath() =>
        T.span(s"POST $GraphQLPath")
          .surround:
            debug"POST one off: request=$req" *>
              withHandler(req)(_.oneOffPost(req))

      // GraphQL query is embedded in a Json request body when queried via QUERY (RFC 10008). The
      // body is the same as for POST. A cache can store the response, and the response depends
      // on the `Accept` header.
      case req @ QUERY -> GraphQLPath() =>
        T.span(s"QUERY $GraphQLPath")
          .surround:
            debug"QUERY one off: request=$req" *>
              withHandler(req)(_.oneOffQuery(req)).map(_.putHeaders(varyAccept))

      // RFC 9110 defines OPTIONS as a request for the methods that the resource supports. The
      // `Allow` header gives the answer. RFC 10008 uses the same response for the discovery of
      // QUERY support, and the `Accept-Query` header gives the media types of a QUERY body.
      case OPTIONS -> GraphQLPath() =>
        T.span(s"OPTIONS $GraphQLPath")
          .surround:
            NoContent().map(_.putHeaders(allowed, `Accept-Query`(ResponseMediaType.Json)))

      // The specification asks for status 405 when the request uses an unsupported method. RFC
      // 9110 requires the `Allow` header with this status.
      case req @ _ -> GraphQLPath() =>
        T.span(s"${req.method} $GraphQLPath")
          .surround:
            debug"Unsupported method ${req.method}" *>
              negotiated(req): t =>
                t.errorResponse[F](
                  MethodNotAllowed,
                  s"The method ${req.method.name} is not allowed. Use GET, POST or QUERY."
                ).putHeaders(allowed)
                  .pure[F]

    }

    wsBuilder =>
      HttpRoutes.of[F](
        wsBuilder.fold(httpRoutes(false))(wsb => webSocketRoute(wsb).orElse(httpRoutes(true))))
  }

}

private[http4s] class HttpRouteHandler[F[_]: Temporal: Tracer](
    service: GraphQLService[F],
    context: RequestContext,
    config: RoutesConfig,
    acceptedType: ResponseMediaType
) {

  val dsl: Http4sDsl[F] = new Http4sDsl[F] {}
  import dsl._

  private def respond(status: Status, body: Json): F[Response[F]] =
    acceptedType.response[F](status, body).pure[F]

  // The status code of a GraphQL response, per the specification:
  //   - data and no errors      -> 200 Ok
  //   - data and errors         -> 294 Partial Success, or 200 Ok for a legacy client
  //   - no data                 -> `failureStatus`, which the caller selects from the cause
  private def statusFor(result: Result[Json], failureStatus: Status): Status =
    result match {
      case Result.Success(_) => Ok
      case Result.Warning(_, _) => acceptedType.partialSuccessStatus
      case _ => failureStatus
    }

  // Builds the response for a result. `mkResponse` raises the error of an internal error. The
  // route boundary in `Routes.forService` turns that error into status 500 with a GraphQL error
  // body.
  def toResponse(
      result: Result[Json],
      failureStatus: Status = UnprocessableContent): F[Response[F]] =
    service.mapping.mkResponse(result).flatMap(respond(statusFor(result, failureStatus), _))

  // A response with a single error message and no data.
  private def errorResponse(status: Status, message: String): F[Response[F]] =
    acceptedType.errorResponse[F](status, message).pure[F]

  // A response with several error messages and no data.
  private def errorResponse(status: Status, messages: NonEmptyList[String]): F[Response[F]] =
    acceptedType.errorResponse[F](status, messages).pure[F]

  // The specification asks for status 400 when the GraphQL document does not parse, and status
  // 422 when the document parses but the server cannot process the request.
  private def parseFailureStatus(trace: OperationTrace[F]): Status =
    if trace.documentParses.value then UnprocessableContent else BadRequest

  // Rejects an operation the request method does not allow. Responds with a GraphQL JSON error
  // body, and records the message in the trace.
  private final case class Rejection(
      status: Status,
      message: String,
      headers: Headers = Headers.empty)

  private def reject(trace: OperationTrace[F], r: Rejection): F[Response[F]] =
    trace.reject(r.message) >> errorResponse(r.status, r.message)
      .map(_.transformHeaders(_ ++ r.headers))

  // 422 for subscription over HTTP, on every method
  private val subscriptionRejection: Rejection =
    Rejection(
      UnprocessableContent,
      "Subscription operations are not supported over HTTP. Use the WebSocket transport.")

  // 405 for mutation on GET
  private val getMutationRejection: Rejection =
    Rejection(
      MethodNotAllowed,
      "Mutation operations are not supported on a GET request. Use a POST request.",
      Headers(Allow(Method.POST))
    )

  // 422 for mutation on QUERY
  private val queryMutationRejection: Rejection =
    Rejection(
      UnprocessableContent,
      "Mutation operations are not supported on a QUERY request. Use a POST request.")

  // Subscriptions are always rejected. Mutations are rejected if the method has a
  // `mutationRejection`. Success and Warning both carry an Operation.
  private def rejectionFor(
      parsed: Result[Operation],
      mutationRejection: Option[Rejection]): Option[Rejection] =
    parsed
      .toOption
      .flatMap: op =>
        if service.isSubscription(op) then subscriptionRejection.some
        else mutationRejection.filter(_ => service.isMutation(op))

  // The specification treats an error that execution raises as a field error. The response to a
  // field error must have a `data` entry and a 2xx status. A bare failure carries no value, so
  // this handler gives it the value `null` and lets `toResponse` select the 2xx status.
  private def executionResponse(result: Result[Json]): F[Response[F]] =
    toResponse(result match {
      case Result.Failure(problems) => Result.Warning(problems, Json.Null)
      case other => other
    })

  // Runs the operation and builds the response. A failure of the parse stage carries no
  // operation, so its status comes from the document. A failure of the execution stage is a
  // field error, which gives a 2xx status with a null `data` entry.
  private def execute(
      parsed: Result[Operation],
      trace: OperationTrace[F]
  )(run: Operation => F[Result[Json]]): F[Response[F]] =
    parsed match {
      case f: Result.Failure => toResponse(f, parseFailureStatus(trace))
      case _ => parsed.flatTraverse(run).flatMap(executionResponse)
    }

  // Compiles and runs a request under one root span, joined to the remote context in `extensions`.
  private def run(
      query: String,
      op: Option[String],
      vars: Option[JsonObject],
      exts: Option[JsonObject],
      mutationRejection: Option[Rejection]
  ): F[Response[F]] =
    joinRemote(exts):
      service.request(context, query, op): trace =>
        service
          .parse(trace, vars, config.introspection)
          .flatMap: parsed =>
            rejectionFor(parsed, mutationRejection).fold(execute(parsed, trace)(
              service.query(trace, _, config.slowQueryAfter)))(reject(trace, _))

  def oneOffGet(
      query: String,
      op: Option[String],
      vars0: Option[ValidatedNel[ParseFailure, JsonObject]],
      exts0: Option[ValidatedNel[ParseFailure, JsonObject]]
  ): F[Response[F]] =
    (vars0.sequence, exts0.sequence)
      .tupled
      .fold(
        // A `variables` or `extensions` parameter that is not a JSON object is not a well-formed
        // GraphQL-over-HTTP request. The specification asks for status 422. The response reports
        // the errors of both parameters.
        errors => errorResponse(UnprocessableContent, errors.map(_.sanitized)),
        // GET must not execute mutations, per the GraphQL over HTTP spec.
        (vars, exts) => run(query, op, vars, exts, getMutationRejection.some)
      )

  def oneOffPost(req: Request[F]): F[Response[F]] =
    withJsonBody(req, Headers.empty)(postBody(_, none))

  // A QUERY request has the same body as a POST request. A 415 response carries the
  // `Accept-Query` header, which tells the client the media type of a QUERY body.
  def oneOffQuery(req: Request[F]): F[Response[F]] =
    withJsonBody(req, Headers(`Accept-Query`(ResponseMediaType.Json)))(
      postBody(_, queryMutationRejection.some))

  private def withJsonBody(req: Request[F], unsupportedHeaders: Headers)(
      use: Json => F[Response[F]]): F[Response[F]] =
    // The specification requires support for `application/json` request bodies, and recommends
    // status 415 for any other media type and for an absent header.
    req.headers.get[`Content-Type`].map(_.mediaType) match {
      case Some(mt) if ResponseMediaType.Json.satisfiedBy(mt) => decodeJson(req)(use)
      case Some(mt) =>
        errorResponse(
          UnsupportedMediaType,
          s"Unsupported content type '${mt.show}'. Use '${ResponseMediaType.Json.show}'.")
          .map(_.putHeaders(unsupportedHeaders))
      case None =>
        errorResponse(
          UnsupportedMediaType,
          s"A Content-Type header of '${ResponseMediaType.Json.show}' is required.")
          .map(_.putHeaders(unsupportedHeaders))
    }

  private def decodeJson(req: Request[F])(use: Json => F[Response[F]]): F[Response[F]] =
    req.attemptAs[Json].value.flatMap {
      // The specification asks for status 400 when the JSON body of the request does not parse.
      case Left(failure) => errorResponse(BadRequest, failure.message)
      case Right(body) => use(body)
    }

  // Reads an optional request parameter of the body. The specification gives a type to each
  // parameter, and a parameter with the value `null` counts as absent. A parameter of the wrong
  // type makes the request not well-formed.
  private def optionalParam[A](
      obj: JsonObject,
      name: String,
      tpe: String
  )(read: Json => Option[A]): Either[NonEmptyList[String], Option[A]] =
    obj(name).filterNot(_.isNull) match {
      case None => none.asRight
      case Some(json) =>
        read(json).map(_.some).toRight(NonEmptyList.one(s"The `$name` entry must be $tpe."))
    }

  // Executes the request in a POST or QUERY body. A QUERY request gives a rejection for a
  // mutation, and a POST request gives none.
  private def postBody(body: Json, mutationRejection: Option[Rejection]): F[Response[F]] = {

    // A body that is not a JSON object, or that has no `query` entry of type string, is not a
    // well-formed GraphQL-over-HTTP request. The specification asks for status 422.
    val request = body
      .asObject
      .toRight(NonEmptyList.one("The request body must be a JSON object."))
      .flatMap(obj =>
        (
          obj("query")
            .flatMap(_.asString)
            .toRight(
              NonEmptyList.one("The request body must have a `query` entry of type string.")),
          optionalParam(obj, "operationName", "a string")(_.asString),
          optionalParam(obj, "variables", "a JSON object")(_.asObject),
          optionalParam(obj, "extensions", "a JSON object")(_.asObject)
        ).parTupled)

    request.fold(
      messages => errorResponse(UnprocessableContent, messages),
      (query, op, vars, ext) => run(query, op, vars, ext, mutationRejection)
    )
  }

}

private[http4s] object WsRouteHandler {

  /**
   * The subprotocol of the socket, as the `Sec-WebSocket-Protocol` header of the handshake.
   *
   * Confusingly, the protocol is called `graphql-ws` in the spec, but the header is
   * `graphql-transport-ws`.
   *
   * Not to be confused with the `subscriptions-transport-ws` protocol which used `graphql-ws`
   * as its header and is deprecated.
   */
  val SubprotocolHeaders: Headers =
    Headers(Header.Raw(CIString("Sec-WebSocket-Protocol"), "graphql-transport-ws"))

  // The connection_init message payload has authorization information
  // which should not be logged.
  private val AuthRegEx = """("Authorization":)\s*"[^"]*"""".r.unanchored
  private val RedactedAuth = """$1 <REDACTED>"""

  /**
   * Replaces the value of the `Authorization` property of a client message with a marker.
   */
  private def redactAuth(s: String): String =
    AuthRegEx.replaceFirstIn(s, RedactedAuth)

  /**
   * Shortens a message for the log.
   */
  private def trimmed(s: String): String =
    if (s.length > 516) s"${s.take(512)} ..." else s

  // The protocol limits the reason of a close frame to 123 bytes of UTF-8.
  private val CloseReasonMaxBytes = 123
  private val Ellipsis = "..."

  /**
   * Shortens the reason of a close frame to the limit of the protocol.
   */
  private def closeReason(s: String): String =
    val bytes = s.getBytes(UTF_8)
    if bytes.length <= CloseReasonMaxBytes then s
    else
      UTF_8
        .newDecoder
        .onMalformedInput(CodingErrorAction.IGNORE)
        .decode(ByteBuffer.wrap(bytes, 0, CloseReasonMaxBytes - Ellipsis.length))
        .toString + Ellipsis

}

private[http4s] class WsRouteHandler[F[_]](
    resolver: AuthResolver[F],
    keepAlive: FiniteDuration
)(using F: Temporal[F], L: Logger[F], T: Tracer[F]) {
  import WsRouteHandler.{closeReason, redactAuth, trimmed, SubprotocolHeaders}

  private def logWebSocketFrame(f: WebSocketFrame): F[Unit] =
    f match {
      case Text(s, last) =>
        debug"Received Text frame (last=$last) from client: ${redactAuth(s)}"
      case _ => debug"Received message from client: $f"
    }

  private val toFrames: Pipe[F, Reply, WebSocketFrame] =
    _.evalMapFilter[F, WebSocketFrame] {
      case Reply.Send(m) =>
        val s = m.asJson.noSpaces
        debug"Sending to client: ${trimmed(s)}".as(Text(s).some)
      case Reply.CloseWith(err) =>
        warn"Sending error to client: ${err.code} ${err.reason} - Closing connection"
          .as(Close(err.code, closeReason(err.reason)).orElse(Close(err.code)).toOption)
      case Reply.End =>
        debug"Ending the reply stream - Closing connection".as(none)
    }

  def webSocketConnection(wsb: WebSocketBuilder2[F]): F[Response[F]] =
    T.span("graphql.routes.webSocketConnection").surround {

      // Replies to the client. A terminal reply ends the stream, which closes the socket.
      def replies(replyQueue: Queue[F, Reply]): Stream[F, WebSocketFrame] =
        Stream.fromQueueUnterminated(replyQueue).takeThrough(!_.isTerminal).through(toFrames)

      // An invalid frame closes the connection with the reserved protocol code. The close goes
      // through the connection, so the state machine stops every subscription and ignores later
      // messages.
      def handle(connection: Connection[F])(frame: WebSocketFrame): F[Unit] =
        def closeInvalid(detail: String): F[Unit] =
          connection.closeWith(GraphQLWSError.InvalidMessage(detail))

        frame match {
          case Text(s, _) =>
            Either
              .catchNonFatal(parser.decode[FromClient](s))
              .flatten
              .fold(
                e => closeInvalid(e.getMessage),
                m => connection.receive(m)
              )

          case Close(_) =>
            connection.close

          case f =>
            closeInvalid(s"expected a text frame, got ${f.getClass.getSimpleName}")
        }

      // Input from the client. Each frame goes on a queue, so slow work on one message does not
      // delay the read of the next frame, and one fiber keeps the message order.
      def receive(connection: Connection[F]): Pipe[F, WebSocketFrame, Nothing] =
        in =>
          Stream
            .eval(Queue.unbounded[F, WebSocketFrame])
            .flatMap: messages =>
              in.evalTap(logWebSocketFrame)
                .foreach(messages.offer)
                .concurrently(
                  Stream.fromQueueUnterminated(messages).foreach(handle(connection)))

      val sendReceive: Pipe[F, WebSocketFrame, WebSocketFrame] = in =>
        for {
          replyQueue <- Stream.eval(Queue.unbounded[F, Reply])
          connection <- Stream.resource(Connection(resolver, replyQueue))
          frame <- replies(replyQueue).mergeHaltBoth(in.through(receive(connection)))
        } yield frame

      wsb.withHeartbeat(keepAlive).withHeaders(SubprotocolHeaders).build(sendReceive)
    }

}
