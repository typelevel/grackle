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

private[http4s] object Routes {

  /**
   * Builds the shared route state once. Without a `WebSocketBuilder2`, there is no WebSocket
   * route.
   */
  def forService[F[_]: Async](
      service: GraphQLService[F],
      authenticator: Authenticator[F],
      config: RoutesConfig
  )(implicit L: Logger[F], T: Tracer[F]): Option[WebSocketBuilder2[F]] => HttpRoutes[F] = {

    val dsl = new Http4sDsl[F] {}
    import dsl._

    val GraphQLPath = RoutePath(config.graphQLPath)
    val WsPath = RoutePath(config.wsPath.getOrElse(config.graphQLPath))
    val GraphiQLPath = RoutePath(config.graphiQLPath.getOrElse(config.graphQLPath))

    val resolver = new AuthResolver[F](service, authenticator, config)

    val wsHandler = new WsRouteHandler(resolver, config.keepAlive)

    // On GET, `variables` and `extensions` are JSON objects encoded in a string.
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
          jsonObjectDecoder("variables"))
    object ExtensionsMatcher
        extends OptionalValidatingQueryParamDecoderMatcher[JsonObject]("extensions")(
          jsonObjectDecoder("extensions"))

    // The spec requires a GraphQL body even for internal errors. The client gets a generic
    // message, and only the log gets the cause.
    def internalErrorResponse(t: ResponseMediaType)(err: Throwable): F[Response[F]] =
      L.error(err)("Internal error in GraphQL request handling.") *>
        t.errorResponse[F](InternalServerError, "Internal server error.").pure[F]

    // Gives 406 if the client accepts no supported media type. Also the error boundary of all
    // HTTP GraphQL routes, as the first point that knows the response media type.
    def negotiated(req: Request[F])(use: ResponseMediaType => F[Response[F]]): F[Response[F]] =
      ResponseMediaType
        .negotiateOrError(req.headers)
        .fold(
          e => HttpRouteHandler.discardBody(req) *> NotAcceptable(e),
          t => use(t).handleErrorWith(internalErrorResponse(t))
        )

    // Error response with one message and one header.
    def refuse(
        req: Request[F],
        status: Status,
        message: String,
        header: Header.ToRaw): F[Response[F]] =
      negotiated(req)(t =>
        HttpRouteHandler
          .discardBody(req)
          .as(t.errorResponse[F](status, message).putHeaders(header)))

    // Negotiates the media type, then authorizes the client.
    def withHandler(req: Request[F])(
        use: HttpRouteHandler[F] => F[Response[F]]): F[Response[F]] =
      negotiated(req) { t =>
        resolver.resolve(Credentials.Http(req)).flatMap {
          case Right((s, ctx)) => use(new HttpRouteHandler(s, ctx, config, t))
          case Left(message) =>
            HttpRouteHandler.discardBody(req).as(t.errorResponse[F](Forbidden, message))
        }
      }

    def graphiQL(rootPath: Path, withWs: Boolean): F[Response[F]] =
      Ok(
        GraphiQL(
          rootPath.concat(GraphQLPath.path).toString,
          Option.when(withWs)(rootPath.concat(WsPath.path).toString)))
        .map(_.withContentType(`Content-Type`(MediaType.text.html)))

    val wsShared = WsPath == GraphQLPath || WsPath == GraphiQLPath

    // GET responses on the GraphQL path depend on `Accept`, so caches must key on it.
    val varyAccept = Header.Raw(CIString("Vary"), "Accept")

    // Methods of the GraphQL path.
    val allowed = Allow(Method.GET, Method.POST, Method.QUERY, Method.OPTIONS)

    // Detects browsers. Wildcards do not count as `text/html`, so GraphQL clients that send
    // `*/*` still reach the GraphQL routes.
    def prefersHtml(req: Request[F]): Boolean =
      req.headers.get[Accept].exists { accept =>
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
      }

    // WebSocket handshakes ask for `websocket` in the `Upgrade` header.
    val webSocketProtocol = CIString("websocket")
    def isWebSocketUpgrade(req: Request[F]): Boolean =
      req.headers.get[Upgrade].exists(_.values.exists(_.name == webSocketProtocol))

    // On a shared path, span names tell handshakes and page loads from GraphQL requests.
    val wsSpan = if (wsShared) s"GET $WsPath (websocket)" else s"GET $WsPath"

    // On a shared path, matches handshakes only, so it must come before the HTTP routes.
    def webSocketRoute(
        wsb: WebSocketBuilder2[F]): PartialFunction[Request[F], F[Response[F]]] = {
      case req @ GET -> WsPath() if !wsShared || isWebSocketUpgrade(req) =>
        T.span(wsSpan).surround {
          debug"GET WebSocket: $req" *> wsHandler.webSocketConnection(wsb)
        }
    }

    def httpRoutes(withWs: Boolean): PartialFunction[Request[F], F[Response[F]]] = {
      val graphiQLShared = GraphiQLPath == GraphQLPath || (withWs && GraphiQLPath == WsPath)
      val graphiQLSpan =
        if (graphiQLShared) s"GET $GraphiQLPath (graphiql)" else s"GET $GraphiQLPath"

      {

        // GraphiQL. On a shared path, only browsers match.
        // Root path: request path without the GraphiQL segments.
        case req @ GET -> GraphiQLPath() if !graphiQLShared || prefersHtml(req) =>
          T.span(graphiQLSpan).surround {
            graphiQL(
              Path(req.uri.path.segments.dropRight(GraphiQLPath.segments.length)).toAbsolute,
              withWs).map(r => if (graphiQLShared) r.putHeaders(varyAccept) else r)
          }

        // GET: the operation is in the URI query string.
        case req @ GET -> GraphQLPath() :? QueryMatcher(query) +& OperationNameMatcher(
              op) +& VariablesMatcher(vars) +& ExtensionsMatcher(exts) =>
          T.span(s"GET $GraphQLPath").surround {
            debug"GET one off: query=$query, op=$op, vars=$vars, exts=$exts" *>
              withHandler(req)(_.oneOffGet(query, op, vars, exts)).map(_.putHeaders(varyAccept))
          }

        // GET without `query` is not a well-formed request: 422.
        case req @ GET -> GraphQLPath() =>
          T.span(s"GET $GraphQLPath").surround {
            debug"GET one off: no query parameter" *>
              refuse(
                req,
                UnprocessableContent,
                "The request must have a `query` parameter.",
                varyAccept)
          }

        // POST: the operation is in a JSON body.
        case req @ POST -> GraphQLPath() =>
          T.span(s"POST $GraphQLPath").surround {
            debug"POST one off: request=$req" *>
              withHandler(req)(_.oneOffPost(req))
          }

        // QUERY (RFC 10008): same body as POST, but caches can store the response, which varies
        // on `Accept`.
        case req @ Method.QUERY -> GraphQLPath() =>
          T.span(s"QUERY $GraphQLPath").surround {
            debug"QUERY one off: request=$req" *>
              withHandler(req)(_.oneOffQuery(req)).map(_.putHeaders(varyAccept))
          }

        // OPTIONS lists the supported methods (RFC 9110).
        // `Accept-Query` advertises QUERY support and its body media type (RFC 10008).
        case OPTIONS -> GraphQLPath() =>
          T.span(s"OPTIONS $GraphQLPath").surround {
            NoContent().map(_.putHeaders(allowed, `Accept-Query`(ResponseMediaType.Json)))
          }

        // Other methods: 405, which requires the `Allow` header (RFC 9110).
        case req @ _ -> GraphQLPath() =>
          T.span(s"${req.method} $GraphQLPath").surround {
            debug"Unsupported method ${req.method}" *>
              refuse(
                req,
                MethodNotAllowed,
                s"The method ${req.method.name} is not allowed. Use GET, POST or QUERY.",
                allowed)
          }

      }
    }

    wsBuilder =>
      HttpRoutes.of[F](
        wsBuilder.fold(httpRoutes(false))(wsb => webSocketRoute(wsb).orElse(httpRoutes(true))))
  }

}

private[http4s] object HttpRouteHandler {

  /**
   * Drains the request body, for responses that do not read it.
   */
  def discardBody[F[_]: Concurrent](req: Request[F]): F[Unit] =
    req.body.compile.drain

  // Refusal of an operation that the request method does not allow.
  private final case class Rejection(
      status: Status,
      message: String,
      headers: Headers = Headers.empty)

  // 422 for subscription over HTTP, on every method
  private val SubscriptionRejection: Rejection =
    Rejection(
      Status.UnprocessableContent,
      "Subscription operations are not supported over HTTP. Use the WebSocket transport.")

  // 405 for mutation on GET
  private val GetMutationRejection: Rejection =
    Rejection(
      Status.MethodNotAllowed,
      "Mutation operations are not supported on a GET request. Use a POST request.",
      Headers(Allow(Method.POST))
    )

  // 422 for mutation on QUERY
  private val QueryMutationRejection: Rejection =
    Rejection(
      Status.UnprocessableContent,
      "Mutation operations are not supported on a QUERY request. Use a POST request.")
}

private[http4s] class HttpRouteHandler[F[_]: Temporal: Tracer](
    service: GraphQLService[F],
    context: RequestContext,
    config: RoutesConfig,
    acceptedType: ResponseMediaType
) {

  import HttpRouteHandler.{
    GetMutationRejection,
    QueryMutationRejection,
    Rejection,
    SubscriptionRejection
  }
  import Status.{BadRequest, Ok, UnprocessableContent, UnsupportedMediaType}

  // data, no errors -> 200 Ok
  // data and errors -> 294 Partial Success, or 200 Ok for legacy clients
  // no data         -> `failureStatus`, which the caller selects from the cause
  private def statusFor(result: Result[Json], failureStatus: Status): Status =
    result match {
      case Result.Success(_) => Ok
      case Result.Warning(_, _) => acceptedType.partialSuccessStatus
      case _ => failureStatus
    }

  // Internal errors raise here. The error boundary in `Routes.forService` turns them into 500.
  def toResponse(
      result: Result[Json],
      failureStatus: Status = UnprocessableContent): F[Response[F]] =
    service
      .mapping
      .mkResponse(result)
      .map(acceptedType.response[F](statusFor(result, failureStatus), _))

  // Response with one error message and no data.
  private def errorResponse(status: Status, message: String): F[Response[F]] =
    acceptedType.errorResponse[F](status, message).pure[F]

  // Response with several error messages and no data.
  private def errorResponse(status: Status, messages: NonEmptyList[String]): F[Response[F]] =
    acceptedType.errorResponse[F](status, messages).pure[F]

  // 400 if the document does not parse. 422 if it parses, but the server cannot process it.
  private def parseFailureStatus(trace: OperationTrace[F]): Status =
    if (trace.documentParses.value) UnprocessableContent else BadRequest

  private def reject(trace: OperationTrace[F], r: Rejection): F[Response[F]] =
    trace.reject(r.message) >> errorResponse(r.status, r.message)
      .map(_.transformHeaders(_ ++ r.headers))

  // Rejects all subscriptions, and mutations if the method has a `mutationRejection`.
  private def rejectionFor(
      parsed: Result[Operation],
      mutationRejection: Option[Rejection]): Option[Rejection] =
    parsed.toOption.flatMap { op =>
      if (service.isSubscription(op)) SubscriptionRejection.some
      else mutationRejection.filter(_ => service.isMutation(op))
    }

  // Parse failures have no operation, so the document gives their status. Execution errors are
  // field errors: they need a `data` entry and a 2xx status.
  private def execute(parsed: Result[Operation], trace: OperationTrace[F]): F[Response[F]] =
    parsed match {
      case f: Result.Failure => toResponse(f, parseFailureStatus(trace))
      case _ =>
        parsed
          .flatTraverse(service.query(trace, _, config.slowQueryAfter))
          .flatMap(toResponse(_))
    }

  // One root span per request, joined to the remote context in `extensions`.
  private def run(
      query: String,
      op: Option[String],
      vars: Option[JsonObject],
      exts: Option[JsonObject],
      mutationRejection: Option[Rejection]
  ): F[Response[F]] =
    joinRemote(exts) {
      service.request(context, query, op) { trace =>
        service.parse(trace, vars, config.introspection).flatMap { parsed =>
          rejectionFor(parsed, mutationRejection).fold(execute(parsed, trace))(reject(trace, _))
        }
      }
    }

  def oneOffGet(
      query: String,
      op: Option[String],
      vars0: Option[ValidatedNel[ParseFailure, JsonObject]],
      exts0: Option[ValidatedNel[ParseFailure, JsonObject]]
  ): F[Response[F]] =
    (vars0.sequence, exts0.sequence)
      .tupled
      .fold(
        // Invalid `variables` or `extensions`: 422, with the errors of both parameters.
        errors => errorResponse(UnprocessableContent, errors.map(_.sanitized)),
        // GET must not execute mutations, per the GraphQL over HTTP spec.
        { case (vars, exts) => run(query, op, vars, exts, GetMutationRejection.some) }
      )

  def oneOffPost(req: Request[F]): F[Response[F]] =
    withJsonBody(req, Headers.empty)(postBody(_, none))

  // Same body as POST. On 415, `Accept-Query` tells the client the body media type.
  def oneOffQuery(req: Request[F]): F[Response[F]] =
    withJsonBody(req, Headers(`Accept-Query`(ResponseMediaType.Json)))(
      postBody(_, QueryMutationRejection.some))

  private def withJsonBody(req: Request[F], unsupportedHeaders: Headers)(
      use: Json => F[Response[F]]): F[Response[F]] =
    // The spec requires `application/json` support, and recommends 415 for other or no types.
    req.headers.get[`Content-Type`].map(_.mediaType) match {
      case Some(mt) if ResponseMediaType.Json.satisfiedBy(mt) => decodeJson(req)(use)
      case other =>
        val json = ResponseMediaType.Json.show
        val message = other.fold(s"A Content-Type header of '$json' is required.")(mt =>
          s"Unsupported content type '${mt.show}'. Use '$json'.")
        HttpRouteHandler.discardBody(req) *>
          errorResponse(UnsupportedMediaType, message).map(_.putHeaders(unsupportedHeaders))
    }

  private def decodeJson(req: Request[F])(use: Json => F[Response[F]]): F[Response[F]] =
    req.attemptAs[Json].value.flatMap {
      // The spec asks for 400 when the JSON body does not parse.
      case Left(failure) => errorResponse(BadRequest, failure.message)
      case Right(body) => use(body)
    }

  // Optional body parameter. `null` counts as absent. Wrong types make the request
  // not well-formed.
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

  // Runs a POST or QUERY body. Only QUERY gives a `mutationRejection`.
  private def postBody(body: Json, mutationRejection: Option[Rejection]): F[Response[F]] = {

    // Not a JSON object, or no string `query` entry: not well-formed, so 422.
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
      { case (query, op, vars, ext) => run(query, op, vars, ext, mutationRejection) }
    )
  }

}

private[http4s] object WsRouteHandler {

  /**
   * Subprotocol header of the handshake. The protocol is named `graphql-ws`, but its header
   * value is `graphql-transport-ws`. The value `graphql-ws` belongs to the deprecated
   * `subscriptions-transport-ws` protocol.
   */
  val SubprotocolHeaders: Headers =
    Headers(Header.Raw(CIString("Sec-WebSocket-Protocol"), "graphql-transport-ws"))

  // The `connection_init` payload has credentials, which must not reach the log.
  private val AuthRegEx = """("Authorization":)\s*"[^"]*"""".r.unanchored
  private val RedactedAuth = """$1 <REDACTED>"""

  /**
   * Redacts the `Authorization` property of a client message.
   */
  private def redactAuth(s: String): String =
    AuthRegEx.replaceFirstIn(s, RedactedAuth)

  /**
   * Shortens long messages for the log.
   */
  private def trimmed(s: String): String =
    if (s.length > 516) s"${s.take(512)} ..." else s

  // Protocol limit for close frame reasons, in UTF-8 bytes.
  private val CloseReasonMaxBytes = 123
  private val Ellipsis = "..."

  /**
   * Cuts a close reason to the protocol limit, without splitting a character.
   */
  private def closeReason(s: String): String = {
    val bytes = s.getBytes(UTF_8)
    if (bytes.length <= CloseReasonMaxBytes) s
    else
      UTF_8
        .newDecoder
        .onMalformedInput(CodingErrorAction.IGNORE)
        .decode(ByteBuffer.wrap(bytes, 0, CloseReasonMaxBytes - Ellipsis.length))
        .toString + Ellipsis
  }

}

private[http4s] class WsRouteHandler[F[_]](
    resolver: AuthResolver[F],
    keepAlive: FiniteDuration
)(implicit F: Temporal[F], L: Logger[F], T: Tracer[F]) {
  import WsRouteHandler.{closeReason, redactAuth, trimmed, SubprotocolHeaders}

  private def logWebSocketFrame(f: WebSocketFrame): F[Unit] =
    f match {
      case Text(s, last) =>
        L.debug(s"Received Text frame (last=$last) from client: ${redactAuth(s)}")
      case _ => debug"Received message from client: $f"
    }

  private val toFrames: Pipe[F, Reply, WebSocketFrame] =
    _.evalMapFilter[F, WebSocketFrame] {
      case Reply.Send(m) =>
        val s = m.asJson.noSpaces
        L.debug(s"Sending to client: ${trimmed(s)}").as(Text(s).some)
      case Reply.CloseWith(err) =>
        warn"Sending error to client: ${err.code} ${err.reason} - Closing connection"
          .as(Close(err.code, closeReason(err.reason)).orElse(Close(err.code)).toOption)
      case Reply.End =>
        debug"Ending the reply stream - Closing connection".as(none)
    }

  def webSocketConnection(wsb: WebSocketBuilder2[F]): F[Response[F]] =
    T.span("graphql.routes.webSocketConnection").surround {

      // Terminal replies end the stream, which closes the socket.
      def replies(replyQueue: Queue[F, Reply]): Stream[F, WebSocketFrame] =
        Stream.fromQueueUnterminated(replyQueue).takeThrough(!_.isTerminal).through(toFrames)

      // Invalid frames close through the connection, so that it stops all subscriptions and
      // ignores later messages.
      def handle(connection: Connection[F])(frame: WebSocketFrame): F[Unit] = {
        def closeInvalid(detail: String): F[Unit] =
          connection.closeWith(GraphQLWsError.InvalidMessage(detail))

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
      }

      // Queued, so that slow messages do not block frame reads. One consumer keeps the order.
      def receive(connection: Connection[F]): Pipe[F, WebSocketFrame, Nothing] =
        in =>
          Stream.eval(Queue.unbounded[F, WebSocketFrame]).flatMap { messages =>
            in.evalTap(logWebSocketFrame)
              .foreach(messages.offer)
              .concurrently(Stream.fromQueueUnterminated(messages).foreach(handle(connection)))
          }

      val sendReceive: Pipe[F, WebSocketFrame, WebSocketFrame] = in =>
        for {
          replyQueue <- Stream.eval(Queue.unbounded[F, Reply])
          connection <- Stream.resource(Connection(resolver, replyQueue))
          frame <- replies(replyQueue).mergeHaltBoth(in.through(receive(connection)))
        } yield frame

      wsb.withHeartbeat(keepAlive).withHeaders(SubprotocolHeaders).build(sendReceive)
    }

}
