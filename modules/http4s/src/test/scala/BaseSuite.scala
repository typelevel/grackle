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

import java.net.SocketException

import scala.concurrent.duration.*

import cats.effect.*
import cats.effect.std.Queue
import cats.effect.unsafe.{IORuntime, IORuntimeConfig}
import cats.implicits.*
import com.comcast.ip4s.*
import fs2.Stream
import io.circe.{parser, Json, JsonObject}
import munit.CatsEffectSuite
import munit.catseffect.IOFixture
import org.http4s.{Uri as Http4sUri, *}
import org.http4s.MediaType.`application/graphql-response+json`
import org.http4s.client.Client
import org.http4s.client.websocket.{WSClient, WSFrame, WSRequest}
import org.http4s.ember.server.EmberServerBuilder
import org.http4s.headers.{`Content-Type`, Authorization}
import org.http4s.jdkhttpclient.{JdkHttpClient, JdkWSClient}
import org.http4s.server.Server
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger
import org.typelevel.otel4s.trace.Tracer

object BaseSuite {

  sealed trait ClientOption

  object ClientOption {
    case object Http extends ClientOption
    case object Ws extends ClientOption
  }

  def reportFailure: Throwable => Unit = {
    case e: IllegalArgumentException if e.getMessage == "statusCode" => ()
    case e: SocketException if e.getMessage == "Connection reset" => ()
    case _: ResponseException => ()
    case e if e.getMessage == "Reached End Of Stream" => ()
    case e => print("BaseSuite.reportFailure: "); e.printStackTrace
  }

  val logger: Logger[IO] = Slf4jLogger.getLoggerFromName("grackle-http4s-test")

  // In-process connection and reply queue, to test messages without a socket or server.
  def connectionResource(
      service: GraphQLService[IO],
      authenticator: Authenticator[IO] = Authenticator.open[IO],
      config: RoutesConfig = RoutesConfig.Default
  )(
      implicit logger: Logger[IO],
      tracer: Tracer[IO]): Resource[IO, (Connection[IO], Queue[IO, Reply])] =
    for {
      queue <- Resource.eval(Queue.unbounded[IO, Reply])
      conn <- Connection[IO](new AuthResolver(service, authenticator, config), queue)
    } yield (conn, queue)

  // Like the global runtime, but shows unhandled errors (above).
  val runtime: IORuntime = {
    val (compute, _, _) =
      IORuntime.createWorkStealingComputeThreadPool(reportFailure = reportFailure)
    val (blocking, _) = IORuntime.createDefaultBlockingExecutionContext()
    val (scheduler, _) = IORuntime.createDefaultScheduler()
    IORuntime(compute, blocking, scheduler, () => (), IORuntimeConfig())
  }
}

abstract class BaseSuite extends CatsEffectSuite {
  import BaseSuite.ClientOption

  /* Subclasses must implement. */
  def graphQLService: GraphQLService[IO]

  /* Override to test authentication. */
  def authenticator: Authenticator[IO] = Authenticator.open[IO]

  /* Override to test policies, paths or keepalive. */
  def routesConfig: RoutesConfig = RoutesConfig.Default

  override lazy val munitIoRuntime: IORuntime = BaseSuite.runtime

  implicit val logger: Logger[IO] = BaseSuite.logger
  implicit val tracer: Tracer[IO] = Tracer.noop[IO]

  private def server: Resource[IO, Server] = {
    val routes = GraphQLRoutes.fromService(graphQLService, authenticator, routesConfig)
    EmberServerBuilder
      .default[IO]
      .withPort(port"0")
      .withHttpWebSocketApp(routes.routes(_).orNotFound)
      .withShutdownTimeout(250.millis)
      .build
  }

  // URI of the endpoint at `path`, which can have more than one segment.
  protected def endpointUri(svr: Server, path: String): Http4sUri =
    svr
      .baseUri
      .withPath(svr.baseUri.path.concat(Http4sUri.Path.unsafeFromString(path)).toAbsolute)

  private def fetchClient(
      bearerToken: Option[String])(svr: Server): Resource[IO, TestClient] = {
    val uri = endpointUri(svr, routesConfig.graphQLPath)
    val hs = Headers(
      bearerToken.map(s => Authorization(Credentials.Token(AuthScheme.Bearer, s))))
    Resource.pure(new HttpTestClient(httpClientFixture(), uri, hs))
  }

  private def wsUri(svr: Server): Http4sUri =
    endpointUri(svr, routesConfig.wsPath.getOrElse(routesConfig.graphQLPath))
      .copy(scheme = Http4sUri.Scheme.unsafeFromString("ws").some)

  // WebSocket handshake request with the required subprotocol.
  protected def wsRequest(svr: Server): WSRequest =
    WSRequest(wsUri(svr)).withHeaders(WsRouteHandler.SubprotocolHeaders)

  protected def streamingClient(bearerToken: Option[String])(
      svr: Server): Resource[IO, WsTestClient] = {
    val ps = JsonObject.fromIterable(
      bearerToken.map(s => "Authorization" -> Json.fromString(s"Bearer $s")))
    WsTestClient.connect(wsClientFixture(), wsUri(svr), ps)
  }

  // Status, headers and body text of a raw request. For assertions on what GraphQL clients
  // hide, such as the status code and media type.
  protected def rawResponse(
      mkRequest: Http4sUri => Request[IO]): IO[(Status, Headers, String)] =
    Resource
      .eval(IO(serverFixture()))
      .flatMap(svr =>
        httpClientFixture().run(mkRequest(endpointUri(svr, routesConfig.graphQLPath))))
      .use(resp => resp.bodyText.compile.string.map((resp.status, resp.headers, _)))

  // Like `rawResponse`, with the body as JSON. Non-JSON bodies become `Json.Null`.
  protected def jsonResponse(mkRequest: Http4sUri => Request[IO]): IO[(Status, Headers, Json)] =
    rawResponse(mkRequest).map {
      case (status, headers, text) =>
        (status, headers, parser.parse(text).getOrElse(Json.Null))
    }

  // GET the GraphQL endpoint with the given query parameters.
  protected def jsonGet(params: (String, String)*): IO[(Status, Headers, Json)] =
    jsonResponse(uri => Request[IO](Method.GET, uri.withQueryParams(params.toMap)))

  // `errors` list of a response body, or empty.
  protected def errorsOf(body: Json): List[Json] =
    body.hcursor.downField("errors").as[List[Json]].getOrElse(Nil)

  // Error messages of a response body.
  protected def messagesOf(body: Json): List[String] =
    errorsOf(body).flatMap(_.hcursor.downField("message").as[String].toOption)

  // Asserts the GraphQL media type, a non-empty `errors` list with messages, and no `data`.
  protected def assertErrorBody(headers: Headers, body: Json): Unit = {
    val contentType = headers.get[`Content-Type`].map(_.mediaType)
    assertEquals(contentType, `application/graphql-response+json`.some)
    val errors = errorsOf(body)
    assert(errors.nonEmpty, s"Expected an errors list, got: ${body.spaces2}")
    assert(!body.hcursor.downField("data").succeeded, s"Expected no data, got: ${body.spaces2}")
    errors.foreach { error =>
      assert(
        error.hcursor.downField("message").as[String].isRight,
        s"Expected a message, got: ${error.spaces2}")
    }
  }

  // Sends raw frames and returns the first `count` server frames, or fewer if the socket
  // closes. For frames that GraphQL clients cannot send, such as fragments or invalid JSON.
  protected def rawWsFrames(count: Int)(frames: WSFrame*): IO[List[WSFrame]] =
    Resource
      .eval(IO(serverFixture()))
      .flatMap(svr => wsClientFixture().connect(wsRequest(svr)))
      // The client queues incoming frames, so sends before the read lose nothing.
      .use(conn =>
        conn.sendMany(frames.toList) *> conn.receiveStream.take(count.toLong).compile.toList)
      .timeout(10.seconds)

  protected lazy val serverFixture: IOFixture[Server] =
    ResourceSuiteLocalFixture("server", server)

  protected lazy val httpClientFixture: IOFixture[Client[IO]] =
    ResourceSuiteLocalFixture("http-client", JdkHttpClient.simple[IO])

  protected lazy val wsClientFixture: IOFixture[WSClient[IO]] =
    ResourceSuiteLocalFixture(
      "ws-client",
      JdkWSClient.simple[IO].map(WsTestClient.closingCleanly))

  // Clients come first, so that munit closes them before the server stops.
  override def munitFixtures =
    List(httpClientFixture, wsClientFixture, serverFixture)

  def connection(
      cop: ClientOption,
      bearerToken: Option[String]): Server => Resource[IO, TestClient] =
    cop match {
      case ClientOption.Http => s => fetchClient(bearerToken)(s)
      case ClientOption.Ws => streamingClient(bearerToken)
    }

  def expect(
      bearerToken: Option[String],
      query: String,
      expected: Either[List[String], Json],
      variables: Option[JsonObject] = None,
      client: ClientOption
  ): IO[Unit] = {
    val op = this.query(bearerToken, query, variables, client)
    expected.fold(
      errors =>
        op.intercept[ResponseException]
          .map(_.errors.toList.map(_.message))
          .assertEquals(errors),
      success => op.map(_.spaces2).assertEquals(success.spaces2)
    )
  }

  def query(
      bearerToken: Option[String],
      query: String,
      variables: Option[JsonObject],
      client: ClientOption
  ): IO[Json] =
    connection(client, bearerToken)(serverFixture())
      .use(_.request(query, variables).flatMap(_.raiseErrors))

  private def dataOf(
      responses: Stream[IO, TestResponse],
      onError: ResponseException => IO[Unit]
  ): Stream[IO, Json] =
    Stream.eval(IO.ref(false)).flatMap { started =>
      responses.evalMap { response =>
        started.flatModify {
          case false if response.data.isEmpty => (false, response.raiseErrors.map(_.some))
          case _ => (true, response.failure.traverse_(onError).as(response.data))
        }
      }.unNone
    }

  // Subscribes on an open connection. Returns the results and, separately, the cleanup that
  // sends `complete`.
  protected def allocateSubscription(
      conn: WsTestClient,
      query: String,
      variables: Option[JsonObject],
      onError: ResponseException => IO[Unit] = _ => IO.unit
  ): IO[(Stream[IO, Json], IO[Unit])] =
    conn.subscribe(query, variables).map {
      case (responses, cleanup) => (dataOf(responses, onError), cleanup)
    }

  // Opens a connection and subscribes. The Resource owns the connection. The cleanup ends only
  // the subscription.
  protected def openSubscription(
      bearerToken: Option[String],
      query: String,
      variables: Option[JsonObject]
  ): Resource[IO, (Stream[IO, Json], IO[Unit])] =
    streamingClient(bearerToken)(serverFixture())
      .evalMap(allocateSubscription(_, query, variables))

  def subscription(
      bearerToken: Option[String],
      query: String,
      variables: Option[JsonObject],
      onError: ResponseException => IO[Unit] = _ => IO.unit
  ): IO[List[Json]] =
    streamingClient(bearerToken)(serverFixture()).use { conn =>
      allocateSubscription(conn, query, variables, onError).flatMap {
        case (sub, cleanup) => sub.compile.toList.timeout(2.seconds).guarantee(cleanup)
      }
    }

  def subscriptionExpect(
      bearerToken: Option[String],
      query: String,
      expected: List[Json],
      variables: Option[JsonObject]
  ): IO[Unit] =
    subscription(bearerToken, query, variables).map { obt =>
      assertEquals(obt.map(_.spaces2), expected.map(_.spaces2))
    }

  def interceptGraphQL(messages: String*)(fa: IO[Any]): IO[Unit] =
    fa.attempt.flatMap {
      case Left(ResponseException(es, _)) =>
        assertEquals(messages.toList, es.toList.map(_.message)).pure[IO]
      case Left(other) => IO.raiseError(other)
      case Right(a) => fail(s"Expected failure, got $a")
    }
}
