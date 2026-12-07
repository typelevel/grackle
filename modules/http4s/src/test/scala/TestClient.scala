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

import cats.data.NonEmptyList
import cats.effect.{IO, Ref, Resource}
import cats.effect.std.Queue
import cats.syntax.all.*
import fs2.Stream
import io.circe.{parser, Decoder, Json, JsonObject}
import io.circe.syntax.*
import org.http4s.{Headers, MediaType, Method, QValue, Request, Uri}
import org.http4s.circe.*
import org.http4s.client.Client
import org.http4s.client.websocket.{WSClient, WSConnectionHighLevel, WSFrame, WSRequest}
import org.http4s.headers.Accept

import grackle.Problem

/**
 * The errors of a GraphQL response, and the data of the response if it has any.
 */
final case class ResponseException(errors: NonEmptyList[Problem], data: Option[Json])
    extends Exception(errors.map(_.message).toList.mkString("\n"))

/**
 * A GraphQL response, as a client reads it.
 */
final case class TestResponse(data: Option[Json], errors: List[Problem]) {

  /**
   * The errors of the response as an exception, if it has any.
   */
  def failure: Option[ResponseException] =
    NonEmptyList.fromList(errors).map(ResponseException(_, data))

  /**
   * The data of the response. Raises `ResponseException` if the response has errors.
   */
  def raiseErrors: IO[Json] =
    failure.fold(
      IO.fromOption(data)(new RuntimeException("The response has no data and no errors.")))(
      IO.raiseError)
}

object TestResponse {

  // The tests look at the message of an error only.
  private implicit val problemDecoder: Decoder[Problem] =
    Decoder.instance(_.get[String]("message").map(Problem(_)))

  /**
   * A response that has errors and no data.
   */
  def errors(json: Json): Decoder.Result[TestResponse] =
    json.as[List[Problem]].map(TestResponse(none, _))

  implicit val testResponseDecoder: Decoder[TestResponse] =
    Decoder.instance { c =>
      (c.get[Option[Json]]("data"), c.get[Option[List[Problem]]]("errors")).mapN {
        (data, errors) => TestResponse(data, errors.orEmpty)
      }
    }
}

/**
 * A GraphQL client for the tests.
 */
trait TestClient {

  /**
   * Runs a query or a mutation.
   */
  def request(query: String, variables: Option[JsonObject] = None): IO[TestResponse]
}

object TestClient {

  /**
   * The body of a GraphQL request.
   */
  def requestBody(query: String, variables: Option[JsonObject]): Json =
    Json.obj("query" -> query.asJson, "variables" -> variables.asJson).dropNullValues
}

/**
 * A client that sends each request with POST.
 */
final class HttpTestClient(client: Client[IO], uri: Uri, headers: Headers) extends TestClient {

  // The specification requires the GraphQL media type in the `Accept` header.
  private val accept: Accept =
    Accept(
      MediaType.`application/graphql-response+json`.withQValue(QValue.One),
      MediaType.application.json.withQValue(QValue.unsafeFromString("0.9"))
    )

  // The server gives a GraphQL response body at every status, so the status is not read.
  def request(query: String, variables: Option[JsonObject]): IO[TestResponse] =
    client
      .run(
        Request[IO](Method.POST, uri, headers = headers.put(accept))
          .withEntity(TestClient.requestBody(query, variables)))
      .use(_.bodyText.compile.string)
      .flatMap(body => IO.fromEither(parser.decode[TestResponse](body)))
}

/**
 * A client of the GraphQL over WebSocket protocol. One socket carries every operation.
 *
 * @param operations
 *   the responses for each active operation, by id. `None` ends an operation.
 */
final class WsTestClient private (
    socket: WSConnectionHighLevel[IO],
    operations: Ref[IO, Map[String, Queue[IO, Option[TestResponse]]]],
    ids: Ref[IO, Int]
) extends TestClient {

  private def send(tpe: String, fields: (String, Json)*): IO[Unit] =
    socket.send(WSFrame.Text(Json.fromFields(("type" -> tpe.asJson) +: fields).noSpaces))

  // Ends the operation on the client side.
  private def end(id: String): IO[Unit] =
    operations.modify(m => (m - id, m.get(id))).flatMap(_.traverse_(_.offer(none)))

  private def receive(id: String, response: TestResponse): IO[Unit] =
    operations.get.flatMap(_.get(id).traverse_(_.offer(response.some)))

  // Gives each message of the server to its operation. An `error` message ends the operation.
  private def dispatch(text: String): IO[Unit] =
    IO.fromEither(parser.parse(text)).flatMap { json =>
      val c = json.hcursor
      IO.fromEither((c.get[String]("type"), c.get[Option[String]]("id")).tupled).flatMap {
        case ("next", Some(id)) =>
          IO.fromEither(c.get[TestResponse]("payload")).flatMap(receive(id, _))
        case ("error", Some(id)) =>
          IO.fromEither(c.get[Json]("payload").flatMap(TestResponse.errors))
            .flatMap(receive(id, _)) *> end(id)
        case ("complete", Some(id)) => end(id)
        case _ => IO.unit
      }
    }

  // Reads the socket until it closes, which ends every operation.
  private val dispatchAll: IO[Unit] =
    socket
      .receiveStream
      .collect { case WSFrame.Text(text, _) => text }
      .foreach(dispatch)
      .compile
      .drain
      .guarantee(
        operations.getAndSet(Map.empty).flatMap(_.values.toList.traverse_(_.offer(none))))

  /**
   * Starts an operation. Returns its responses, and an action that sends `complete` to the
   * server and ends the stream. The stream also ends when the server ends the operation.
   */
  def subscribe(
      query: String,
      variables: Option[JsonObject] = None): IO[(Stream[IO, TestResponse], IO[Unit])] =
    for {
      id <- ids.getAndUpdate(_ + 1).map(_.toString)
      queue <- Queue.unbounded[IO, Option[TestResponse]]
      _ <- operations.update(_.updated(id, queue))
      _ <- send(
        "subscribe",
        "id" -> id.asJson,
        "payload" -> TestClient.requestBody(query, variables))
    } yield (
      Stream.fromQueueNoneTerminated(queue),
      send("complete", "id" -> id.asJson) *> end(id))

  // An operation that ends without a response raises an error.
  def request(query: String, variables: Option[JsonObject]): IO[TestResponse] =
    subscribe(query, variables).flatMap {
      case (responses, stop) =>
        responses.head.compile.lastOrError.guarantee(stop)
    }
}

object WsTestClient {

  /**
   * Wraps a client so that each socket completes the close handshake when it is released
   */
  def closingCleanly(client: WSClient[IO]): WSClient[IO] =
    WSClient[IO](respondToPings = false) { req =>
      client.connect(req).flatTap { socket =>
        val awaitClose =
          socket.receiveStream.collectFirst { case close: WSFrame.Close => close }.compile.drain
        Resource.onFinalize(
          (socket.send(WSFrame.Close(1000, "")).attempt *> awaitClose.attempt)
            .void
            .timeout(2.seconds))
      }
    }

  /**
   * Opens a socket and initializes the connection with `payload`. Raises an error if the server
   * does not acknowledge the connection.
   */
  def connect(client: WSClient[IO], uri: Uri, payload: JsonObject): Resource[IO, WsTestClient] =
    for {
      socket <- client.connectHighLevel(
        WSRequest(uri).withHeaders(WsRouteHandler.SubprotocolHeaders))
      ws <- Resource.eval(
        (IO.ref(Map.empty[String, Queue[IO, Option[TestResponse]]]), IO.ref(1))
          .mapN(new WsTestClient(socket, _, _)))
      _ <- Resource.eval(ws.send("connection_init", "payload" -> payload.asJson))
      _ <- Resource.eval(socket.receive.flatMap {
        case Some(WSFrame.Text(text, _))
            if parser
              .parse(text)
              .exists(_.hcursor.get[String]("type").contains("connection_ack")) =>
          IO.unit
        case other =>
          IO.raiseError(new RuntimeException(s"Expected connection_ack, got $other"))
      })
      _ <- ws.dispatchAll.background
    } yield ws
}
