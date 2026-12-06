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

import cats.effect.IO
import io.circe.Json
import io.circe.literal.*
import io.circe.parser.parse
import org.http4s.{Header, Method, Request, Status}
import org.http4s.circe.*
import org.http4s.client.websocket.WSFrame
import org.typelevel.ci.CIString

import grackle.Env

// Reads an API key from the `X-Api-Key` header, or from the `apiKey` property of
// `connection_init`. The `Authorization` header is not used.
class CustomAuthenticatorSuite extends BaseSuite {

  val graphQLService: GraphQLService[IO] = TestService(TestMapping)

  private val ApiKey = CIString("X-Api-Key")

  // "sesame" is the key of "bob". Any other key is a refusal. No key means anonymous.
  override def authenticator: Authenticator[IO] =
    Authenticator[IO] { credentials =>
      val key = credentials match {
        case Credentials.WebSocket(payload) => payload.flatMap(_("apiKey")).flatMap(_.asString)
        case Credentials.Http(request) => request.headers.get(ApiKey).map(_.head.value)
      }
      IO.pure {
        key match {
          case Some("sesame") => Auth(Env("user" -> "bob"))
          case Some(_) => Auth.Denied("bad key")
          case None => Auth.Anonymous
        }
      }
    }

  private val echo = json"""{"query": "query { echo(s: \"hi\") }"}"""

  private def post(key: String): IO[(Status, Json)] =
    jsonResponse { uri =>
      Request[IO](Method.POST, uri).withEntity(echo).putHeaders(Header.Raw(ApiKey, key))
    }.map { case (status, _, body) => (status, body) }

  private def init(key: String): WSFrame =
    WSFrame.Text(s"""{"type":"connection_init","payload":{"apiKey":"$key"}}""")

  private val subscribe: WSFrame =
    WSFrame.Text(json"""{"id": "1", "type": "subscribe", "payload": $echo}""".noSpaces)

  test("[http] The authenticator reads the key of a request header.") {
    post("sesame").map {
      case (status, body) =>
        assertEquals(status, Status.Ok)
        assertEquals(body, json"""{"data": {"echo": "hi"}}""")
    }
  }

  test("[ws] The authenticator reads the key of the connection_init payload.") {
    rawWsFrames(2)(init("sesame"), subscribe).map {
      case List(WSFrame.Text(ack, _), WSFrame.Text(next, _)) =>
        assertEquals(parse(ack), Right(json"""{"type": "connection_ack"}"""))
        assertEquals(
          parse(next),
          Right(json"""{"id": "1", "type": "next", "payload": {"data": {"echo": "hi"}}}"""))
      case other =>
        fail(s"Expected an ack and a result, got $other")
    }
  }
}
