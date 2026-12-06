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

import cats.effect.*
import cats.implicits.*
import org.http4s.*
import org.http4s.MediaType.`application/graphql-response+json`
import org.http4s.client.websocket.WSFrame
import org.http4s.headers.{`Content-Type`, Accept}
import org.typelevel.ci.*

// By default, the GraphiQL path, the GraphQL path and the WebSocket path are the same. The `Accept`
// header selects GraphiQL or the GraphQL route, and the `Upgrade` header selects the WebSocket route.
class SharedPathSuite extends BaseSuite {

  val graphQLService: GraphQLService[IO] =
    TestService(PingMapping)

  // The `Accept` header that a browser sends when it opens a page.
  private val BrowserAccept =
    "text/html,application/xhtml+xml,application/xml;q=0.9,*/*;q=0.8"

  private def accept(a: String): Accept =
    Accept.parse(a).fold(throw _, identity)

  private def get(
      accept: Option[String],
      params: (String, String)*): IO[(Status, Headers, String)] =
    rawResponse { uri =>
      val req = Request[IO](Method.GET, uri.withQueryParams(params.toMap))
      accept.fold(req)(a => req.putHeaders(this.accept(a)))
    }

  private implicit class HeadersOps(headers: Headers) {
    def mediaType: Option[MediaType] = headers.get[`Content-Type`].map(_.mediaType)
    def vary: Option[String] = headers.get(ci"Vary").map(_.head.value)
  }

  test("a browser gets GraphiQL") {
    get(BrowserAccept.some).map {
      case (status, headers, body) =>
        assertEquals(status, Status.Ok)
        assertEquals(headers.mediaType, MediaType.text.html.some)
        assertEquals(headers.vary, "Accept".some)
        assert(body.contains("GraphiQL"), body)
    }
  }

  test("a browser gets GraphiQL when the request has a query parameter") {
    get(BrowserAccept.some, "query" -> "{ ping }").map {
      case (status, headers, _) =>
        assertEquals(status, Status.Ok)
        assertEquals(headers.mediaType, MediaType.text.html.some)
    }
  }

  test("a GraphQL client gets a GraphQL response") {
    get(`application/graphql-response+json`.show.some, "query" -> "{ ping }").map {
      case (status, headers, body) =>
        assertEquals(status, Status.Ok)
        assertEquals(headers.mediaType, `application/graphql-response+json`.some)
        assertEquals(headers.vary, "Accept".some)
        assert(body.contains("pong"), body)
    }
  }

  test("a GET request without a query parameter varies by Accept") {
    get(`application/graphql-response+json`.show.some).map {
      case (status, headers, _) =>
        assertEquals(status, Status.UnprocessableContent)
        assertEquals(headers.vary, "Accept".some)
    }
  }

  test("a wildcard gets a GraphQL response") {
    get("*/*".some, "query" -> "{ ping }").map {
      case (status, headers, _) =>
        assertEquals(status, Status.Ok)
        assertEquals(headers.mediaType, `application/graphql-response+json`.some)
    }
  }

  test("a q value of 0 for text/html gets a GraphQL response") {
    get("text/html;q=0, */*".some, "query" -> "{ ping }").map {
      case (status, headers, _) =>
        assertEquals(status, Status.Ok)
        assertEquals(headers.mediaType, `application/graphql-response+json`.some)
    }
  }

  test("the same q value for text/html and for GraphQL gets a GraphQL response") {
    get("text/html, application/json".some, "query" -> "{ ping }").map {
      case (status, headers, _) =>
        assertEquals(status, Status.Ok)
        assertEquals(headers.mediaType, MediaType.application.json.some)
    }
  }

  test("no Accept header gets a GraphQL response") {
    get(none, "query" -> "{ ping }").map {
      case (status, headers, _) =>
        assertEquals(status, Status.Ok)
        assertEquals(headers.mediaType, MediaType.application.json.some)
    }
  }

  test("a WebSocket handshake opens a connection") {
    rawWsFrames(1)(WSFrame.Text("""{"type":"connection_init"}""")).map { frames =>
      assert(
        frames.exists {
          case WSFrame.Text(s, _) => s.contains("connection_ack"); case _ => false
        },
        s"got $frames")
    }
  }
}
