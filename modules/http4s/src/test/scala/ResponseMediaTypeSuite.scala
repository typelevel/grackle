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
import io.circe.Json
import org.http4s.*
import org.http4s.MediaType.{`application/graphql-response+json`, application}
import org.http4s.circe.*
import org.http4s.headers.{`Content-Type`, Accept}

// The routes select the media type of the response from the `Accept` header. `NegotiateSuite`
// covers the selection itself. These tests cover the wiring: the selected media type reaches the
// `Content-Type` header, and a failed selection gives status 406.
class ResponseMediaTypeSuite extends BaseSuite {

  val graphQLService: GraphQLService[IO] =
    TestService(PingMapping)

  private val GraphQLJson = "application/graphql-response+json"
  private val LegacyJson = "application/json"

  // POST a query with the given `Accept` header value.
  private def post(
      accept: String,
      query: String = "query { ping }"): IO[(Status, Option[MediaType], String)] =
    rawResponse { uri =>
      Request[IO](Method.POST, uri)
        .withEntity(Json.obj("query" -> Json.fromString(query)))
        .putHeaders(Accept.parse(accept).fold[Accept](throw _, identity))
    }.map {
      case (status, headers, body) =>
        (status, headers.get[`Content-Type`].map(_.mediaType), body)
    }

  test("Accept of the GraphQL media type gives the GraphQL media type") {
    post(GraphQLJson).map {
      case (status, mediaType, _) =>
        assertEquals(status, Status.Ok)
        assertEquals(mediaType, `application/graphql-response+json`.some)
    }
  }

  test("Accept of the legacy media type gives the legacy media type on a 200 response") {
    post(LegacyJson).map {
      case (status, mediaType, _) =>
        assertEquals(status, Status.Ok)
        assertEquals(mediaType, application.json.some)
    }
  }

  test("a legacy client gets the GraphQL media type on an error response") {
    post(LegacyJson, "query { nope }").map {
      case (status, mediaType, _) =>
        assert(!status.isSuccess, s"Expected an error status, got: $status")
        assertEquals(mediaType, `application/graphql-response+json`.some)
    }
  }

  test(
    "an Accept header without a supported media type gives 406 with the message of the negotiation") {
    post("text/html").map {
      case (status, mediaType, body) =>
        assertEquals(status, Status.NotAcceptable)
        assert(!mediaType.contains(`application/graphql-response+json`), s"got $mediaType")
        assertEquals(
          body,
          s"Unsupported 'Accept' header 'text/html'. Supported media types are '$GraphQLJson' and '$LegacyJson'.")
    }
  }
}
