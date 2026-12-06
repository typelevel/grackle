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
import io.circe.literal.*
import org.http4s.*
import org.http4s.headers.{`Content-Type`, Allow}

// The decoding of a GraphQL-over-HTTP request. A request that is not well-formed never reaches
// execution. Each test covers one branch of the decoding: the method, the `Content-Type` header,
// the body, and the parameters.
class RequestErrorSuite extends BaseSuite {

  val graphQLService: GraphQLService[IO] =
    TestService(PingMapping)

  // POST the given text with a `Content-Type` header of `application/json`.
  private def postText(text: String): IO[(Status, Headers, Json)] =
    jsonResponse { uri =>
      Request[IO](Method.POST, uri)
        .withEntity(text)
        .putHeaders(`Content-Type`(MediaType.application.json))
    }

  // POST a valid body with the given `Content-Type` header value. An absent value removes the
  // header, so the request goes out without one.
  private def postWithContentType(contentType: Option[String]): IO[(Status, Headers, Json)] =
    jsonResponse { uri =>
      val req = Request[IO](Method.POST, uri).withEntity("""{"query":"query { ping }"}""")
      contentType.fold(req.removeHeader[`Content-Type`])(ct =>
        req.putHeaders(`Content-Type`.parse(ct)))
    }

  private val query: (String, String) =
    "query" -> "query { ping }"

  private val pong: Json =
    json"""{"data":{"ping":"pong"}}"""

  // --- unsupported methods --------------------------------------------------------

  // RFC 9110 requires the `Allow` header with status 405.
  test("PUT returns 405 with an errors body and an Allow header") {
    jsonResponse(uri =>
      Request[IO](Method.PUT, uri).withEntity("""{"query":"query { ping }"}""")).map {
      case (status, headers, body) =>
        assertEquals(status, Status.MethodNotAllowed)
        assertErrorBody(headers, body)
        assertEquals(
          headers.get[Allow],
          Allow(Method.GET, Method.POST, Method.QUERY, Method.OPTIONS).some)
    }
  }

  // --- the Content-Type header of a POST ------------------------------------------

  test("POST with application/json and a charset parameter succeeds") {
    postWithContentType("application/json; charset=utf-8".some).map {
      case (status, _, _) =>
        assertEquals(status, Status.Ok)
    }
  }

  test("POST without a Content-Type header returns 415") {
    postWithContentType(none).map {
      case (status, _, body) =>
        assertEquals(status, Status.UnsupportedMediaType)
        assertEquals(
          messagesOf(body),
          List("A Content-Type header of 'application/json' is required."))
    }
  }

  // A body with an unsupported media type must not reach the GraphQL service.
  test("POST with an unsupported Content-Type returns 415 with an errors body") {
    postWithContentType("text/plain".some).map {
      case (status, headers, body) =>
        assertEquals(status, Status.UnsupportedMediaType)
        assertErrorBody(headers, body)
        assertEquals(
          messagesOf(body),
          List("Unsupported content type 'text/plain'. Use 'application/json'."))
    }
  }

  // --- the body of a POST ---------------------------------------------------------

  test("POST with a body that is not JSON returns 400 with an errors body") {
    postText("NONSENSE").map {
      case (status, headers, body) =>
        assertEquals(status, Status.BadRequest)
        assertErrorBody(headers, body)
    }
  }

  test("POST with a body that is not a JSON object returns 422 with an errors body") {
    postText("""["query"]""").map {
      case (status, headers, body) =>
        assertEquals(status, Status.UnprocessableContent)
        assertErrorBody(headers, body)
    }
  }

  test("POST without a query entry returns 422 with an errors body") {
    postText("""{"qeury": "{__typename}"}""").map {
      case (status, headers, body) =>
        assertEquals(status, Status.UnprocessableContent)
        assertErrorBody(headers, body)
    }
  }

  // --- the optional parameters of a POST body -------------------------------------

  // One error per parameter proves that the server checks each of them, and that it reports them
  // together.
  test("POST reports the errors of every parameter of the wrong type") {
    postText("""{"query":"query { ping }","operationName":42,"variables":[],"extensions":7}""")
      .map {
        case (status, headers, body) =>
          assertEquals(status, Status.UnprocessableContent)
          assertErrorBody(headers, body)
          assertEquals(errorsOf(body).size, 3)
      }
  }

  test("POST with a null parameter counts the parameter as absent") {
    postText(
      """{"query":"query { ping }","operationName":null,"variables":null,"extensions":null}""")
      .map {
        case (status, _, body) =>
          assertEquals(status, Status.Ok)
          assertEquals(body, pong)
      }
  }

  test("POST with an operationName of type string executes the named operation") {
    postText("""{"query":"query Ping { ping }","operationName":"Ping"}""").map {
      case (status, _, body) =>
        assertEquals(status, Status.Ok)
        assertEquals(body, pong)
    }
  }

  // --- the parameters of a GET ----------------------------------------------------

  test("GET without a query parameter returns 422 with an errors body") {
    jsonGet().map {
      case (status, headers, body) =>
        assertEquals(status, Status.UnprocessableContent)
        assertErrorBody(headers, body)
    }
  }

  // An empty document parses, but it holds no operation. The specification asks for status 422
  // when the server cannot determine the operation to execute.
  test("GET with an empty query parameter returns 422 with an errors body") {
    jsonGet("query" -> "").map {
      case (status, headers, body) =>
        assertEquals(status, Status.UnprocessableContent)
        assertErrorBody(headers, body)
    }
  }

  test("GET with a variables parameter that is not an object returns 422 with an errors body") {
    jsonGet(query, "variables" -> "[1,2,3]").map {
      case (status, headers, body) =>
        assertEquals(status, Status.UnprocessableContent)
        assertErrorBody(headers, body)
    }
  }

  test("GET reports the errors of both the variables and the extensions parameters") {
    jsonGet(query, "variables" -> "not json", "extensions" -> "not json").map {
      case (status, headers, body) =>
        assertEquals(status, Status.UnprocessableContent)
        assertErrorBody(headers, body)
        assertEquals(errorsOf(body).size, 2)
    }
  }

  test("GET with a valid extensions parameter executes the operation") {
    jsonGet(
      query,
      "extensions" -> """{"traceparent":"00-4bf92f3577b34da6a3ce929d0e0e4736-00f067aa0ba902b7-01"}""")
      .map {
        case (status, _, body) =>
          assertEquals(status, Status.Ok)
          assertEquals(body, pong)
      }
  }
}
