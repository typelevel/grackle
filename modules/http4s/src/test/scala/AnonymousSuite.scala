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
import io.circe.{Json, JsonObject}
import io.circe.literal.*
import org.http4s.{AuthScheme, Credentials, Method, Request, Status}
import org.http4s.circe.*
import org.http4s.client.websocket.WSFrame
import org.http4s.headers.Authorization

import grackle.{Env, Result}
import grackle.QueryCompiler.IntrospectionLevel

// What the routes do with a client that sends no credentials or a rejected token.
// `RequestContextSuite` covers an accepted token.
class AnonymousSuite extends BaseSuite {
  import BaseSuite.ClientOption.*

  val graphQLService: GraphQLService[IO] = TestService(TestMapping)

  // "bob" is a user. Any other token is a refusal. No token means anonymous.
  override def authenticator: Authenticator[IO] =
    Authenticator.authorization[IO] {
      case None => IO.pure(Auth.Anonymous)
      case Some(Authorization(Credentials.Token(AuthScheme.Bearer, "bob"))) =>
        IO.pure(Auth(Env("user" -> "bob")))
      case Some(_) => IO.pure(Auth.Denied("bad token"))
    }

  // --- an anonymous client ------------------------------------------------------

  test("[http] An anonymous client reads the schema.") {
    query(None, "query { __schema { queryType { name } } }", None, Http).map(j =>
      assertEquals(
        j.hcursor.downField("__schema").downField("queryType").downField("name").as[String],
        Right("Query")
      ))
  }

  test("[http] An anonymous client cannot read a data field.") {
    interceptGraphQL("Field 'echo' requires authentication.")(
      query(None, "query { echo(s: \"hi\") }", None, Http)
    )
  }

  test("[ws] An anonymous client reads the schema.") {
    query(None, "query { __schema { queryType { name } } }", None, Ws).void
  }

  // --- a rejected token ---------------------------------------------------------

  // The 403 response carries a well-formed GraphQL response with the GraphQL media type, so the
  // client reads the body and reports the errors in it.
  test("[http] A rejected token gives 403 with the GraphQL media type and an errors body.") {
    jsonResponse { uri =>
      Request[IO](Method.POST, uri)
        .withEntity(json"""{"query": "query { echo(s: \"hi\") }"}""")
        .putHeaders(Authorization(Credentials.Token(AuthScheme.Bearer, "steve")))
    }.map {
      case (status, headers, body) =>
        assertEquals(status, Status.Forbidden)
        assertErrorBody(headers, body)
        assertEquals(messagesOf(body), List("bad token"), body.spaces2)
    }
  }

  test("[ws] A rejected token closes with code 4403 and the message of the refusal.") {
    rawWsFrames(1)(
      WSFrame.Text("""{"type":"connection_init","payload":{"Authorization":"Bearer steve"}}""")
    ).map {
      case List(WSFrame.Close(code, reason)) =>
        assertEquals(code, 4403)
        // `GraphQLWSError.Forbidden` writes the reason as `s"Forbidden: $msg"`.
        assertEquals(reason, "Forbidden: bad token")
      case other =>
        fail(s"Expected one close frame, got $other")
    }
  }

  // --- the introspection mapping ------------------------------------------------

  // The introspection mapping is what an anonymous client sees under `AnonymousPolicy.IntrospectionOnly`.
  // The HTTP tests above cover the query type. These tests cover the mutation and the subscription
  // root types directly, because the mapping lists the root types one by one.
  private lazy val introspectionOnly: GraphQLService[IO] =
    TestService(IntrospectionMapping[IO](TestMapping.schema))

  // Compiles the document with the introspection mapping and asserts the message of the refusal.
  private def assertRejects(
      query: String,
      message: String,
      extensions: Option[JsonObject] = None): IO[Unit] =
    introspectionOnly
      .request(RequestContext.empty, query, None)(
        introspectionOnly.parse(_, None, IntrospectionLevel.Full))
      .map {
        case Result.Failure(ps) =>
          assertEquals(ps.head.message, message)
          if (extensions.isDefined) assertEquals(ps.head.extensions, extensions)
        case other => fail(s"Expected a failure, got $other")
      }

  test("The introspection mapping rejects a mutation field.") {
    assertRejects(
      "mutation { slowUpdate }",
      "Field 'slowUpdate' requires authentication.",
      extensions = Some(JsonObject("code" -> Json.fromString("UNAUTHENTICATED"))))
  }

  test("The introspection mapping rejects a subscription field.") {
    assertRejects("subscription { echo(s: \"hi\") }", "Field 'echo' requires authentication.")
  }
}
