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
import cats.syntax.all.*
import io.circe.Json
import io.circe.literal.*
import munit.CatsEffectSuite
import org.http4s.{Header, HttpApp, Method, Request, Status}
import org.http4s.circe.*
import org.http4s.headers.Authorization
import org.http4s.implicits.*
import org.http4s.server.websocket.WebSocketBuilder2
import org.typelevel.log4cats.Logger
import org.typelevel.otel4s.metrics.Meter
import org.typelevel.otel4s.trace.Tracer

import grackle.{Env, ValidationException}
import grackle.circe.CirceMapping
import grackle.syntax.*

object BrokenMapping extends CirceMapping[IO] {
  val schema = schema"""type Query { foo: Int, bar: Int }"""
  val QueryType = schema.ref("Query")
  val typeMappings = TypeMappings.unchecked(ObjectMapping(QueryType, Nil))
}

class GraphQLRoutesSuite extends CatsEffectSuite {

  implicit val logger: Logger[IO] = BaseSuite.logger
  implicit val tracer: Tracer[IO] = Tracer.noop[IO]
  implicit val meter: Meter[IO] = Meter.noop[IO]

  private val routesConfig =
    RoutesConfig(wsPath = Some("ws"), graphiqlPath = Some("graphiql.html"))

  private val openRoutes = GraphQLRoutes(TestMapping, Authenticator.open[IO], routesConfig)

  private val echo = json"""{"query": "query { echo(s: \"hi\") }"}"""

  private def post(app: HttpApp[IO], path: String): IO[(Status, Json)] =
    app
      .run(Request[IO](Method.POST, uri"/".addPath(path)).withEntity(echo))
      .flatMap(response => response.as[Json].tupleLeft(response.status))

  private def get(
      app: HttpApp[IO],
      path: String,
      headers: (String, String)*): IO[(Status, String)] =
    app
      .run(
        Request[IO](Method.GET, uri"/".addPath(path))
          .putHeaders(headers.map(Header.ToRaw.keyValuesToRaw)*))
      .flatMap(response => response.bodyText.compile.string.tupleLeft(response.status))

  private val upgrade = List(
    "Connection" -> "Upgrade",
    "Upgrade" -> "websocket",
    "Sec-WebSocket-Key" -> "dGhlIHNhbXBsZSBub25jZQ==",
    "Sec-WebSocket-Version" -> "13")

  test("GraphQLRoutes.apply raises for a mapping that does not validate.") {
    GraphQLRoutes(BrokenMapping, Authenticator.open[IO]).intercept[ValidationException]
  }

  test("GraphQLRoutes.unvalidated accepts a mapping that does not validate.") {
    GraphQLRoutes.unvalidated(BrokenMapping, Authenticator.open[IO]).void
  }

  test("httpRoutes answers a query.") {
    openRoutes.flatMap { graphQL =>
      post(graphQL.httpRoutes.orNotFound, "graphql").map {
        case (status, body) =>
          assertEquals(status, Status.Ok)
          assertEquals(body, json"""{"data": {"echo": "hi"}}""")
      }
    }
  }

  test("httpRoutes has no web socket endpoint.") {
    openRoutes.flatMap { graphQL =>
      get(graphQL.httpRoutes.orNotFound, "ws", upgrade*).map {
        case (status, _) =>
          assertEquals(status, Status.NotFound)
      }
    }
  }

  test("The GraphiQL page of httpRoutes has no subscription client.") {
    openRoutes.flatMap { graphQL =>
      get(graphQL.httpRoutes.orNotFound, "graphiql.html").map {
        case (status, page) =>
          assertEquals(status, Status.Ok)
          assert(page.contains("url: '/graphql'"), page)
          assert(!page.contains("subscriptionClient"), page)
      }
    }
  }

  test("routes has the web socket endpoint, and its GraphiQL page has a subscription client.") {
    (openRoutes, WebSocketBuilder2[IO]).flatMapN { (graphQL, wsb) =>
      val app = graphQL.routes(wsb).orNotFound
      for {
        ws <- get(app, "ws", upgrade*)
        html <- get(app, "graphiql.html")
        posted <- post(app, "graphql")
        (wsStatus, _) = ws
        (status, page) = html
        (postStatus, _) = posted
      } yield {
        assertEquals(wsStatus, Status.NotImplemented)
        assertEquals(status, Status.Ok)
        assert(page.contains("subscriptionClient: createClient({ url: '/ws' })"), page)
        assertEquals(postStatus, Status.Ok)
      }
    }
  }

  test("The routes use the authenticator and the config.") {
    val authenticator = Authenticator.authorization[IO] {
      case Some(Authorization(_)) => Auth(Env("user" -> "bob")).pure[IO]
      case None => Auth.Anonymous.pure[IO]
    }
    GraphQLRoutes(
      TestMapping,
      authenticator,
      RoutesConfig(graphQLPath = "api/test", anonymous = AnonymousPolicy.Deny)).flatMap {
      graphQL =>
        post(graphQL.httpRoutes.orNotFound, "api/test").map {
          case (status, _) =>
            assertEquals(status, Status.Forbidden)
        }
    }
  }
}
