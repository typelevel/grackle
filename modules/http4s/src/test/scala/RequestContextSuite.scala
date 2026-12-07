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

import BaseSuite.ClientOption.*
import cats.effect.IO
import fs2.Stream
import io.circe.Json
import io.circe.literal.*
import org.http4s.{AuthScheme, Credentials}
import org.http4s.headers.Authorization

import grackle.Env
import grackle.QueryCompiler.{Elab, SelectElaborator}
import grackle.circe.CirceMapping
import grackle.syntax.*

// A mapping that answers with the user of the request context. The elaborator reads the env that
// `Routes` passes to `compile`, and the subscription reads the env of the root cursor.
object ContextMapping extends CirceMapping[IO] {
  val schema = schema"""
    type Query { whoAmI: String! }
    type Subscription { whoAmI: String! }
  """
  val QueryType = schema.ref("Query")
  val SubscriptionType = schema.ref("Subscription")
  val typeMappings = TypeMappings.unchecked(
    ObjectMapping(
      QueryType,
      List(
        CursorFieldJson("whoAmI", c => c.envR[String]("user").map(Json.fromString), Nil)
      )
    ),
    ObjectMapping(
      SubscriptionType,
      List(
        RootStream.computeJson("whoAmI") { (_, e) =>
          Stream.emit(e.getR[String]("user").map(Json.fromString)).covary[IO]
        }
      )
    )
  )
  override val selectElaborator = SelectElaborator {
    case (QueryType | SubscriptionType, "whoAmI", Nil) =>
      // Proves that the env of `compile` reaches elaboration: the value moves from the root env
      // into the local env of the field, where the cursor reads it.
      Elab.env[String]("user").flatMap {
        case Some(u) => Elab.env("user" -> u)
        case None => Elab.failure("No user in the context.")
      }
  }
}

class RequestContextSuite extends BaseSuite {

  val graphQLService: GraphQLService[IO] =
    TestService(ContextMapping)

  override def authenticator: Authenticator[IO] =
    Authenticator.authorization[IO] {
      case Some(Authorization(Credentials.Token(AuthScheme.Bearer, t))) =>
        IO.pure(Auth(Env("user" -> t)))
      case _ => IO.pure(Auth.Denied("Access denied."))
    }

  test("[http] The context of the request reaches the elaborator.") {
    expect(Some("bob"), "query { whoAmI }", Right(json"""{ "whoAmI": "bob" }"""), None, Http)
  }

  test("[ws] The context of the socket reaches a subscription.") {
    openSubscription(Some("bob"), "subscription { whoAmI }", None).use {
      case (sub, _) =>
        assertIO(sub.compile.toList.timeout(1.second), List(json"""{ "whoAmI": "bob" }"""))
    }
  }
}
