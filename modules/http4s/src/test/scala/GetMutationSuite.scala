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

import java.util.concurrent.atomic.AtomicInteger

import cats.effect.*
import io.circe.Json
import org.http4s.*
import org.http4s.headers.Allow

import grackle.{Context, Result}
import grackle.circe.CirceMapping
import grackle.syntax.*

// Mapping used by GetMutationSuite. It exposes a trivial Query type and a
// Mutation type whose only field, `increment`, increments a shared counter and
// returns the new value. We use an AtomicInteger so it is accessible from both
// the server-side mapping and the test-side assertions without going through IO.
object GetMutationMapping extends CirceMapping[IO] {

  val counter: AtomicInteger = new AtomicInteger(0)

  val schema = schema"""
    type Query {
      ping: String!
    }
    type Mutation {
      increment: Int!
    }
  """

  val QueryType = schema.ref("Query")
  val MutationType = schema.ref("Mutation")

  val typeMappings = TypeMappings.unchecked(
    ObjectMapping(QueryType)(
      CursorField[String]("ping", _ => Result.success("pong"))
    ),
    ObjectMapping(MutationType)(
      // computeCursor: run the effect and return a CirceCursor whose focus is
      // a JSON object containing the mutation result. The interpreter then
      // calls cursor.field("increment") which looks up "increment" in the
      // JSON object and returns the Int leaf value.
      RootEffect.computeCursor("increment") { (_, env) =>
        IO(counter.incrementAndGet()).map { n =>
          val json = Json.obj("increment" -> Json.fromInt(n))
          CirceCursor(Context(MutationType), json, None, env).success
        }
      }
    )
  )
}

// Tests that GET requests correctly reject mutations and still allow queries.
class GetMutationSuite extends BaseSuite {

  val graphQLService: GraphQLService[IO] =
    TestService(GetMutationMapping)

  private val mutationDoc = "mutation { increment }"
  // A document that contains both a query and a mutation operation, so we can
  // verify that the operation-name selector is what matters, not the document.
  private val mixedDoc = "query Ping { ping } mutation Inc { increment }"

  // The specification requires status 405, the `Allow` header, and a well-formed GraphQL
  // response body with the GraphQL media type.
  test(
    "GET a mutation returns 405 with Allow: POST and a GraphQL errors body, and does not execute it") {
    val before = GetMutationMapping.counter.get()
    jsonGet("query" -> mutationDoc).map {
      case (status, headers, body) =>
        assertEquals(status, Status.MethodNotAllowed)
        assertEquals(headers.get[Allow], Some(Allow(Method.POST)))
        assertErrorBody(headers, body)
        assertEquals(
          GetMutationMapping.counter.get(),
          before,
          "Counter must not change when a mutation is rejected via GET")
    }
  }

  test("POST a mutation still executes and returns 200") {
    val before = GetMutationMapping.counter.get()
    this
      .query(
        bearerToken = None,
        query = mutationDoc,
        variables = None,
        client = BaseSuite.ClientOption.Http
      )
      .map { json =>
        assertEquals(json, Json.obj("increment" -> Json.fromInt(before + 1)))
        assertEquals(GetMutationMapping.counter.get(), before + 1)
      }
  }

  // --- mixed document: operation-name selection --------------------

  test("GET a query operation from a mixed document succeeds") {
    jsonGet("query" -> mixedDoc, "operationName" -> "Ping").map {
      case (status, _, _) =>
        assertEquals(status, Status.Ok)
    }
  }

  test("GET a mutation operation from a mixed document returns 405") {
    jsonGet("query" -> mixedDoc, "operationName" -> "Inc").map {
      case (status, headers, _) =>
        assertEquals(status, Status.MethodNotAllowed)
        assertEquals(headers.get[Allow], Some(Allow(Method.POST)))
    }
  }
}
