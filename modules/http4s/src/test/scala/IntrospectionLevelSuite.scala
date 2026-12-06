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

import BaseSuite.ClientOption.*
import cats.effect.IO
import io.circe.Json

import grackle.QueryCompiler.IntrospectionLevel
import grackle.Result
import grackle.circe.CirceMapping
import grackle.syntax.*

class IntrospectionLevelSuite extends BaseSuite {

  val graphQLService: GraphQLService[IO] =
    TestService(TestMapping)

  override def routesConfig: RoutesConfig =
    RoutesConfig(introspection = IntrospectionLevel.Disabled)

  test("[http] Disabled rejects __schema for an authenticated client.") {
    interceptGraphQL("No field '__schema' for type Query")(
      query(None, "query { __schema { queryType { name } } }", None, Http))
  }

  test("[http] Disabled still runs a data query.") {
    query(None, "query { echo(s: \"hi\") }", None, Http).void
  }

  test("[ws] Disabled rejects __schema for an authenticated client.") {
    interceptGraphQL("No field '__schema' for type Query")(
      query(None, "query { __schema { queryType { name } } }", None, Ws))
  }
}

object TypenameMapping extends CirceMapping[IO] {
  val schema = schema"""
    type Query { thing: Thing! }
    type Thing { name: String! }
  """
  val QueryType = schema.ref("Query")
  val ThingType = schema.ref("Thing")
  val typeMappings = TypeMappings.unchecked(
    ObjectMapping(
      QueryType,
      List(
        CursorFieldJson("thing", _ => Result(Json.obj()), Nil)
      )),
    ObjectMapping(
      ThingType,
      List(
        CursorFieldJson("name", _ => Result(Json.fromString("a thing")), Nil)
      ))
  )
}

class TypenameOnlySuite extends BaseSuite {

  val graphQLService: GraphQLService[IO] =
    TestService(TypenameMapping)

  override def routesConfig: RoutesConfig =
    RoutesConfig(introspection = IntrospectionLevel.TypenameOnly)

  test("[http] TypenameOnly rejects __schema.") {
    interceptGraphQL("Introspection is disabled")(
      query(None, "query { __schema { queryType { name } } }", None, Http))
  }

  test("[http] TypenameOnly answers __typename.") {
    query(None, "query { thing { __typename name } }", None, Http).void
  }
}
