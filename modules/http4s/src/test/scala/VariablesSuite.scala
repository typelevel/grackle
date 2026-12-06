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

import BaseSuite.ClientOption
import BaseSuite.ClientOption.*
import cats.effect.*
import cats.implicits.*
import io.circe.Json
import io.circe.literal.*

// This suite tests that variables make it through.

class VariablesSuite extends BaseSuite {
  val graphQLService: GraphQLService[IO] =
    TestService(TestMapping)

  def testQuery(option: ClientOption): IO[Unit] =
    expect(
      bearerToken = none,
      query = """query($abc: String) { echo(s: $abc) }""",
      expected = Right(json"""{ "echo": "foo" }"""),
      variables = Json.obj("abc" -> Json.fromString("foo")).asObject,
      client = option
    )

  test("[http] Variables should be passed.") {
    testQuery(Http)
  }

  test("[ws, one-off] Variables should be passed.") {
    testQuery(Ws)
  }
}
