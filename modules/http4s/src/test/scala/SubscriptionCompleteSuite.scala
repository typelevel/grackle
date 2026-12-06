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

import cats.effect.*
import cats.implicits.*
import io.circe.{Json, JsonObject}
import io.circe.literal.*

class SubscriptionCompleteSuite extends BaseSuite {

  val graphQLService: GraphQLService[IO] =
    TestService(TestMapping)

  test(
    "server sends Complete when the source stream ends, and a later client Complete is a no-op") {
    // The client sends no `complete` before the stream ends, so the stream can only end because
    // the server sends `Complete`. The id is gone from the server-side map by then, so the late
    // client cleanup changes nothing. TestMapping's Subscription.echo emits exactly 3 results and
    // then ends.
    val vars = JsonObject("abc" -> Json.fromString("foo"))
    openSubscription(none, """subscription($abc: String) { echo(s: $abc) }""", vars.some).use {
      case (sub, cleanup) =>
        for {
          obt <- sub.compile.toList.timeout(5.seconds)
          _ <- cleanup
        } yield assertEquals(obt, List.fill(3)(json"""{ "echo": "foo" }"""))
    }
  }

  test(
    "a failure of the source stream gives the client the results so far, then an error message") {
    for {
      errorRef <- IO.ref(Option.empty[ResponseException])
      results <- subscription(
        bearerToken = none,
        query = "subscription { failing }",
        mutations = Right(IO.unit),
        variables = none,
        onError = e => errorRef.set(Some(e))
      )
      err <- errorRef.get
    } yield {
      assertEquals(results, List(json"""{"failing":"first"}""", json"""{"failing":"second"}"""))
      assert(
        err.exists(_.errors.head.message.contains("Internal Error")),
        s"expected an Internal Error via onError, got: $err")
    }
  }
}
