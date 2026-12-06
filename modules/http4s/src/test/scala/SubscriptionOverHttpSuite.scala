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
import io.circe.Json
import org.http4s.{Headers, Method, Request, Status}
import org.http4s.circe.*

class SubscriptionOverHttpSuite extends BaseSuite {

  val graphQLService: GraphQLService[IO] =
    TestService(TestMapping)

  private val query = "subscription { ticks }"

  // Assert that the response is 422 Unprocessable Content with a well-formed GraphQL JSON body
  // whose first error message names subscriptions as the problem. The 5-second timeout turns a
  // regression (server blocks forever collecting the stream) into a fast failure.
  private def assert422SubscriptionError(response: IO[(Status, Headers, Json)]): IO[Unit] =
    response.timeout(5.seconds).map {
      case (status, headers, body) =>
        assertEquals(status, Status.UnprocessableContent)
        assertErrorBody(headers, body)
        val msg = errorsOf(body).head.hcursor.downField("message").as[String].getOrElse("")
        assert(
          msg.toLowerCase.contains("subscription"),
          s"Expected message to mention 'subscription', got: $msg")
    }

  test("[http, POST] subscription returns 422 with JSON errors body") {
    assert422SubscriptionError {
      jsonResponse(uri =>
        Request[IO](Method.POST, uri).withEntity(Json.obj("query" -> Json.fromString(query))))
    }
  }
}
