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
import fs2.Stream
import io.circe.Json

import grackle.Query.Binding
import grackle.QueryCompiler.{Elab, SelectElaborator}
import grackle.Result
import grackle.Value.StringValue
import grackle.circe.CirceMapping
import grackle.syntax.*

// The GraphQL schema and mapping that the test suites share.

object TestMapping extends CirceMapping[IO] {
  val schema = schema"""
    type Query {
      echo(s: String): String!
      slow: String!
    }
    type Mutation {
      slowUpdate: String!
    }
    type Subscription {
      echo(s: String): String!
      ticks: String!
      failing: String!
    }
  """
  val QueryType = schema.ref("Query")
  val MutationType = schema.ref("Mutation")
  val SubscriptionType = schema.ref("Subscription")
  // A single result that arrives after 10 seconds, so a test can act while it runs.
  private val slowResult: IO[Result[Json]] =
    IO.sleep(10.seconds).as(Result(Json.fromString("done")))
  val typeMappings = TypeMappings.unchecked(
    ObjectMapping(
      QueryType,
      List(
        CursorFieldJson("echo", c => c.envR[String]("s").map(Json.fromString), Nil),
        RootEffect.computeJson("slow")((_, _) => slowResult)
      )),
    ObjectMapping(
      MutationType,
      List(
        RootEffect.computeJson("slowUpdate")((_, _) => slowResult)
      )),
    ObjectMapping(
      SubscriptionType,
      List(
        RootStream.computeJson("echo") { (_, e) =>
          val r = e.getR[String]("s").map(Json.fromString)
          Stream(r, r, r).covary[IO]
        },
        // A source stream that never ends, so a test can close the subscription while it runs.
        RootStream.computeJson("ticks") { (_, _) =>
          Stream.awakeEvery[IO](25.milliseconds).as(Result(Json.fromString("tick")))
        },
        // Two results, then a failure of the source stream.
        RootStream.computeJson("failing") { (_, _) =>
          Stream(Result(Json.fromString("first")), Result(Json.fromString("second")))
            .covary[IO] ++
            Stream.raiseError[IO](new RuntimeException("boom"))
        }
      )
    )
  )
  override val selectElaborator = SelectElaborator {
    case (_, "echo", List(Binding("s", StringValue(s)))) => Elab.env("s" -> s)
  }
}

object PingMapping extends CirceMapping[IO] {
  val schema = schema"""
    type Query { ping: String! }
  """
  val QueryType = schema.ref("Query")
  val typeMappings = TypeMappings.unchecked(
    ObjectMapping(QueryType)(
      CursorFieldJson("ping", _ => Result.success(Json.fromString("pong")), Nil)
    )
  )
}
