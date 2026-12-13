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

package demo

import cats.effect.{IO, Resource}
import cats.syntax.all._
import com.comcast.ip4s._
import org.http4s.HttpRoutes
import org.http4s.ember.server.EmberServerBuilder
import org.http4s.server.websocket.WebSocketBuilder2
import org.typelevel.log4cats.Logger
import org.typelevel.otel4s.metrics.Meter
import org.typelevel.otel4s.trace.Tracer

import grackle.Mapping
import grackle.http4s.{Authenticator, GraphQLRoutes, RoutesConfig}

object DemoServer {
  // #routes
  // The GraphQL HTTP, web socket and GraphiQL endpoints all at the same `/<path>`.
  // `Authenticator.open` gives every client full access.
  def mkRoutes(path: String)(mapping: Mapping[IO])(
      implicit logger: Logger[IO],
      tracer: Tracer[IO],
      meter: Meter[IO]): IO[GraphQLRoutes[IO]] =
    GraphQLRoutes(mapping, Authenticator.open[IO], RoutesConfig(graphQLPath = path))
  // #routes

  // #server
  def mkServer(graphQLRoutes: WebSocketBuilder2[IO] => HttpRoutes[IO]): Resource[IO, Unit] =
    // Spin up the server ...
    EmberServerBuilder
      .default[IO]
      .withHost(ip"0.0.0.0")
      .withPort(port"8080")
      .withHttpWebSocketApp(graphQLRoutes(_).orNotFound)
      .build
      .void
  // #server
}
