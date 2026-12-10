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

import cats.effect.{ExitCode, IO, IOApp}
import cats.syntax.all._
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger
import org.typelevel.otel4s.metrics.Meter
import org.typelevel.otel4s.trace.Tracer

import demo.DemoServer.{mkRoutes, mkServer}
import demo.starwars.StarWarsMapping
import demo.world.WorldMapping

// #main
object Main extends IOApp {
  implicit val logger: Logger[IO] = Slf4jLogger.getLogger[IO]
  implicit val tracer: Tracer[IO] = Tracer.noop[IO]
  implicit val meter: Meter[IO] = Meter.noop[IO]

  def run(args: List[String]): IO[ExitCode] = {
    (for {
      starWars <- StarWarsMapping[IO].evalMap(mkRoutes("starwars"))
      world <- WorldMapping[IO].evalMap(mkRoutes("world"))
      _ <- mkServer(wsb => starWars.routes(wsb) <+> world.routes(wsb))
    } yield ()).useForever
  }
}
// #main
