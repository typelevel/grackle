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

import scala.concurrent.duration.FiniteDuration

import cats.effect.IO
import cats.effect.testkit.TestControl
import cats.syntax.all.*
import io.circe.parser.decode
import munit.CatsEffectSuite
import org.typelevel.log4cats.Logger
import org.typelevel.otel4s.trace.Tracer

/**
 * Sends client messages to an in-process connection on the virtual clock, and asserts on the
 * replies. No socket, no server.
 */
abstract class ConnectionSuite extends CatsEffectSuite {

  implicit val logger: Logger[IO] = BaseSuite.logger
  implicit val tracer: Tracer[IO] = Tracer.noop[IO]

  /**
   * Decodes a client message from its wire format.
   */
  protected def fromClient(s: String): FromClient =
    decode[FromClient](s).fold(throw _, identity)

  protected val init: FromClient = FromClient.ConnectionInit()

  protected val ping: FromClient = FromClient.Ping

  protected def complete(id: String): FromClient = FromClient.Complete(id)

  // `ticks` never ends, so the operation stays active.
  protected def subscribe(id: String, query: String = "subscription { ticks }"): FromClient =
    FromClient.Subscribe(id, GraphQLRequest(query))

  protected val ack: Reply = Reply.Send(FromServer.ConnectionAck)

  /**
   * Service that the connection authorizes against.
   */
  protected val testService: GraphQLService[IO] =
    TestService(TestMapping)

  // Replies of a connection without `connection_init`, after the settle time. For handshake
  // tests only. Else, use `repliesOf`.
  protected def rawRepliesOf(
      settle: FiniteDuration,
      authenticator: Authenticator[IO] = Authenticator.open[IO]
  )(script: Connection[IO] => IO[Unit]): IO[List[Reply]] =
    TestControl.executeEmbed {
      BaseSuite.connectionResource(testService, authenticator).use {
        case (conn, queue) =>
          script(conn) *>
            IO.sleep(settle) *>
            queue.tryTakeN(none)
      }
    }

  // Replies of an initialized connection, after the settle time. Scripts can sleep, to send
  // messages after operation results.
  protected def repliesOf(
      settle: FiniteDuration
  )(script: Connection[IO] => IO[Unit]): IO[List[Reply]] =
    rawRepliesOf(settle)(conn => conn.receive(init) *> script(conn))

  // Replies of an initialized connection to the messages, after the settle time.
  protected def repliesAfter(settle: FiniteDuration)(ms: FromClient*): IO[List[Reply]] =
    repliesOf(settle)(conn => ms.toList.traverse_(conn.receive))
}
