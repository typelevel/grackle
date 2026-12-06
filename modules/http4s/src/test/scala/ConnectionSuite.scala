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
 * A suite that sends client messages to an in-process connection on the virtual clock, and
 * asserts on the replies. There is no socket and no server.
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

  // The default query is `ticks`, a source stream that never ends, so the operation stays active.
  protected def subscribe(id: String, query: String = "subscription { ticks }"): FromClient =
    fromClient(s"""{"id":"$id","type":"subscribe","payload":{"query":"$query"}}""")

  protected val ack: Reply = Reply.Send(FromServer.ConnectionAck)

  /**
   * The service that the connection authorizes against.
   */
  protected val testService: GraphQLService[IO] =
    TestService(TestMapping)

  // Runs the script against a connection that received no `connection_init` message, then returns
  // every reply that the connection made, after the given settle time. Use this to test the
  // handshake itself. For everything else, use `repliesOf`.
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

  // Runs the script against an initialized connection on the virtual clock, then returns every
  // reply that the connection made, after the given settle time. A script can sleep between
  // messages, so a test can put a client message after the result of an operation.
  protected def repliesOf(
      settle: FiniteDuration
  )(script: Connection[IO] => IO[Unit]): IO[List[Reply]] =
    rawRepliesOf(settle)(conn => conn.receive(init) *> script(conn))

  // Sends the messages to an initialized connection on the virtual clock, then returns every
  // reply that the connection made, after the given settle time.
  protected def repliesAfter(settle: FiniteDuration)(ms: FromClient*): IO[List[Reply]] =
    repliesOf(settle)(conn => ms.toList.traverse_(conn.receive))
}
