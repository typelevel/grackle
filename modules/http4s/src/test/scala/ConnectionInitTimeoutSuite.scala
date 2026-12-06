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

import cats.effect.IO
import cats.syntax.all.*

/**
 * The graphql-transport-ws protocol reserves close code 4408 for a connection that sends no
 * `connection_init` message before the wait time passes. This suite runs the connection on the
 * virtual clock and reads the replies straight off the queue.
 */
final class ConnectionInitTimeoutSuite extends ConnectionSuite {

  private val timeoutClose: Reply =
    Reply.CloseWith(GraphQLWSError.InitializationTimeout)

  private val beforeExpiry: FiniteDuration = Connection.ConnectionInitWaitTimeout - 1.nano
  private val afterExpiry: FiniteDuration = Connection.ConnectionInitWaitTimeout + 1.nano

  test("no connection_init before the timeout closes the socket with code 4408") {
    rawRepliesOf(afterExpiry)(_ => IO.unit).map { obt =>
      assertEquals(
        obt.lastOption,
        timeoutClose.some,
        s"expected a 4408 close request, got $obt")
    }
  }

  test("the timeout close does not arrive before the wait time passes") {
    rawRepliesOf(beforeExpiry)(_ => IO.unit).map { obt =>
      assert(!obt.contains(timeoutClose), s"the timer fired early, got $obt")
    }
  }

  test("a timely connection_init prevents the 4408 close") {
    rawRepliesOf(afterExpiry)(_.receive(init)).map { obt =>
      assert(!obt.contains(timeoutClose), s"the timer fired after connection_init, got $obt")
    }
  }

  test("slow authorization after a timely connection_init does not cause a 4408 close") {
    val slow =
      Authenticator[IO] { _ =>
        IO.sleep(Connection.ConnectionInitWaitTimeout * 2) *> Authenticator
          .open[IO]
          .authenticate(Credentials.WebSocket(none))
      }
    rawRepliesOf(Connection.ConnectionInitWaitTimeout * 3, slow)(_.receive(init)).map { obt =>
      assert(
        !obt.contains(timeoutClose),
        s"slow authorization was reported as a 4408, got $obt")
      assert(obt.contains(ack), s"the connection was not acknowledged, got $obt")
    }
  }

  test("a close from the client prevents a later 4408 close") {
    rawRepliesOf(afterExpiry)(_.close).map { obt =>
      assert(!obt.contains(timeoutClose), s"the timer fired after close, got $obt")
    }
  }
}
