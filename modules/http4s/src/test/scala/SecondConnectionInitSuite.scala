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
 * The graphql-transport-ws protocol reserves close code 4429 for a second `connection_init`
 * message. The protocol has no re-authentication feature, so the second message is an error.
 */
final class SecondConnectionInitSuite extends ConnectionSuite {

  private val tooManyInits: Reply =
    Reply.CloseWith(GraphQLWSError.TooManyInitializationRequests)

  private def replies(ms: FromClient*): IO[List[Reply]] =
    repliesAfter(1.second)(ms*)

  test("a second connection_init closes the socket with code 4429 and is not acknowledged") {
    replies(init).map { obt =>
      assertEquals(
        obt.lastOption,
        tooManyInits.some,
        s"expected a 4429 close request, got $obt")
      assertEquals(
        obt.count(_ == ack),
        1,
        s"the second connection_init was acknowledged, got $obt")
    }
  }

  test("a message that arrives after the close is ignored") {
    replies(init, subscribe("1"), complete("1"), init).map { obt =>
      assertEquals(obt.lastOption, tooManyInits.some, s"the close was not the last reply: $obt")
    }
  }

  test("an active subscription stops when the second connection_init arrives") {
    repliesOf(1.second) { conn =>
      conn.receive(subscribe("1")) *> IO.sleep(100.milliseconds) *> conn.receive(init)
    }.map { obt =>
      assertEquals(
        obt.lastOption,
        tooManyInits.some,
        s"the subscription outlived the close: $obt")
    }
  }
}
