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

/**
 * The graphql-transport-ws protocol permits a `ping` message in both directions. The receiver
 * must reply with a `pong` as soon as possible. A `ping` can arrive at any time on an open
 * socket, so the reply does not depend on the connection state.
 */
final class ConnectionPingSuite extends ConnectionSuite {

  private val pong: List[Reply] = List(Reply.Send(FromServer.Pong))

  test("A Ping before ConnectionInit gets a Pong reply") {
    rawRepliesOf(1.second)(_.receive(ping)).assertEquals(pong)
  }

  test("A Ping with a payload gets a Pong reply without a payload") {
    rawRepliesOf(1.second)(_.receive(fromClient("""{"type":"ping","payload":{"seq":1}}""")))
      .assertEquals(pong)
  }

  test("A Pong from the client gets no reply") {
    rawRepliesOf(1.second)(_.receive(FromClient.Pong)).assertEquals(Nil)
  }
}
