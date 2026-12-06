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

import cats.effect.IO
import cats.syntax.all.*
import org.http4s.client.websocket.WSFrame
import scodec.bits.ByteVector

/**
 * The graphql-transport-ws protocol reserves close code 4400 for a message that the server
 * cannot parse. This suite sends raw frames over a real socket and reads the close code.
 */
final class InvalidMessageSuite extends BaseSuite {

  val graphQLService: GraphQLService[IO] =
    TestService(TestMapping)

  // The close code of the last frame, if the server closed the socket.
  private def closeCodeOf(frames: List[WSFrame]): Option[Int] =
    frames.lastOption.collect { case WSFrame.Close(code, _) => code }

  private def closeCode(frames: WSFrame*): IO[Option[Int]] =
    rawWsFrames(1)(frames*).map(closeCodeOf)

  test("a text frame that is not JSON closes the socket with code 4400") {
    closeCode(WSFrame.Text("not json")).assertEquals(4400.some)
  }

  test("a binary frame closes the socket with code 4400") {
    closeCode(WSFrame.Binary(ByteVector(1, 2, 3))).assertEquals(4400.some)
  }
}
