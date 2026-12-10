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

/**
 * Item on the reply queue of a connection. `CloseWith` and `End` are terminal: they end the
 * reply stream, which closes the socket.
 */
private[http4s] sealed trait Reply {
  import Reply.*

  /**
   * True if this reply ends the reply stream.
   */
  def isTerminal: Boolean = this match {
    case Send(_) => false
    case CloseWith(_) => true
    case End => true
  }

  /**
   * Log description: message type and operation id, without the payload.
   */
  def describe: String = this match {
    case Send(m @ FromServer.Next(id, _, _)) => s"${m.`type`}($id)"
    case Send(m @ FromServer.Error(id, _)) => s"${m.`type`}($id)"
    case Send(m @ FromServer.Complete(id)) => s"${m.`type`}($id)"
    case Send(m) => m.`type`
    case CloseWith(e) => s"close(${e.code})"
    case End => "end"
  }
}

private[http4s] object Reply {

  /**
   * GraphQL message for the client.
   */
  final case class Send(message: FromServer) extends Reply

  /**
   * Last reply: close frame with an error code.
   */
  final case class CloseWith(error: GraphQLWsError) extends Reply

  /**
   * Last reply, without a close frame.
   */
  case object End extends Reply
}
