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
 * An item on the reply queue of a connection. `CloseWith` and `End` are terminal: the reply
 * stream ends after either of them, which closes the socket and stops the keepalive stream.
 */
private[http4s] sealed trait Reply {
  import Reply.*

  /**
   * True for a reply that ends the reply stream.
   */
  def isTerminal: Boolean = this match {
    case Send(_) => false
    case CloseWith(_) => true
    case End => true
  }

  /**
   * A short description for logs: the message type and the operation id, without the payload.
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
   * A GraphQL message for the client.
   */
  final case class Send(message: FromServer) extends Reply

  /**
   * A close frame that carries an error code, and the last reply of the connection.
   */
  final case class CloseWith(error: GraphQLWSError) extends Reply

  /**
   * The last reply of the connection, without a close frame.
   */
  case object End extends Reply
}
