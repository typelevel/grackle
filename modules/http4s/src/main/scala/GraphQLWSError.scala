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
 * The close codes of the GraphQL over WebSocket protocol.
 */
private[http4s] sealed trait GraphQLWSError {
  def code: Int
  def reason: String
}

private[http4s] object GraphQLWSError {
  final case class InvalidMessage(message: String) extends GraphQLWSError {
    def code: Int = 4400
    def reason: String = s"Invalid message received: $message"
  }
  final case class Unauthorized(request: String) extends GraphQLWSError {
    def code: Int = 4401
    def reason: String =
      s"Unauthorized. Request '$request' received on un-initialized connection."
  }
  final case class Forbidden(msg: String) extends GraphQLWSError {
    def code: Int = 4403
    def reason: String = s"Forbidden: $msg"
  }
  case object InitializationTimeout extends GraphQLWSError {
    def code: Int = 4408
    def reason: String = "Connection initialization timeout"
  }
  final case class SubscriberAlreadyExists(id: String) extends GraphQLWSError {
    def code: Int = 4409
    def reason: String = s"Subscriber with id '$id' already exists"
  }
  case object TooManyInitializationRequests extends GraphQLWSError {
    def code: Int = 4429
    def reason: String = "Too many initialization requests"
  }
}
