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
private[http4s] enum GraphQLWSError(val code: Int, val reason: String):
  case InvalidMessage(message: String)
      extends GraphQLWSError(4400, s"Invalid message received: $message")
  case Unauthorized(request: String)
      extends GraphQLWSError(
        4401,
        s"Unauthorized. Request '$request' received on un-initialized connection.")
  case Forbidden(msg: String) extends GraphQLWSError(4403, s"Forbidden: $msg")
  case InitializationTimeout extends GraphQLWSError(4408, "Connection initialization timeout")
  case SubscriberAlreadyExists(id: String)
      extends GraphQLWSError(4409, s"Subscriber with id '$id' already exists")
  case TooManyInitializationRequests
      extends GraphQLWSError(4429, "Too many initialization requests")
