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

import io.circe.JsonObject
import org.http4s.{Header, Request}
import org.http4s.headers.Authorization

/**
 * Credentials of a client, from an HTTP request or a web socket payload.
 *
 * @param source
 *   the transport name, for log messages
 * @param authorizationField
 *   the `Authorization` field name, for messages to the client
 */
sealed trait Credentials[F[_]] {
  import Credentials.*

  private[http4s] def source: String

  private[http4s] def authorizationField: String

  /**
   * The raw `Authorization` value, or `None` if the client sent none. The value is not parsed.
   */
  def authorization: Option[String] =
    this match {
      case Http(request) => request.headers.get(Header[Authorization].name).map(_.head.value)
      case WebSocket(payload) => payload.flatMap(_("Authorization")).flatMap(_.asString)
    }
}

object Credentials {

  /**
   * An HTTP request of a query or a mutation. Read headers or cookies, not the body. The routes
   * read the body after authentication.
   */
  final case class Http[F[_]](request: Request[F]) extends Credentials[F] {
    private[http4s] def source: String = "HTTP request"
    private[http4s] def authorizationField: String = "Authorization header"
  }

  /**
   * The payload of the `connection_init` message of a web socket, or `None` if it has none.
   */
  final case class WebSocket[F[_]](payload: Option[JsonObject]) extends Credentials[F] {
    private[http4s] def source: String = "connection_init"
    private[http4s] def authorizationField: String = "Authorization property"
  }
}
