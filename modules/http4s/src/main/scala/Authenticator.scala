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

import cats.Applicative
import cats.syntax.all.*
import org.http4s.headers.Authorization

/**
 * Turns the credentials of a client into an `Auth` result. One instance serves the whole
 * server.
 */
trait Authenticator[F[_]] {

  def authenticate(credentials: Credentials[F]): F[Auth]
}

object Authenticator {

  def apply[F[_]](f: Credentials[F] => F[Auth]): Authenticator[F] =
    f(_)

  /**
   * Authenticates all clients with empty context.
   */
  def open[F[_]: Applicative]: Authenticator[F] =
    apply(_ => (Auth.Authenticated(RequestContext.empty): Auth).pure[F])

  /**
   * Gives `f` the parsed `Authorization` value of the credentials. A value that does not parse
   * gives `Auth.Denied`, and `f` does not run.
   */
  def authorization[F[_]: Applicative](f: Option[Authorization] => F[Auth]): Authenticator[F] =
    apply { credentials =>
      credentials.authorization.traverse(Authorization.parse) match {
        case Right(auth) => f(auth)
        case Left(_) =>
          (Auth.Denied(s"${credentials.authorizationField} is malformed."): Auth).pure[F]
      }
    }
}
