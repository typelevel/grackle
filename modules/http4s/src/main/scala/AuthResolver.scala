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

import cats.effect.Temporal
import cats.syntax.all.*
import org.typelevel.log4cats.Logger

/**
 * Maps an authentication result to the service and context of an operation. HTTP and WebSocket
 * routes share one instance, to build the introspection service only once.
 */
private[http4s] class AuthResolver[F[_]: Temporal: Logger](
    service: GraphQLService[F],
    authenticator: Authenticator[F],
    val config: RoutesConfig
) {

  /**
   * Service for `AnonymousPolicy.IntrospectionOnly` clients. Shares the metrics of `service`.
   */
  private lazy val introspectionService: GraphQLService[F] =
    service.withMapping(IntrospectionMapping[F](service.mapping.schema))

  /**
   * Message for refusals without their own message.
   */
  private val AccessDenied = "Access denied."

  /**
   * @return
   *   `Right` with service and context, or `Left` with the refusal message.
   */
  def resolve(
      credentials: Credentials[F]): F[Either[String, (GraphQLService[F], RequestContext)]] =
    authenticator
      .authenticate(credentials)
      .flatTap {
        case Auth.Denied(message) => logDenial(credentials.source, message)
        case _ => ().pure[F]
      }
      .map {

        case Auth.Authenticated(ctx) =>
          (service, ctx).asRight

        case Auth.Anonymous =>
          config.anonymous match {
            case AnonymousPolicy.IntrospectionOnly =>
              (introspectionService, RequestContext.empty).asRight
            case AnonymousPolicy.Allow => (service, RequestContext.empty).asRight
            case AnonymousPolicy.Deny => AccessDenied.asLeft
          }

        case Auth.Denied(message) =>
          message.asLeft
      }

  // Never logs credentials. Truncates the reason.
  private def logDenial(source: String, message: String): F[Unit] = {
    val max = 256
    val reason = if (message.length > max) message.take(max) + "..." else message
    Logger[F].warn(s"Authentication denied ($source): $reason")
  }
}
