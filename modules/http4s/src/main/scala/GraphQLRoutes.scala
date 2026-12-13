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
import cats.effect.Async
import cats.syntax.all.*
import org.http4s.HttpRoutes
import org.http4s.server.websocket.WebSocketBuilder2
import org.typelevel.log4cats.Logger
import org.typelevel.otel4s.metrics.Meter
import org.typelevel.otel4s.trace.Tracer

import grackle.Mapping
import grackle.QueryCompiler.IntrospectionLevel
import grackle.ValidationFailure.Severity

/**
 * http4s routes of a Grackle mapping. Build one instance at server start.
 */
trait GraphQLRoutes[F[_]] {

  /**
   * GraphQL HTTP and WebSocket endpoints, plus GraphiQL Explorer.
   */
  def routes(wsBuilder: WebSocketBuilder2[F]): HttpRoutes[F]

  /**
   * GraphQL HTTP endpoint and GraphiQL Explorer, without WebSocket.
   */
  def httpRoutes: HttpRoutes[F]
}

object GraphQLRoutes {

  /**
   * Validates the mapping and builds its routes. Raises `ValidationException` in `F` on
   * failure.
   *
   * @param mapping
   *   mapping to serve
   * @param authenticator
   *   authenticates each client
   * @param config
   *   paths, policies and limits
   * @param severity
   *   lowest failure severity that fails validation
   */
  def apply[F[_]: Async: Logger: Tracer: Meter](
      mapping: Mapping[F],
      authenticator: Authenticator[F],
      config: RoutesConfig = RoutesConfig.Default,
      severity: Severity = Severity.Warning
  ): F[GraphQLRoutes[F]] =
    warnIfNoAnonymousAccess[F](config) *>
      GraphQLService[F](mapping, severity).map(fromService(_, authenticator, config))

  /**
   * Builds the routes without validation, for mappings that you validate yourself.
   */
  def unvalidated[F[_]: Async: Logger: Tracer: Meter](
      mapping: Mapping[F],
      authenticator: Authenticator[F],
      config: RoutesConfig = RoutesConfig.Default
  ): F[GraphQLRoutes[F]] =
    warnIfNoAnonymousAccess[F](config) *>
      GraphQLService.unvalidated[F](mapping).map(fromService(_, authenticator, config))

  private def warnIfNoAnonymousAccess[F[_]: Applicative](config: RoutesConfig)(
      implicit L: Logger[F]): F[Unit] =
    L.warn(
      "Anonymous clients are limited to introspection, but introspection is disabled. " +
        "Every anonymous request will be refused. Set RoutesConfig.anonymous to Deny or Allow, " +
        "or set RoutesConfig.introspection to Full."
    ).whenA(
      config.anonymous == AnonymousPolicy.IntrospectionOnly &&
        (config.introspection == IntrospectionLevel.Disabled ||
          config.introspection == IntrospectionLevel.TypenameOnly))

  private[http4s] def fromService[F[_]: Async: Logger: Tracer](
      service: GraphQLService[F],
      authenticator: Authenticator[F],
      config: RoutesConfig
  ): GraphQLRoutes[F] = {
    val build = Routes.forService(service, authenticator, config)
    new GraphQLRoutes[F] {

      def routes(wsBuilder: WebSocketBuilder2[F]): HttpRoutes[F] =
        build(wsBuilder.some)

      lazy val httpRoutes: HttpRoutes[F] =
        build(none)
    }
  }
}
