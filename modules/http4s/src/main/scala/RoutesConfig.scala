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

import grackle.QueryCompiler.IntrospectionLevel

/**
 * What the routes do with a client that sends no credentials.
 */
sealed trait AnonymousPolicy

object AnonymousPolicy {

  /**
   * The client can read the schema and nothing else. This is the default.
   */
  case object IntrospectionOnly extends AnonymousPolicy

  /**
   * The client gets the full service with an empty context.
   */
  case object Allow extends AnonymousPolicy

  /**
   * The client gets status 403, or close code 4403.
   */
  case object Deny extends AnonymousPolicy
}

/**
 * The paths, policies and limits of one set of routes. By default, the GraphQL endpoint, the
 * web socket endpoint and GraphiQL use `graphql`.
 *
 * @param graphQLPath
 *   the path of the GraphQL endpoint
 * @param wsPath
 *   the path of the web socket endpoint. With `None`, it is `graphQLPath`.
 * @param graphiqlPath
 *   the path of GraphiQL. With `None`, it is `graphQLPath`.
 * @param keepAlive
 *   interval between `ping` frames on web sockets
 * @param introspection
 *   which introspection queries the service allows: `Full`, `TypenameOnly` or `Disabled`
 * @param slowQueryAfter
 *   queries that take this long or longer get their full document in the trace
 */
final case class RoutesConfig(
    graphQLPath: String = "graphql",
    wsPath: Option[String] = None,
    graphiqlPath: Option[String] = None,
    keepAlive: FiniteDuration = RoutesConfig.DefaultKeepAlive,
    anonymous: AnonymousPolicy = AnonymousPolicy.IntrospectionOnly,
    introspection: IntrospectionLevel = IntrospectionLevel.Full,
    slowQueryAfter: Option[FiniteDuration] = Some(RoutesConfig.DefaultSlowQueryAfter)
)

object RoutesConfig {

  /**
   * The default for `keepAlive`: 12 seconds.
   */
  val DefaultKeepAlive: FiniteDuration = 12.seconds

  /**
   * The default for `slowQueryAfter`: two seconds.
   */
  val DefaultSlowQueryAfter: FiniteDuration = 2.seconds

  /**
   * The GraphQL endpoint, the web socket endpoint and GraphiQL, all at `graphql`.
   */
  val Default: RoutesConfig = RoutesConfig()
}
