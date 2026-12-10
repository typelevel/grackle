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
 * Handling of clients without credentials.
 */
sealed trait AnonymousPolicy

object AnonymousPolicy {

  /**
   * Client can only read the schema. Default.
   */
  case object IntrospectionOnly extends AnonymousPolicy

  /**
   * Client gets the full service with an empty context.
   */
  case object Allow extends AnonymousPolicy

  /**
   * Client gets status 403, or close code 4403.
   */
  case object Deny extends AnonymousPolicy
}

/**
 * Paths, policies and limits of the routes. By default, all endpoints are at `graphql`.
 *
 * @param graphQLPath
 *   path of the GraphQL endpoint
 * @param wsPath
 *   path of the WebSocket endpoint. With `None`, it is `graphQLPath`.
 * @param graphiQLPath
 *   path of GraphiQL. With `None`, it is `graphQLPath`.
 * @param keepAlive
 *   interval between WebSocket `ping` frames
 * @param anonymous
 *   handling of clients without credentials
 * @param introspection
 *   allowed introspection queries: `Full`, `TypenameOnly` or `Disabled`
 * @param slowQueryAfter
 *   queries this slow or slower get their full document in the trace. `None` disables this.
 */
final case class RoutesConfig(
    graphQLPath: String = "graphql",
    wsPath: Option[String] = None,
    graphiQLPath: Option[String] = None,
    keepAlive: FiniteDuration = RoutesConfig.DefaultKeepAlive,
    anonymous: AnonymousPolicy = AnonymousPolicy.IntrospectionOnly,
    introspection: IntrospectionLevel = IntrospectionLevel.Full,
    slowQueryAfter: Option[FiniteDuration] = Some(RoutesConfig.DefaultSlowQueryAfter)
)

object RoutesConfig {

  /**
   * Default `keepAlive`: 12 seconds.
   */
  val DefaultKeepAlive: FiniteDuration = 12.seconds

  /**
   * Default `slowQueryAfter`: 2 seconds.
   */
  val DefaultSlowQueryAfter: FiniteDuration = 2.seconds

  /**
   * All endpoints at `graphql`.
   */
  val Default: RoutesConfig = RoutesConfig()
}
