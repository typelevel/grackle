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

import org.typelevel.otel4s.Attributes

import grackle.Env

/**
 * Authentication result of one request.
 */
sealed trait Auth

object Auth {

  /**
   * Known user. The operation runs with `context`.
   */
  final case class Authenticated(context: RequestContext) extends Auth

  /**
   * No credentials. `RoutesConfig.anonymous` decides what happens.
   */
  case object Anonymous extends Auth

  /**
   * Rejected credentials. `message` goes to the client and to the WARN log, so it must not
   * contain credentials.
   */
  final case class Denied(message: String) extends Auth

  /**
   * `Authenticated` with `env` and span `attributes`.
   */
  def apply(env: Env, attributes: Attributes = Attributes.empty): Auth =
    Authenticated(RequestContext(env, attributes))

  /**
   * `None` (no usable credentials) gives `Anonymous`.
   */
  def fromOption(context: Option[RequestContext]): Auth =
    context.fold[Auth](Anonymous)(Authenticated(_))
}
