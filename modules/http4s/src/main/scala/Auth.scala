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
 * The outcome of authentication for one request.
 */
sealed trait Auth

object Auth {

  /**
   * The client is a known user. The routes run the operation with this context.
   */
  final case class Authenticated(context: RequestContext) extends Auth

  /**
   * The client sent no credentials. `RoutesConfig.anonymous` decides what happens.
   */
  case object Anonymous extends Auth

  /**
   * The client sent credentials that will be rejected. The routes send `message` to the client
   * and log it at WARN, so it must not contain credentials.
   */
  final case class Denied(message: String) extends Auth

  /**
   * An authenticated result with the given env and span attributes.
   */
  def apply(env: Env, attributes: Attributes = Attributes.empty): Auth =
    Authenticated(RequestContext(env, attributes))

  /**
   * `None` means that the client sent no usable credentials, which is `Anonymous`.
   */
  def fromOption(context: Option[RequestContext]): Auth =
    context.fold[Auth](Anonymous)(Authenticated(_))
}
