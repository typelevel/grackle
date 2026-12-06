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
 * Everything the routes know about one request, or about one web socket.
 *
 * @param env
 *   the env added to the Grackle elaborators
 * @param attributes
 *   the attributes added to the OTEL span of every operation of the request
 */
final case class RequestContext(env: Env, attributes: Attributes = Attributes.empty)

object RequestContext {

  val empty: RequestContext =
    RequestContext(Env.empty, Attributes.empty)
}
