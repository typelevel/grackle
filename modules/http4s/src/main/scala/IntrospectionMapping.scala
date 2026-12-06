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

import cats.MonadThrow
import io.circe.{Json, JsonObject}

import grackle.{Mapping, Problem, Schema, TypeRef}
import grackle.QueryCompiler.{Elab, SelectElaborator}

/**
 * Read-only mapping for schema introspection. Routes uses it for anonymous clients under
 * `IntrospectionOnly` policy. Grackle answers introspection queries itself, so the type
 * mappings are empty on purpose.
 */
private[http4s] object IntrospectionMapping {

  def apply[F[_]: MonadThrow](loadedSchema: Schema): Mapping[F] =
    new Mapping[F] {
      val M: MonadThrow[F] = MonadThrow[F]
      val schema: Schema = loadedSchema

      private val rootTypes: List[TypeRef] =
        (List(schema.queryType) ++ schema.mutationType ++ schema.subscriptionType).map(t =>
          schema.ref(t.name))

      val typeMappings: TypeMappings =
        TypeMappings.unchecked(rootTypes.map(ObjectMapping(_, Nil))*)

      override val selectElaborator: SelectElaborator =
        SelectElaborator {
          case (tpe, field, _) if rootTypes.contains(tpe) =>
            Elab.failure(
              Problem(
                s"Field '$field' requires authentication.",
                extensions = Some(JsonObject("code" -> Json.fromString("UNAUTHENTICATED")))
              )
            )
        }
    }
}
