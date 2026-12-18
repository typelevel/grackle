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

package grackle

sealed trait DirectiveLocation
object DirectiveLocation {
  case object QUERY extends DirectiveLocation
  case object MUTATION extends DirectiveLocation
  case object SUBSCRIPTION extends DirectiveLocation
  case object FIELD extends DirectiveLocation
  case object FRAGMENT_DEFINITION extends DirectiveLocation
  case object FRAGMENT_SPREAD extends DirectiveLocation
  case object INLINE_FRAGMENT extends DirectiveLocation
  case object VARIABLE_DEFINITION extends DirectiveLocation

  case object SCHEMA extends DirectiveLocation
  case object SCALAR extends DirectiveLocation
  case object OBJECT extends DirectiveLocation
  case object FIELD_DEFINITION extends DirectiveLocation
  case object ARGUMENT_DEFINITION extends DirectiveLocation
  case object INTERFACE extends DirectiveLocation
  case object UNION extends DirectiveLocation
  case object ENUM extends DirectiveLocation
  case object ENUM_VALUE extends DirectiveLocation
  case object INPUT_OBJECT extends DirectiveLocation
  case object INPUT_FIELD_DEFINITION extends DirectiveLocation
}
