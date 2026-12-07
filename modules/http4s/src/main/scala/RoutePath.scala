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

import org.http4s.Uri.Path

/**
 * Endpoint path from `RoutesConfig`. Can have more than one segment, such as `api/graphql`,
 * which the `Root / "..."` extractor of the DSL cannot match.
 */
private[http4s] final case class RoutePath(segments: Vector[String], endsWithSlash: Boolean) {

  /**
   * Encoded path, relative to the root.
   */
  val path: Path =
    Path(segments.map(Path.Segment(_)), absolute = false, endsWithSlash = endsWithSlash)

  /**
   * Matches decoded segments, so an encoded `/` (`%2F`) does not split a segment.
   */
  def unapply(requestPath: Path): Boolean =
    requestPath.endsWithSlash == endsWithSlash &&
      requestPath.segments.lengthCompare(segments.length) == 0 &&
      requestPath.segments.corresponds(segments)(_.decoded() == _)

  /**
   * Absolute path, such as `/api/graphql`. Used in span names.
   */
  override def toString: String =
    path.toAbsolute.renderString
}

private[http4s] object RoutePath {

  def apply(config: String): RoutePath = {
    val path = Path.unsafeFromString(config)
    RoutePath(path.segments.map(_.decoded()), path.endsWithSlash)
  }
}
