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

import cats.implicits.*
import munit.FunSuite
import org.http4s.{Charset, Headers, Status}
import org.http4s.MediaType.{`application/graphql-response+json`, application}
import org.http4s.headers.Accept

// Tests `ResponseMediaType.negotiate` and the media type of a response without an HTTP server.
class NegotiateSuite extends FunSuite {

  private val GraphQLJson = `application/graphql-response+json`.show
  private val LegacyJson = application.json.show

  private def negotiate(accept: String*): Either[String, ResponseMediaType] =
    ResponseMediaType.negotiateOrError(Headers(accept.flatMap(a => Accept.parse(a).toSeq)))

  private def message(accept: String*)(implicit loc: munit.Location): String =
    negotiate(accept*)
      .swap
      .getOrElse(fail(s"Expected no acceptable media type for ${accept.toList}"))

  // --- the server selects a media type ----------------------------------------

  test("an absent Accept header gives the legacy media type") {
    assertEquals(negotiate(), ResponseMediaType.LegacyJson.asRight)
  }

  test("a wildcard gives the GraphQL media type") {
    assertEquals(negotiate("*/*"), ResponseMediaType.GraphQL.asRight)
  }

  test("an equal q value gives the GraphQL media type") {
    assertEquals(negotiate(s"$LegacyJson, $GraphQLJson"), ResponseMediaType.GraphQL.asRight)
  }

  test("the higher q value wins") {
    assertEquals(
      negotiate(s"$GraphQLJson;q=0.899, $LegacyJson;q=0.9"),
      ResponseMediaType.LegacyJson.asRight)
  }

  test("a q value of 0 removes one media type") {
    assertEquals(
      negotiate(s"$GraphQLJson;q=0, $LegacyJson"),
      ResponseMediaType.LegacyJson.asRight)
  }

  test("two Accept headers combine") {
    assertEquals(negotiate("text/html", LegacyJson), ResponseMediaType.LegacyJson.asRight)
  }

  // --- no acceptable media type -----------------------------------------------

  test("a q value of 0 for every supported media type has no result") {
    assert(negotiate(s"$GraphQLJson;q=0, $LegacyJson;q=0").isLeft)
  }

  test("the message keeps the subtype of the rejected media type") {
    assertEquals(
      message("text/html"),
      s"Unsupported 'Accept' header 'text/html'. Supported media types are '$GraphQLJson' and '$LegacyJson'."
    )
  }

  // --- the media type of a response -------------------------------------------

  test("the GraphQL media type applies to a 200 response") {
    assertEquals(ResponseMediaType.GraphQL.contentType(Status.Ok).mediaType.show, GraphQLJson)
  }

  test("a legacy client gets the legacy media type on a 200 response") {
    assertEquals(ResponseMediaType.LegacyJson.contentType(Status.Ok).mediaType.show, LegacyJson)
  }

  test("a legacy client gets the GraphQL media type on a 400 response") {
    assertEquals(
      ResponseMediaType.LegacyJson.contentType(Status.BadRequest).mediaType.show,
      GraphQLJson)
  }

  test("the response declares the utf-8 charset") {
    assertEquals(ResponseMediaType.GraphQL.contentType(Status.Ok).charset, Charset.`UTF-8`.some)
  }

  test("only the GraphQL media type carries status 294") {
    assertEquals(
      ResponseMediaType.GraphQL.partialSuccessStatus,
      ResponseMediaType.PartialSuccess)
    assertEquals(ResponseMediaType.LegacyJson.partialSuccessStatus, Status.Ok)
  }
}
