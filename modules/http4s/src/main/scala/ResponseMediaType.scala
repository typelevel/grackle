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

import cats.data.NonEmptyList
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.{Charset, Headers, MediaType, QValue, Response, Status}
import org.http4s.circe.*
import org.http4s.headers.{`Content-Type`, Accept}

import grackle.Problem

/**
 * The media type that the server selected for a response, as described by the GraphQL over HTTP
 * specification.
 *
 * See https://github.com/graphql/graphql-over-http/blob/main/spec/GraphQLOverHTTP.md
 */
private[http4s] sealed trait ResponseMediaType {

  /**
   * The `Content-Type` header of a response with the given status.
   *
   * The specification asks for the GraphQL media type, except that a 2xx response to a legacy
   * client carries `application/json`.
   */
  def contentType(status: Status): `Content-Type` = {
    val mediaType =
      if (this == ResponseMediaType.LegacyJson && status.responseClass == Status.Successful)
        ResponseMediaType.Json
      else ResponseMediaType.GraphQLResponseJson
    `Content-Type`(mediaType, Charset.`UTF-8`)
  }

  /**
   * The status of a response that has both a `data` entry and an `errors` entry.
   *
   * The specification recommends status 294 together with the GraphQL media type, which gives
   * the status its meaning. A legacy client does not get that media type on a 2xx response, so
   * it gets status 200 instead.
   */
  def partialSuccessStatus: Status = this match {
    case ResponseMediaType.GraphQL => ResponseMediaType.PartialSuccess
    case ResponseMediaType.LegacyJson => Status.Ok
  }

  /**
   * A response with the given status and the given GraphQL response body.
   */
  def response[F[_]](status: Status, body: Json): Response[F] =
    Response[F](status).withEntity(body).withContentType(contentType(status))

  /**
   * A response that carries the given error messages and no data.
   */
  def errorResponse[F[_]](status: Status, messages: NonEmptyList[String]): Response[F] =
    response[F](status, Json.obj("errors" -> messages.toList.map(m => Problem(m)).asJson))

  /**
   * A response that carries one error message and no data.
   */
  def errorResponse[F[_]](status: Status, message: String): Response[F] =
    errorResponse[F](status, NonEmptyList.one(message))
}

private[http4s] object ResponseMediaType {

  /**
   * The client accepts `application/graphql-response+json`.
   */
  case object GraphQL extends ResponseMediaType

  /**
   * The client accepts `application/json` but not `application/graphql-response+json`. The
   * specification calls such a client a legacy client.
   */
  case object LegacyJson extends ResponseMediaType

  /**
   * The media type for a GraphQL response.
   */
  val GraphQLResponseJson: MediaType = MediaType.`application/graphql-response+json`

  /**
   * The media type for a GraphQL request body, and for a response to a legacy client.
   */
  val Json: MediaType = MediaType.application.json

  /**
   * Status code 294, when the response has both a `data` entry and an `errors` entry.
   */
  val PartialSuccess: Status =
    Status
      .fromInt(294)
      .getOrElse(throw new AssertionError("294 Partial Success is a valid status code"))

  /**
   * The highest q value that the `Accept` header gives to the media type. A media range that
   * includes the media type counts. The result is `None` when the client does not accept the
   * media type.
   */
  def priority(accept: Accept, mediaType: MediaType): Option[QValue] =
    accept
      .values
      .toList
      .filter(entry => entry.mediaRange.satisfiedBy(mediaType) && entry.qValue > QValue.Zero)
      .map(_.qValue)
      .maximumOption

  /**
   * Select the media type of a response from the `Accept` header of the request.
   *
   * A request without an `Accept` header comes from a legacy client.
   *
   * A result of `Left` carries an error message for a 406 response.
   */
  def negotiateOrError(headers: Headers): Either[String, ResponseMediaType] =
    headers.get[Accept] match {
      case None => LegacyJson.asRight
      case Some(accept) =>
        (priority(accept, GraphQLResponseJson), priority(accept, Json)) match {
          case (Some(graphQL), Some(json)) =>
            (if (json > graphQL) LegacyJson else GraphQL).asRight
          case (Some(_), None) => GraphQL.asRight
          case (None, Some(_)) => LegacyJson.asRight
          case (None, None) =>
            val accepted = Accept.headerInstance.value(accept)
            s"Unsupported 'Accept' header '$accepted'. Supported media types are '${GraphQLResponseJson.show}' and '${Json.show}'.".asLeft
        }
    }
}
