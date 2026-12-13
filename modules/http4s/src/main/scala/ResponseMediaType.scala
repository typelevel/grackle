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
 * Selected media type of a response, per the GraphQL over HTTP specification.
 *
 * See https://github.com/graphql/graphql-over-http/blob/main/spec/GraphQLOverHTTP.md
 */
private[http4s] sealed trait ResponseMediaType {

  /**
   * `Content-Type` for `status`: the GraphQL media type, except `application/json` for 2xx
   * responses to legacy clients.
   */
  def contentType(status: Status): `Content-Type` = {
    val mediaType =
      if (this == ResponseMediaType.LegacyJson && status.responseClass == Status.Successful)
        ResponseMediaType.Json
      else ResponseMediaType.GraphQLResponseJson
    `Content-Type`(mediaType, Charset.`UTF-8`)
  }

  /**
   * Status for responses with both `data` and `errors`: 294. Legacy clients get 200, because
   * they do not get the GraphQL media type that gives 294 its meaning.
   */
  def partialSuccessStatus: Status = this match {
    case ResponseMediaType.GraphQL => ResponseMediaType.PartialSuccess
    case ResponseMediaType.LegacyJson => Status.Ok
  }

  /**
   * Response with a GraphQL response `body`.
   */
  def response[F[_]](status: Status, body: Json): Response[F] =
    Response[F](status).withEntity(body).withContentType(contentType(status))

  /**
   * Response with error messages and no data.
   */
  def errorResponse[F[_]](status: Status, messages: NonEmptyList[String]): Response[F] =
    response[F](status, Json.obj("errors" -> messages.toList.map(m => Problem(m)).asJson))

  /**
   * Response with one error message and no data.
   */
  def errorResponse[F[_]](status: Status, message: String): Response[F] =
    errorResponse[F](status, NonEmptyList.one(message))
}

private[http4s] object ResponseMediaType {

  /**
   * Client accepts `application/graphql-response+json`.
   */
  case object GraphQL extends ResponseMediaType

  /**
   * Client prefers `application/json`, or sends no `Accept` header. The specification calls it
   * a legacy client.
   */
  case object LegacyJson extends ResponseMediaType

  /**
   * Media type of GraphQL responses.
   */
  val GraphQLResponseJson: MediaType = MediaType.`application/graphql-response+json`

  /**
   * Media type of request bodies, and of responses to legacy clients.
   */
  val Json: MediaType = MediaType.application.json

  /**
   * Status for responses with both `data` and `errors`.
   */
  val PartialSuccess: Status =
    Status
      .fromInt(294)
      .getOrElse(throw new AssertionError("294 Partial Success is a valid status code"))

  /**
   * Highest q value that `Accept` gives the media type, media ranges included. `None` if the
   * client does not accept it.
   */
  def priority(accept: Accept, mediaType: MediaType): Option[QValue] =
    accept
      .values
      .toList
      .filter(entry => entry.mediaRange.satisfiedBy(mediaType) && entry.qValue > QValue.Zero)
      .map(_.qValue)
      .maximumOption

  /**
   * Selects the response media type from `Accept`. No header means a legacy client. `Left` is
   * the error message for a 406 response.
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
