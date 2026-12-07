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

import cats.data.{Chain, NonEmptyChain}
import cats.syntax.all.*
import io.circe.{Decoder, DecodingFailure, Encoder, Json, JsonObject}
import io.circe.syntax.*

import grackle.Problem

/**
 * A GraphQL request, as the payload of a `subscribe` message.
 *
 * @param query
 *   the GraphQL document
 * @param operationName
 *   the operation of the document to run
 * @param variables
 *   the values of the variables of the operation
 * @param extensions
 *   the values of protocol extensions
 */
private[http4s] final case class GraphQLRequest(
    query: String,
    operationName: Option[String] = None,
    variables: Option[JsonObject] = None,
    extensions: Option[JsonObject] = None
)

private[http4s] object GraphQLRequest {

  implicit val decoder: Decoder[GraphQLRequest] =
    Decoder.instance { c =>
      for {
        query <- c.get[String]("query")
        operationName <- c.get[Option[String]]("operationName")
        variables <- c.get[Option[JsonObject]]("variables")
        extensions <- c.get[Option[JsonObject]]("extensions")
      } yield GraphQLRequest(query, operationName, variables, extensions)
    }
}

/**
 * A message from the client, in the GraphQL over WebSocket protocol.
 *
 * @see
 *   https://github.com/enisdenjo/graphql-ws/blob/master/PROTOCOL.md
 */
private[http4s] sealed trait FromClient {
  def `type`: String = this match {
    case FromClient.ConnectionInit(_) => "connection_init"
    case FromClient.Ping => "ping"
    case FromClient.Pong => "pong"
    case FromClient.Subscribe(_, _) => "subscribe"
    case FromClient.Complete(_) => "complete"
  }
}

private[http4s] object FromClient {

  /**
   * Starts the communication. `payload` carries the connection parameters of the client.
   */
  final case class ConnectionInit(payload: Option[JsonObject] = None) extends FromClient

  /**
   * Asks for a `pong` message.
   */
  case object Ping extends FromClient

  /**
   * The reply to a `ping` message, or a heartbeat.
   */
  case object Pong extends FromClient

  /**
   * Starts the GraphQL operation `payload` with the id `id`.
   */
  final case class Subscribe(id: String, payload: GraphQLRequest) extends FromClient

  /**
   * Stops the operation with the id `id`.
   */
  final case class Complete(id: String) extends FromClient

  // The protocol makes the payload of a `ping` and of a `pong` message an optional JSON object.
  // The server does not use it, but a payload of another type makes the message invalid.
  private def withoutPayload(message: FromClient): Decoder[FromClient] =
    Decoder.instance(_.get[Option[JsonObject]]("payload").as(message))

  implicit val decoder: Decoder[FromClient] =
    Decoder.instance { c =>
      c.get[String]("type").flatMap {
        case "connection_init" => c.get[Option[JsonObject]]("payload").map(ConnectionInit(_))
        case "ping" => withoutPayload(Ping)(c)
        case "pong" => withoutPayload(Pong)(c)
        case "subscribe" =>
          (c.get[String]("id"), c.get[GraphQLRequest]("payload")).mapN(Subscribe(_, _))
        case "complete" => c.get[String]("id").map(Complete(_))
        case other => DecodingFailure(s"Unexpected message type [$other]", c.history).asLeft
      }
    }
}

/**
 * A message from the server, in the GraphQL over WebSocket protocol.
 *
 * @see
 *   https://github.com/enisdenjo/graphql-ws/blob/master/PROTOCOL.md
 */
private[http4s] sealed trait FromServer {
  def `type`: String = this match {
    case FromServer.ConnectionAck => "connection_ack"
    case FromServer.Pong => "pong"
    case FromServer.Next(_, _, _) => "next"
    case FromServer.Error(_, _) => "error"
    case FromServer.Complete(_) => "complete"
  }
}

private[http4s] object FromServer {

  /**
   * Accepts the `connection_init` message of the client.
   */
  case object ConnectionAck extends FromServer

  /**
   * The reply to a `ping` message of the client.
   */
  case object Pong extends FromServer

  /**
   * A result of the operation with the id `id`: its data, and the errors of its fields.
   */
  final case class Next(id: String, data: Json, errors: Chain[Problem]) extends FromServer

  /**
   * The operation with the id `id` failed. No message for this operation follows.
   */
  final case class Error(id: String, errors: NonEmptyChain[Problem]) extends FromServer

  /**
   * The operation with the id `id` ended. No message for this operation follows.
   */
  final case class Complete(id: String) extends FromServer

  private def message(msg: FromServer, fields: (String, Json)*): Json =
    Json.fromFields(("type" -> msg.`type`.asJson) +: fields)

  // The payload of a `next` message is a GraphQL response.
  private def response(data: Json, errors: Chain[Problem]): Json =
    Json.fromFields(
      NonEmptyChain
        .fromChain(errors)
        .map(es => "errors" -> es.asJson)
        .toList :+ ("data" -> data)
    )

  implicit val encoder: Encoder[FromServer] =
    Encoder.instance {
      case m @ ConnectionAck => message(m)
      case m @ Pong => message(m)
      case m @ Next(id, data, errors) =>
        message(m, "id" -> id.asJson, "payload" -> response(data, errors))
      case m @ Error(id, errors) => message(m, "id" -> id.asJson, "payload" -> errors.asJson)
      case m @ Complete(id) => message(m, "id" -> id.asJson)
    }
}
