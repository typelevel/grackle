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
 * payload of a WebSocket `subscribe` message.
 *
 * @param query
 *   GraphQL document
 * @param operationName
 *   operation of the document to run
 * @param variables
 *   variable values of the operation
 * @param extensions
 *   protocol extension values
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
 * Client message of the GraphQL over WebSocket protocol.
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
   * Starts the communication. `payload` has the connection parameters.
   */
  final case class ConnectionInit(payload: Option[JsonObject] = None) extends FromClient

  /**
   * Asks for a `pong` message.
   */
  case object Ping extends FromClient

  /**
   * Reply to a `ping`, or a heartbeat.
   */
  case object Pong extends FromClient

  /**
   * Starts operation `payload` with id `id`.
   */
  final case class Subscribe(id: String, payload: GraphQLRequest) extends FromClient

  /**
   * Stops operation `id`.
   */
  final case class Complete(id: String) extends FromClient

  // `ping` and `pong` payloads are unused, but must be JSON objects if present.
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
 * Server message of the GraphQL over WebSocket protocol.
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
   * Accepts `connection_init`.
   */
  case object ConnectionAck extends FromServer

  /**
   * Reply to a client `ping`.
   */
  case object Pong extends FromServer

  /**
   * Result of operation `id`: data and field errors.
   */
  final case class Next(id: String, data: Json, errors: Chain[Problem]) extends FromServer

  /**
   * Operation `id` failed. No more messages follow for it.
   */
  final case class Error(id: String, errors: NonEmptyChain[Problem]) extends FromServer

  /**
   * Operation `id` ended. No more messages follow for it.
   */
  final case class Complete(id: String) extends FromServer

  private def message(msg: FromServer, fields: (String, Json)*): Json =
    Json.fromFields(("type" -> msg.`type`.asJson) +: fields)

  // `next` payloads are GraphQL responses.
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
