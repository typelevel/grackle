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

import cats.data.{Chain, NonEmptyChain}
import cats.syntax.all.*
import io.circe.{Json, JsonObject}
import org.typelevel.otel4s.trace.Tracer

import grackle.{Problem, Result}
import grackle.Result.*

// Extract W3C trace context headers (traceparent, tracestate) from the GraphQL
// `extensions` object so otel4s can re-parent spans on the client.
package object http4s {

  implicit class TraceCarrierOps(private val extensions: Option[JsonObject]) extends AnyVal {

    private[http4s] def traceCarrier: Map[String, String] =
      extensions.fold(Map.empty[String, String]) {
        _.toMap.flatMap { case (k, v) => v.asString.filter(_.nonEmpty).map(k -> _) }
      }
  }

// Only join a remote context when the client sent one. Otherwise keep the current span context.
  private[http4s] def joinRemote[F[_], A](extensions: Option[JsonObject])(fa: F[A])(
      implicit T: Tracer[F]): F[A] = {
    val carrier = extensions.traceCarrier
    if (carrier.contains("traceparent")) T.joinOrRoot(carrier)(fa) else fa
  }

// The errors of an operation that failed with an exception.
  private[http4s] def problemsOf(error: Throwable): NonEmptyChain[Problem] =
    NonEmptyChain.one(Problem(s"Internal Error: ${error.getMessage}"))

// The message for a result of the operation `id`. A `Left` is an `error` message, which ends the
// operation.
  private[http4s] def mkFromServer(
      r: Result[Json],
      id: String): Either[FromServer, FromServer] =
    r match {
      case Success(json) => FromServer.Next(id, json, Chain.empty).asRight
      case Warning(ps, json) => FromServer.Next(id, json, ps.toChain).asRight
      case Failure(ps) => FromServer.Error(id, ps).asLeft
      case InternalError(err) => FromServer.Error(id, problemsOf(err)).asLeft
    }
}
