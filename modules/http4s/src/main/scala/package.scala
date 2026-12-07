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

package object http4s {

  // Joins the trace context (`traceparent`) that the client sent in `extensions`, so that spans
  // re-parent on the client. Without one, keeps the current span context.
  private[http4s] def joinRemote[F[_], A](extensions: Option[JsonObject])(fa: F[A])(
      implicit T: Tracer[F]): F[A] = {
    val carrier = extensions.fold(Map.empty[String, String]) {
      _.toMap.flatMap { case (k, v) => v.asString.filter(_.nonEmpty).map(k -> _) }
    }
    if (carrier.contains("traceparent")) T.joinOrRoot(carrier)(fa) else fa
  }

  // Errors of an operation that raised an exception.
  private[http4s] def problemsOf(error: Throwable): NonEmptyChain[Problem] =
    NonEmptyChain.one(Problem(s"Internal Error: ${error.getMessage}"))

  // Server message for a result of operation `id`. `Left` is an `error` message, which ends the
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
