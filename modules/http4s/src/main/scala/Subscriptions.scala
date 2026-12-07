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

import cats.FlatMap
import cats.effect.{Concurrent, Deferred, Fiber, Ref}
import cats.effect.Resource.ExitCase
import cats.effect.implicits.*
import cats.effect.std.Supervisor
import cats.implicits.*
import fs2.{Pipe, Stream}
import io.circe.Json
import org.typelevel.log4cats.Logger

import grackle.Result

/**
 * Active operations of a connection.
 */
private[http4s] trait Subscriptions[F[_]] {

  /**
   * Adds an operation and starts its stream. Queries and mutations are one-element streams.
   *
   * @param id
   *   client-given id of the operation
   * @param events
   *   results of the operation
   * @param onEnd
   *   runs when the stream ends, fails or is cancelled, but not for a duplicate id. Must be
   *   idempotent, because cancellation can run it twice.
   * @return
   *   false if the id is already in use. The caller decides what that means.
   */
  def add(id: String, events: Stream[F, Result[Json]], onEnd: F[Unit]): F[Boolean]

  /**
   * Cancels and removes an operation, without a reply to the client.
   *
   * @param id
   *   client-given id of the operation
   */
  def remove(id: String): F[Unit]

  /**
   * Removes all operations.
   */
  def removeAll: F[Unit]

}

private[http4s] object Subscriptions {

  /**
   * One client operation.
   *
   * @param fiber
   *   stream fiber, set once the map entry exists. The stream waits for it, so that it cannot
   *   end before the entry that its finalizer removes.
   * @param errorSent
   *   true once an `error` message was sent
   * @param onEnd
   *   runs when the operation ends. Must be idempotent, because it can run twice.
   */
  private final class Subscription[F[_]: FlatMap](
      val fiber: Deferred[F, Fiber[F, Throwable, Unit]],
      val errorSent: Ref[F, Boolean],
      val onEnd: F[Unit]
  ) {
    val stop: F[Unit] = fiber.get.flatMap(_.cancel) >> onEnd
  }

  def apply[F[_]: Concurrent](
      supervisor: Supervisor[F],
      send: FromServer => F[Unit]
  )(implicit L: Logger[F]): F[Subscriptions[F]] =

    Ref[F].of(Map.empty[String, Subscription[F]]).map { subscriptions =>
      new Subscriptions[F]() {

        /**
         * Cancels without a terminal message.
         */
        private def stopOnly(id: String, s: Subscription[F]): F[Unit] =
          s.stop.handleErrorWith(t => L.warn(t)(s"could not remove operation $id"))

        /**
         * Cancels, then sends `complete`, unless an `error` was already sent.
         */
        private def stopAndComplete(id: String, s: Subscription[F]): F[Unit] =
          (s.stop *> s.errorSent.get.flatMap(err => send(FromServer.Complete(id)).unlessA(err)))
            .handleErrorWith(t => L.warn(t)(s"could not remove operation $id"))

        /**
         * Adds and starts an operation. Does nothing if the id is already in use.
         */
        private def insertAndStart(
            id: String,
            entry: Subscription[F],
            run: F[Unit]
        ): F[Boolean] =
          subscriptions.flatModify { m =>
            if (m.contains(id))
              (
                m,
                L.debug(s"duplicate operation id $id").as(false)
              )
            else
              (
                m.updated(id, entry),
                for {
                  _ <- L.debug(s"starting event stream $id")
                  fiber <- supervisor.supervise(run)
                  _ <- entry.fiber.complete(fiber)
                  _ <- L.debug(s"started event stream $id")
                } yield true
              )
          }

        // `error` is terminal, so the stream stops at the first one. Send, flag and removal are
        // uncancelable, because the client can reuse the id as soon as it gets the `error`.
        private def replySink(
            id: String,
            errorSent: Ref[F, Boolean],
            removeOwn: F[Boolean]
        ): Pipe[F, Result[Json], Unit] =
          _.map(mkFromServer(_, id)).takeThrough(_.isRight).evalMap {
            case Left(e) => (send(e) *> errorSent.set(true) *> removeOwn.void).uncancelable
            case Right(n) => send(n)
          }

        override def add(
            id: String,
            events: Stream[F, Result[Json]],
            onEnd: F[Unit]): F[Boolean] =
          (for {
            errorSent <- Ref[F].of(false)
            fiberD <- Deferred[F, Fiber[F, Throwable, Unit]]
            entry = new Subscription(fiberD, errorSent, onEnd)
            removeOwn = subscriptions.modify { m =>
              if (m.get(id).exists(_ eq entry)) (m.removed(id), true)
              else (m, false)
            }
            // Sends the terminal message, unless the entry is gone or `error` was sent.
            sendLast = (m: FromServer) =>
              for {
                own <- removeOwn
                err <- errorSent.get
                _ <- send(m).whenA(own && !err)
              } yield ()
            // Natural end sends `complete`, failure sends `error`. Cancellation sends nothing,
            // because the canceller decides. `guarantee` also covers cancellation before fs2
            // registers finalizers.
            subscription = (Stream.exec(fiberD.get.void) ++
              events.through(replySink(id, errorSent, removeOwn)))
              .onFinalizeCase {
                case ExitCase.Succeeded => sendLast(FromServer.Complete(id))
                case ExitCase.Errored(t) => sendLast(FromServer.Error(id, problemsOf(t)))
                case ExitCase.Canceled => removeOwn.void
              }
              .compile
              .drain
              .guarantee(onEnd)
            result <- insertAndStart(id, entry, subscription)
          } yield result).uncancelable

        // No `complete` back: the client can already reuse the id, and a late `complete`
        // would end the new operation.
        override def remove(id: String): F[Unit] =
          subscriptions.flatModifyFull { (poll, s) =>
            (s.removed(id), s.get(id).traverse_(sub => poll(stopOnly(id, sub))))
          }

        override def removeAll: F[Unit] =
          subscriptions.flatModifyFull { (poll, s) =>
            (
              Map.empty,
              poll(s.toList.parTraverse_ { case (id, sub) => stopAndComplete(id, sub) }))
          }

      }
    }
}
