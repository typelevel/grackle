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

import scala.concurrent.duration.*

import cats.{Applicative, Functor, Monad, MonadThrow}
import cats.data.NonEmptyChain
import cats.effect.{Poll, Ref, Resource, Temporal}
import cats.effect.std.{Queue, Supervisor}
import cats.syntax.all.*
import io.circe.JsonObject
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.syntax.*
import org.typelevel.otel4s.trace.{SpanKind, Tracer}

import grackle.{Operation, Problem}
import grackle.Result.*

/**
 * WebSocket connection that processes client messages.
 */
private[http4s] sealed trait Connection[F[_]] {

  /**
   * Processes a client message. Can change state and send replies.
   *
   * @param m
   *   message from the client
   */
  def receive(m: FromClient): F[Unit]

  /**
   * Closes the connection.
   */
  def close: F[Unit]

  /**
   * Closes the connection with a protocol error. The close frame sends it to the client.
   */
  def closeWith(reason: GraphQLWsError): F[Unit]

}

private[http4s] object Connection {

  /**
   * State machine of a connection. Normal path: `PendingInit`, `Initializing`, `Connected`,
   * `Closed`.
   */
  private sealed trait ConnectionState[F[_]] {

    /**
     * Keeps this state and runs `action`, which cannot close the connection.
     */
    def staying(action: F[Unit])(implicit F: Functor[F]): Transition[F] =
      (this, action.as(none[GraphQLWsError]))
  }

  private object ConnectionState {

    /**
     * Initial state. Waits for `connection_init`, which can carry credentials.
     */
    final case class PendingInit[F[_]]() extends ConnectionState[F]

    /**
     * `connection_init` arrived, and the service lookup for its credentials is in progress.
     */
    final case class Initializing[F[_]]() extends ConnectionState[F]

    /**
     * Initialized. Lasts until either side closes the connection.
     */
    final case class Connected[F[_]](
        service: GraphQLService[F],
        context: RequestContext,
        subscriptions: Subscriptions[F]
    ) extends ConnectionState[F]

    /**
     * Final state. Ignores all events, because the client can still have messages in flight.
     */
    final case class Closed[F[_]]() extends ConnectionState[F]
  }

  /**
   * Input of the state machine.
   */
  private sealed trait Event[F[_]]

  private object Event {

    /**
     * `connection_init` message. The protocol allows one per connection.
     */
    final case class InitRequested[F[_]](connectionProps: Option[JsonObject]) extends Event[F]

    /**
     * Authorization succeeded. `connected` is the next state.
     */
    final case class Initialized[F[_]](connected: ConnectionState.Connected[F]) extends Event[F]

    /**
     * `subscribe` message: starts an operation with a client-given id.
     */
    final case class Start[F[_]](id: String, request: GraphQLRequest) extends Event[F]

    /**
     * `complete` message: stops the operation with this id.
     */
    final case class Stop[F[_]](id: String) extends Event[F]

    /**
     * Closes the connection. Nothing more goes on the reply queue.
     */
    final case class Close[F[_]](reason: Option[GraphQLWsError]) extends Event[F]

    /**
     * Wait time for `connection_init` expired. Only matters in `PendingInit`.
     */
    final case class InitTimedOut[F[_]]() extends Event[F]
  }

  /**
   * Next state, and the action to run. The action returns the error that must close the
   * connection, if any.
   */
  private type Transition[F[_]] = (ConnectionState[F], F[Option[GraphQLWsError]])

  /**
   * Transition to `Closed`: runs `cleanup`, then sends the last reply, which closes the socket.
   */
  private def closing[F[_]: Applicative](send: Reply => F[Unit], cleanup: F[Unit])(
      reason: Option[GraphQLWsError]
  ): Transition[F] =
    (
      ConnectionState.Closed(),
      (cleanup *> send(reason.fold[Reply](Reply.End)(Reply.CloseWith(_))))
        .as(none[GraphQLWsError])
    )

  private def handlePendingInit[F[_]](
      send: Reply => F[Unit],
      authorize: Option[JsonObject] => F[Option[GraphQLWsError]],
      event: Event[F]
  )(implicit F: Monad[F]): Transition[F] = {

    def close(reason: Option[GraphQLWsError]): Transition[F] =
      closing(send, F.unit)(reason)

    event match {

      // `>>` defers the lookup: `flatModifyFull` can recompute this transition, and the lookup
      // re-enters the state machine.
      case Event.InitRequested(connectionProps) =>
        (ConnectionState.Initializing(), F.unit >> authorize(connectionProps))

      // No lookup has started yet, so this cannot happen. Close to be safe.
      case Event.Initialized(_) =>
        close(GraphQLWsError.TooManyInitializationRequests.some)

      case Event.Start(id, _) =>
        close(GraphQLWsError.Unauthorized(s"start($id)").some)

      case Event.Stop(id) =>
        close(GraphQLWsError.Unauthorized(s"stop($id)").some)

      case Event.InitTimedOut() =>
        close(GraphQLWsError.InitializationTimeout.some)

      case Event.Close(reason) =>
        close(reason)

    }
  }

  /**
   * Transitions from `Initializing`.
   */
  private def handleInitializing[F[_]](
      send: Reply => F[Unit],
      state: ConnectionState.Initializing[F],
      event: Event[F]
  )(implicit F: Applicative[F]): Transition[F] = {

    def close(reason: Option[GraphQLWsError]): Transition[F] =
      closing(send, F.unit)(reason)

    event match {

      case Event.Initialized(connected) =>
        (connected, send(Reply.Send(FromServer.ConnectionAck)).as(none[GraphQLWsError]))

      // Second `connection_init` during the first lookup.
      case Event.InitRequested(_) =>
        close(GraphQLWsError.TooManyInitializationRequests.some)

      case Event.Start(id, _) =>
        close(GraphQLWsError.Unauthorized(s"start($id)").some)

      case Event.Stop(id) =>
        close(GraphQLWsError.Unauthorized(s"stop($id)").some)

      case Event.InitTimedOut() =>
        state.staying(F.unit)

      case Event.Close(reason) =>
        close(reason)

    }
  }

  /**
   * Transitions from `Connected`.
   */
  private def handleConnected[F[_]: Tracer](
      send: Reply => F[Unit],
      poll: Poll[F],
      config: RoutesConfig,
      state: ConnectionState.Connected[F],
      event: Event[F]
  )(implicit F: MonadThrow[F]): Transition[F] = {

    // Stops all operations first. A `def`, so that only branches that close build the cleanup,
    // because `flatModifyFull` can recompute this transition.
    def close(reason: Option[GraphQLWsError]): Transition[F] =
      closing(send, state.subscriptions.removeAll)(reason)

    event match {

      // Second `connection_init`. A second `Initialized` cannot happen.
      case Event.InitRequested(_) | Event.Initialized(_) =>
        close(GraphQLWsError.TooManyInitializationRequests.some)

      case Event.Start(id, request) =>
        (state, startOperation(send, config, state, id, request))

      case Event.Stop(id) =>
        state.staying(poll(state.subscriptions.remove(id)))

      case Event.Close(reason) =>
        close(reason)

      case Event.InitTimedOut() =>
        state.staying(F.unit)

    }
  }

  /**
   * Transitions from `Closed`. Ignores all events.
   */
  private def handleClosed[F[_]: Logger](
      state: ConnectionState.Closed[F],
      event: Event[F]
  )(implicit F: Applicative[F]): Transition[F] = {

    def ignore(m: => String): Transition[F] =
      state.staying(debug"Ignoring $m because the connection closed.")

    event match {

      case Event.InitRequested(_) => ignore("connection_init")
      case Event.Initialized(_) => ignore("connection_init result")
      case Event.Start(id, _) => ignore(s"subscribe($id)")
      case Event.Stop(id) => ignore(s"complete($id)")
      case Event.InitTimedOut() => ignore("connection_init timeout")

      // Silent, because double closes are normal: both sides can close.
      case Event.Close(_) => state.staying(F.unit)

    }
  }

  /**
   * Starts an operation. All operations run as streams in the subscription map, so that they do
   * not block the receive loop, and `complete` can cancel them.
   *
   * @return
   *   error that must close the connection, if any: 4409 for an id already in use
   */
  private def startOperation[F[_]](
      send: Reply => F[Unit],
      config: RoutesConfig,
      state: ConnectionState.Connected[F],
      id: String,
      request: GraphQLRequest
  )(implicit F: MonadThrow[F], T: Tracer[F]): F[Option[GraphQLWsError]] =
    // `>>` keeps the expensive compile out of the `flatModifyFull` retry loop.
    F.unit >> {
      val service = state.service
      val document = request.query
      val name = request.operationName
      val ctx = state.context

      // The root span ends with the operation, so it covers a whole subscription.
      def add(trace: OperationTrace[F], op: Operation): F[Option[GraphQLWsError]] =
        state
          .subscriptions
          .add(id, service.events(trace, op, config.slowQueryAfter), trace.end)
          .flatMap { added =>
            if (added) none[GraphQLWsError].pure[F]
            else
              trace
                .endWithError(
                  OperationTrace.OperationIdInUse,
                  s"Operation id $id is already in use.")
                .as(GraphQLWsError.SubscriberAlreadyExists(id).some)
          }

      // Compile failures end the operation with an `error` message.
      def fail(trace: OperationTrace[F], problems: NonEmptyChain[Problem]) =
        (send(Reply.Send(FromServer.Error(id, problems))) >> trace.end).as(none[GraphQLWsError])

      def run(trace: OperationTrace[F]): F[Option[GraphQLWsError]] =
        service
          .parse(trace, request.variables, config.introspection)
          .flatMap {
            case Success(op) => add(trace, op)
            case Warning(_, op) => add(trace, op) // Warnings on start are lost
            case Failure(ps) => fail(trace, ps)
            case InternalError(err) => fail(trace, problemsOf(err))
          }
          .onError { case _ => trace.end }

      // No HTTP server span encloses this operation, so its root span is the server span.
      val action: F[Option[GraphQLWsError]] =
        service.startRequest(ctx, document, name, id.some, SpanKind.Server).flatMap(run)

      // Re-parents server spans on the remote context in `extensions`, if any.
      joinRemote(request.extensions)(action)
    }

  /**
   * Wait time for `connection_init`. Expiry closes the connection with code 4408.
   */
  val ConnectionInitWaitTimeout: FiniteDuration = 10.seconds

  def apply[F[_]: Temporal: Logger](
      resolver: AuthResolver[F],
      replyQueue: Queue[F, Reply]
  )(implicit T: Tracer[F]): Resource[F, Connection[F]] =
    Supervisor[F].flatMap(supervisor =>
      Resource.make(build(resolver, replyQueue, supervisor))(_.close))

  private def build[F[_]: Logger](
      resolver: AuthResolver[F],
      replyQueue: Queue[F, Reply],
      supervisor: Supervisor[F]
  )(implicit F: Temporal[F], T: Tracer[F]): F[Connection[F]] = {

    // Only path for replies to the client.
    val reply: Reply => F[Unit] = m =>
      replyQueue.offer(m) *> debug"Reply ${m.describe} enqueued"

    Ref.of[F, ConnectionState[F]](ConnectionState.PendingInit()).flatMap { stateRef =>
      /*
       * Applies an event and runs its action. Errors from the action close the connection.
       * State change and action are one uncancelable step. `poll` unmasks the actions that can
       * block: authorization, and cancellation of an operation.
       */
      def handle(event: Event[F]): F[Unit] =
        stateRef
          .flatModifyFull { (poll, state) =>
            state match {
              case ConnectionState.PendingInit() =>
                handlePendingInit(reply, cp => poll(authorize(cp)), event)
              case s @ ConnectionState.Initializing() => handleInitializing(reply, s, event)
              case s @ ConnectionState.Connected(_, _, _) =>
                handleConnected(reply, poll, resolver.config, s, event)
              case s @ ConnectionState.Closed() => handleClosed(s, event)
            }
          }
          .flatMap(_.traverse_(err => handle(Event.Close(err.some))))

      /*
       * Authorizes `connection_init`. A separate action, because state transitions cannot run
       * effects. Success fires `Initialized`.
       *
       * @param connectionProps
       *   `connection_init` payload, which the authenticator reads
       * @return
       *   error that must close the connection, if any
       */
      def authorize(connectionProps: Option[JsonObject]): F[Option[GraphQLWsError]] =
        T.span("connection.init").surround {
          resolver.resolve(Credentials.WebSocket(connectionProps)).flatMap {

            // Authorized: move to `Connected`.
            case Right((svc, ctx)) =>
              T.withCurrentSpanOrNoop {
                _.addAttributes(ctx.attributes) >>
                  Subscriptions(supervisor, msg => reply(Reply.Send(msg)))
                    .flatMap(s =>
                      handle(Event.Initialized(ConnectionState.Connected(svc, ctx, s))))
                    .as(none[GraphQLWsError])
              }

            // Refused. The protocol reserves 4403 for this.
            case Left(message) =>
              (GraphQLWsError.Forbidden(message): GraphQLWsError).some.pure[F]
          }
        }

      // Closes the connection if `connection_init` does not arrive in time.
      val initTimer: F[Unit] =
        F.sleep(ConnectionInitWaitTimeout) *> handle(Event.InitTimedOut())

      supervisor.supervise(initTimer).map { initTimerF =>
        new Connection[F] {

          override def receive(m: FromClient): F[Unit] =
            Logger[F].debug(s"received ${m.`type`}") *> {
              m match {
                case FromClient.ConnectionInit(m) =>
                  initTimerF.cancel *> handle(Event.InitRequested(m))
                case FromClient.Subscribe(id, request) => handle(Event.Start(id, request))
                case FromClient.Complete(id) => handle(Event.Stop(id))
                case FromClient.Ping => reply(Reply.Send(FromServer.Pong))
                case FromClient.Pong => debug"Received Pong from client"
              }
            }

          override def close: F[Unit] =
            handle(Event.Close(none))

          override def closeWith(reason: GraphQLWsError): F[Unit] =
            handle(Event.Close(reason.some))
        }
      }
    }
  }
}
