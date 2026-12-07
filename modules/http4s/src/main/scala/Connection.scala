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
 * A web-socket connection that receives messages from a client and processes them.
 */
private[http4s] sealed trait Connection[F[_]] {

  /**
   * Accept a message from the client and process it, possibly changing state and sending
   * messages in return.
   * @param m
   *   client provided message
   */
  def receive(m: FromClient): F[Unit]

  /**
   * Close the connection, never to be heard from again.
   */
  def close: F[Unit]

  /**
   * Close the connection with a protocol error, never to be heard from again. The client
   * receives the code and the reason of the error in the close frame.
   */
  def closeWith(reason: GraphQLWSError): F[Unit]

}

private[http4s] object Connection {

  /**
   * Connection is a state machine that (typically) transitions from states `PendingInit` to
   * `Initializing` to `Connected` to `Closed` as it receives messages from the client.
   */
  private sealed trait ConnectionState[F[_]] {

    /**
     * A transition that keeps this state and runs `action`. The action cannot close the
     * connection.
     */
    def staying(action: F[Unit])(implicit F: Functor[F]): Transition[F] =
      (this, action.as(none[GraphQLWSError]))
  }

  private object ConnectionState {

    /**
     * Initial state. It waits for the `connection_init` message, which can carry credentials.
     */
    final case class PendingInit[F[_]]() extends ConnectionState[F]

    /**
     * The `connection_init` message arrived and the service lookup for its credentials is in
     * flight.
     */
    final case class Initializing[F[_]]() extends ConnectionState[F]

    /**
     * Post-initialization state. It lasts until the client or the server closes the connection.
     */
    final case class Connected[F[_]](
        service: GraphQLService[F],
        context: RequestContext,
        subscriptions: Subscriptions[F]
    ) extends ConnectionState[F]

    /**
     * Final state. The connection put its last reply on the queue, so it ignores every event
     * that follows. A client can have messages in flight when the server closes the connection.
     */
    final case class Closed[F[_]]() extends ConnectionState[F]
  }

  /**
   * An event that drives the state machine.
   */
  private sealed trait Event[F[_]]

  private object Event {

    /**
     * A `connection_init` message from a client. The protocol allows only one per connection.
     */
    final case class InitRequested[F[_]](connectionProps: Option[JsonObject]) extends Event[F]

    /**
     * The service lookup finished and the service authorized the client. `connected` is the
     * state that the connection moves to.
     */
    final case class Initialized[F[_]](connected: ConnectionState.Connected[F]) extends Event[F]

    /**
     * A `subscribe` message. It starts a GraphQL operation with a client-provided id.
     */
    final case class Start[F[_]](id: String, request: GraphQLRequest) extends Event[F]

    /**
     * A `complete` message. It stops the operation of a client-provided id.
     */
    final case class Stop[F[_]](id: String) extends Event[F]

    /**
     * Closes the connection and signals that nothing more goes on the reply queue.
     */
    final case class Close[F[_]](reason: Option[GraphQLWSError]) extends Event[F]

    /**
     * The wait time for `connection_init` expired. It only matters in `PendingInit`.
     */
    final case class InitTimedOut[F[_]]() extends Event[F]
  }

  /**
   * The result of one event: the next state, and the action that the transition runs. The
   * action returns the error that must close the connection, if any.
   */
  private type Transition[F[_]] = (ConnectionState[F], F[Option[GraphQLWSError]])

  /**
   * A transition to the final state. It runs `cleanup`, then puts the last reply on the queue.
   * The last reply ends the reply stream, which closes the socket.
   */
  private def closing[F[_]: Applicative](send: Reply => F[Unit], cleanup: F[Unit])(
      reason: Option[GraphQLWSError]
  ): Transition[F] =
    (
      ConnectionState.Closed(),
      (cleanup *> send(reason.fold[Reply](Reply.End)(Reply.CloseWith(_))))
        .as(none[GraphQLWSError])
    )

  /**
   * Handles an event of the `PendingInit` state.
   */
  private def handlePendingInit[F[_]](
      send: Reply => F[Unit],
      authorize: Option[JsonObject] => F[Option[GraphQLWSError]],
      event: Event[F]
  )(implicit F: Monad[F]): Transition[F] = {

    def close(reason: Option[GraphQLWSError]): Transition[F] =
      closing(send, F.unit)(reason)

    event match {

      // `>>` defers the lookup, because `flatModifyFull` can recompute this transition and the
      // lookup re-enters the state machine.
      case Event.InitRequested(connectionProps) =>
        (ConnectionState.Initializing(), F.unit >> authorize(connectionProps))

      // The lookup runs in `Initializing`, so no lookup can have finished yet.
      case Event.Initialized(_) =>
        close(GraphQLWSError.TooManyInitializationRequests.some)

      case Event.Start(id, _) =>
        close(GraphQLWSError.Unauthorized(s"start($id)").some)

      case Event.Stop(id) =>
        close(GraphQLWSError.Unauthorized(s"stop($id)").some)

      case Event.InitTimedOut() =>
        close(GraphQLWSError.InitializationTimeout.some)

      case Event.Close(reason) =>
        close(reason)

    }
  }

  /**
   * Handles an event of the `Initializing` state.
   */
  private def handleInitializing[F[_]](
      send: Reply => F[Unit],
      state: ConnectionState.Initializing[F],
      event: Event[F]
  )(implicit F: Applicative[F]): Transition[F] = {

    def close(reason: Option[GraphQLWSError]): Transition[F] =
      closing(send, F.unit)(reason)

    event match {

      case Event.Initialized(connected) =>
        (connected, send(Reply.Send(FromServer.ConnectionAck)).as(none[GraphQLWSError]))

      // A second `connection_init`, sent while the first lookup is still in flight.
      case Event.InitRequested(_) =>
        close(GraphQLWSError.TooManyInitializationRequests.some)

      case Event.Start(id, _) =>
        close(GraphQLWSError.Unauthorized(s"start($id)").some)

      case Event.Stop(id) =>
        close(GraphQLWSError.Unauthorized(s"stop($id)").some)

      case Event.InitTimedOut() =>
        state.staying(F.unit)

      case Event.Close(reason) =>
        close(reason)

    }
  }

  /**
   * Handles an event of the `Connected` state.
   */
  private def handleConnected[F[_]: Tracer](
      send: Reply => F[Unit],
      poll: Poll[F],
      config: RoutesConfig,
      state: ConnectionState.Connected[F],
      event: Event[F]
  )(implicit F: MonadThrow[F]): Transition[F] = {

    // A close stops every operation first. `flatModifyFull` can recompute this transition, so the
    // cleanup effect is built only on the branches that use it.
    def close(reason: Option[GraphQLWSError]): Transition[F] =
      closing(send, state.subscriptions.removeAll)(reason)

    event match {

      // A second `connection_init`. A second `Initialized` cannot happen, because `Initializing`
      // closes the connection before a second lookup starts.
      case Event.InitRequested(_) | Event.Initialized(_) =>
        close(GraphQLWSError.TooManyInitializationRequests.some)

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
   * Handles an event of the `Closed` state. Every such event is ignored.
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

      // A double close is normal, because the client and the server can both close it. It is silent.
      case Event.Close(_) => state.staying(F.unit)

    }
  }

  /**
   * Starts a GraphQL operation of the `Connected` state. Every operation runs as an event
   * stream in the subscription map, so a slow operation does not block the receive loop and a
   * client `complete` message can cancel it.
   *
   * @return
   *   the error that must close the connection, if any. The protocol reserves close code 4409
   *   for an id that is already active.
   */
  private def startOperation[F[_]](
      send: Reply => F[Unit],
      config: RoutesConfig,
      state: ConnectionState.Connected[F],
      id: String,
      request: GraphQLRequest
  )(implicit F: MonadThrow[F], T: Tracer[F]): F[Option[GraphQLWSError]] =
    // `flatModifyFull` computes the transition inside the compare-and-set loop of the `Ref`. The
    // GraphQL compile is expensive, so `>>` keeps it out of a loop that can retry.
    F.unit >> {
      val service = state.service
      val document = request.query
      val name = request.operationName
      val ctx = state.context

      // The root span ends with the operation, so it covers a whole subscription.
      def add(trace: OperationTrace[F], op: Operation): F[Option[GraphQLWSError]] =
        state
          .subscriptions
          .add(id, service.events(trace, op, config.slowQueryAfter), trace.end)
          .flatMap { added =>
            if (added) none[GraphQLWSError].pure[F]
            else
              trace
                .endWithError(
                  OperationTrace.OperationIdInUse,
                  s"Operation id $id is already in use.")
                .as(GraphQLWSError.SubscriberAlreadyExists(id).some)
          }

      // A document that does not compile ends the operation with an `error` message.
      def fail(trace: OperationTrace[F], problems: NonEmptyChain[Problem]) =
        (send(Reply.Send(FromServer.Error(id, problems))) >> trace.end).as(none[GraphQLWSError])

      def run(trace: OperationTrace[F]): F[Option[GraphQLWSError]] =
        service
          .parse(trace, request.variables, config.introspection)
          .flatMap {
            case Success(op) => add(trace, op)
            case Warning(_, op) => add(trace, op) // Warnings on start are lost
            case Failure(ps) => fail(trace, ps)
            case InternalError(err) => fail(trace, problemsOf(err))
          }
          .onError { case _ => trace.end }

      // No server span of the HTTP server encloses the operation, so the root span is the server span.
      val action: F[Option[GraphQLWSError]] =
        service.startRequest(ctx, document, name, id.some, SpanKind.Server).flatMap(run)

      // Re-parents server spans on the remote context in `extensions`, if any.
      joinRemote(request.extensions)(action)
    }

  /**
   * The wait time for `connection_init`. The protocol reserves close code 4408 for its expiry.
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

    // The one way to send a reply to the client. It offers the reply to the queue and logs it.
    val reply: Reply => F[Unit] = m =>
      replyQueue.offer(m) *> debug"Reply ${m.describe} enqueued"

    Ref.of[F, ConnectionState[F]](ConnectionState.PendingInit()).flatMap { stateRef =>
      /*
       * Applies an event to the state machine and runs the action of the transition. An action
       * that returns an error closes the connection with that error. A close returns no error,
       * so the recursion ends there. `flatModifyFull` makes the state change and the action one
       * uncancelable step. `poll` unmasks the two actions that call out of this library and can
       * block: the authorization lookup, and the cancellation of an operation.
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
       * Connection initialization upon receipt of a `connection_init` message. It runs as the
       * action of the `PendingInit` transition, because a state transition cannot run its
       * effects: the user lookup for the credentials, and the creation of the Subscriptions
       * object. A successful lookup fires `Initialized`, which moves the machine to
       * `Connected`.
       *
       * @param connectionProps
       *   the payload of the `connection_init` message, which the authenticator reads
       * @return
       *   the error that must close the connection, if any
       */
      def authorize(connectionProps: Option[JsonObject]): F[Option[GraphQLWSError]] =
        T.span("connection.init").surround {
          resolver.resolve(Credentials.WebSocket(connectionProps)).flatMap {

            // The client can run operations. Move to `Connected`.
            case Right((svc, ctx)) =>
              T.withCurrentSpanOrNoop {
                _.addAttributes(ctx.attributes) >>
                  Subscriptions(supervisor, msg => reply(Reply.Send(msg)))
                    .flatMap(s =>
                      handle(Event.Initialized(ConnectionState.Connected(svc, ctx, s))))
                    .as(none[GraphQLWSError])
              }

            // The routes turn the client away. The protocol reserves 4403 for this.
            case Left(message) =>
              (GraphQLWSError.Forbidden(message): GraphQLWSError).some.pure[F]
          }
        }

      /*
       * If the wait time expires before `connection_init` arrives, the connection closes.
       */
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

          override def closeWith(reason: GraphQLWSError): F[Unit] =
            handle(Event.Close(reason.some))
        }
      }
    }
  }
}
