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

import cats.effect.IO
import cats.effect.std.Queue
import cats.effect.testkit.TestControl
import cats.syntax.all.*
import io.circe.{Json, JsonObject}
import munit.CatsEffectSuite
import org.http4s.{Header, Request}
import org.typelevel.ci.CIString
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.testing.TestingLogger
import org.typelevel.log4cats.testing.TestingLogger.{LogMessage, WARN}
import org.typelevel.otel4s.trace.Tracer

import grackle.Env

class AuthResolverSuite extends CatsEffectSuite {

  implicit val tracer: Tracer[IO] = Tracer.noop[IO]

  private lazy val service: GraphQLService[IO] =
    TestService(TestMapping)

  private def resolver(auth: Authenticator[IO], policy: AnonymousPolicy): AuthResolver[IO] = {
    implicit val logger: Logger[IO] = TestingLogger.impl[IO]()
    new AuthResolver(service, auth, RoutesConfig(anonymous = policy))
  }

  private val anonymous: Authenticator[IO] =
    Authenticator[IO](_ => IO.pure(Auth.Anonymous))

  // Parses the `Authorization` value, then treats every client as anonymous.
  private val parsingAnonymous: Authenticator[IO] =
    Authenticator.authorization[IO](_ => IO.pure(Auth.Anonymous))

  private val Secret: String = "not-a-real-token-1234"

  private val noPayload: Credentials[IO] =
    Credentials.WebSocket(None)

  private val httpRequest: Credentials[IO] =
    Credentials.Http(Request[IO]())

  private def denied(message: String): Authenticator[IO] =
    Authenticator[IO](_ => IO.pure(Auth.Denied(message)))

  // Resolver with a testing logger, and an effect that reads the logged messages.
  private def logging(auth: Authenticator[IO]): IO[(AuthResolver[IO], IO[Vector[LogMessage]])] =
    IO.delay {
      val log = TestingLogger.impl[IO]()
      implicit val logger: Logger[IO] = log
      (new AuthResolver(service, auth, RoutesConfig()), log.logged)
    }

  private def warnings(ms: Vector[LogMessage]): Vector[String] =
    ms.collect { case WARN(m, _) => m }

  test("An authenticated result gives the real service and its context.") {
    val ctx = RequestContext(Env("user" -> "bob"))
    resolver(
      Authenticator[IO](_ => IO.pure(Auth.Authenticated(ctx))),
      AnonymousPolicy.IntrospectionOnly).resolve(noPayload).map {
      case Right((s, c)) => assert(s eq service); assertEquals(c, ctx)
      case Left(m) => fail(s"Expected a service, got $m")
    }
  }

  test(
    "An anonymous result with IntrospectionOnly gives a different service and an empty context.") {
    resolver(anonymous, AnonymousPolicy.IntrospectionOnly).resolve(noPayload).map {
      case Right((s, c)) => assert(!(s eq service)); assertEquals(c, RequestContext.empty)
      case Left(m) => fail(s"Expected a service, got $m")
    }
  }

  test("An anonymous result with Allow gives the real service and an empty context.") {
    resolver(anonymous, AnonymousPolicy.Allow).resolve(noPayload).map {
      case Right((s, c)) => assert(s eq service); assertEquals(c, RequestContext.empty)
      case Left(m) => fail(s"Expected a service, got $m")
    }
  }

  test("An anonymous result with Deny gives the standard message.") {
    resolver(anonymous, AnonymousPolicy.Deny)
      .resolve(noPayload)
      .assertEquals(
        Left("Access denied."): Either[String, (GraphQLService[IO], RequestContext)])
  }

  test("A denied result gives its own message.") {
    resolver(denied("bad token"), AnonymousPolicy.Allow)
      .resolve(noPayload)
      .assertEquals(Left("bad token"))
  }

  test("The introspection service is built once.") {
    val r = resolver(anonymous, AnonymousPolicy.IntrospectionOnly)
    (r.resolve(noPayload), r.resolve(noPayload)).mapN { (a, b) =>
      assert(a.toOption.get._1 eq b.toOption.get._1)
    }
  }

  test("A denied connection_init logs a warning with the reason and the source.") {
    logging(denied("Access denied: token expired")).flatMap {
      case (r, logged) =>
        r.resolve(noPayload) >> logged.map { ms =>
          val ws = warnings(ms)
          assertEquals(ws.length, 1, ms)
          assert(ws.head.contains("Access denied: token expired"), ws.head)
          assert(ws.head.contains("connection_init"), ws.head)
        }
    }
  }

  test("A long reason is cut, with a marker.") {
    logging(denied("x" * 256 + "y")).flatMap {
      case (r, logged) =>
        r.resolve(httpRequest) >> logged.map { ms =>
          val ws = warnings(ms)
          assertEquals(ws.length, 1, ms)
          assert(ws.head.endsWith("x" * 256 + "..."), ws.head)
          assert(!ws.head.contains("y"), ws.head)
        }
    }
  }

  test(
    "A malformed Authorization property of connection_init closes the socket with 4403 and logs a warning.") {
    val props = JsonObject("Authorization" -> Json.fromString(s"@@@ $Secret"))
    TestControl.executeEmbed {
      for {
        resolver <- logging(parsingAnonymous)
        (r, logged) = resolver
        queue <- Queue.unbounded[IO, Reply]
        replies <- {
          implicit val logger: Logger[IO] = BaseSuite.logger
          Connection[IO](r, queue).use { conn =>
            conn.receive(FromClient.ConnectionInit(props.some)) >> IO.sleep(1.second) >> queue
              .tryTakeN(none)
          }
        }
        ms <- logged
      } yield {
        assert(
          replies.exists {
            case Reply.CloseWith(GraphQLWsError.Forbidden(_)) => true; case _ => false
          },
          replies)
        val ws = warnings(ms)
        assertEquals(ws.length, 1, ms)
        assert(ws.head.contains("malformed"), ws.head)
        assert(!ms.exists(_.message.contains(Secret)), ms)
      }
    }
  }

  test("A malformed Authorization header refuses the request and logs a warning.") {
    val request = Credentials.Http(
      Request[IO]().putHeaders(Header.Raw(CIString("Authorization"), s"@@@ $Secret")))
    logging(parsingAnonymous).flatMap {
      case (r, logged) =>
        for {
          result <- r.resolve(request)
          ms <- logged
        } yield {
          assertEquals(result, Left("Authorization header is malformed."))
          val ws = warnings(ms)
          assertEquals(ws.length, 1, ms)
          assert(ws.head.contains("HTTP request"), ws.head)
          assert(!ms.exists(_.message.contains(Secret)), ms)
        }
    }
  }

  test("Authenticated and anonymous results log no warning.") {
    val ctx = RequestContext(Env("user" -> "bob"))
    for {
      authed <- logging(Authenticator[IO](_ => IO.pure(Auth.Authenticated(ctx))))
      anon <- logging(anonymous)
      (a, la) = authed
      (b, lb) = anon
      _ <- a.resolve(httpRequest)
      _ <- b.resolve(noPayload)
      ms <- (la, lb).mapN(_ ++ _)
    } yield assertEquals(warnings(ms), Vector.empty)
  }
}
