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

import cats.effect.{IO, Ref}
import cats.syntax.all.*
import io.circe.{Json, JsonObject}
import munit.CatsEffectSuite
import org.http4s.{AuthScheme, Credentials as HttpCredentials, Header, Headers, Request}
import org.http4s.headers.Authorization
import org.typelevel.ci.CIString

import grackle.Env

class AuthenticatorSuite extends CatsEffectSuite {

  private val Secret: String = "not-a-real-token-1234"

  private val bob: Authorization =
    Authorization(HttpCredentials.Token(AuthScheme.Bearer, "bob"))

  private def request(headers: Header.ToRaw*): Credentials[IO] =
    Credentials.Http(Request[IO](headers = Headers(headers*)))

  // An HTTP request with an `Authorization` header that http4s cannot parse.
  private val malformedRequest: Credentials[IO] =
    request(Header.Raw(CIString("Authorization"), s"@@@ $Secret"))

  private def init(props: (String, Json)*): Credentials[IO] =
    Credentials.WebSocket(JsonObject(props*).some)

  // Returns the auth and the lookup calls for `credentials`.
  private def authorization(
      credentials: Credentials[IO]): IO[(Auth, List[Option[Authorization]])] =
    for {
      calls <- Ref.of[IO, List[Option[Authorization]]](Nil)
      auth <- Authenticator
        .authorization[IO](a => calls.update(_ :+ a).as(Auth(Env("seen" -> a))))
        .authenticate(credentials)
      seen <- calls.get
    } yield (auth, seen)

  test("Auth.fromOption maps None to Anonymous and Some to Authenticated.") {
    val ctx = RequestContext(Env("user" -> "bob"))
    assertEquals(Auth.fromOption(None), Auth.Anonymous)
    assertEquals(Auth.fromOption(Some(ctx)), Auth.Authenticated(ctx))
  }

  test("Authenticator.open authenticates every client with an empty context.") {
    Authenticator
      .open[IO]
      .authenticate(Credentials.WebSocket(None))
      .assertEquals(Auth.Authenticated(RequestContext.empty)) *>
      Authenticator
        .open[IO]
        .authenticate(request())
        .assertEquals(Auth.Authenticated(RequestContext.empty))
  }

  // --- Credentials.authorization ----------------------------------------------------

  test("Credentials.authorization gives the raw value of the header or of the property.") {
    assertEquals(request(bob).authorization, "Bearer bob".some)
    assertEquals(malformedRequest.authorization, s"@@@ $Secret".some)
    assertEquals(
      init("Authorization" -> Json.fromString("Bearer bob")).authorization,
      "Bearer bob".some)
  }

  // --- Authenticator.authorization ------------------------------------------------

  test("authorization reads the Authorization header of a request.") {
    authorization(request(bob)).map {
      case (auth, seen) =>
        assertEquals(seen, List(bob.some))
        assertEquals(auth, Auth(Env("seen" -> bob.some)))
    }
  }

  test("authorization reads the Authorization property of connection_init.") {
    authorization(init("Authorization" -> Json.fromString("Bearer bob"))).map {
      case (auth, seen) =>
        assertEquals(seen, List(bob.some))
        assertEquals(auth, Auth(Env("seen" -> bob.some)))
    }
  }

  test("authorization gives no credentials when the client sent no string value.") {
    List(
      request(),
      Credentials.WebSocket[IO](None),
      init("other" -> Json.fromString("x")),
      init("Authorization" -> Json.fromInt(1))
    ).traverse_ { credentials =>
      authorization(credentials).map {
        case (_, seen) => assertEquals(seen, List(None), credentials)
      }
    }
  }

  test("authorization denies a malformed Authorization header, and does not call the lookup.") {
    authorization(malformedRequest).map {
      case (auth, seen) =>
        assertEquals(seen, Nil)
        assertEquals(auth, Auth.Denied("Authorization header is malformed."))
    }
  }

  test(
    "authorization denies a malformed Authorization property, and does not call the lookup.") {
    authorization(init("Authorization" -> Json.fromString(s"@@@ $Secret"))).map {
      case (auth, seen) =>
        assertEquals(seen, Nil)
        assertEquals(auth, Auth.Denied("Authorization property is malformed."))
    }
  }
}
