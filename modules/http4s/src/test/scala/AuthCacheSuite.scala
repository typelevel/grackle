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

import cats.effect.{IO, Ref, Resource}
import cats.effect.testkit.TestControl
import cats.syntax.all.*
import io.circe.{Json, JsonObject}
import munit.CatsEffectSuite
import org.http4s.{Header, Request}
import org.typelevel.ci.CIString

import grackle.Env

class AuthCacheSuite extends CatsEffectSuite {

  // A lookup that counts its calls, to check cache hits.
  private def counting(result: Auth): IO[(Ref[IO, Int], Option[String] => IO[Auth])] =
    Ref.of[IO, Int](0).map { ref => (ref, _ => ref.update(_ + 1).as(result)) }

  // Credentials of a `connection_init` payload with an `Authorization` property.
  private def init(authorization: Option[String]): Credentials[IO] =
    Credentials.WebSocket(
      JsonObject.fromIterable(authorization.map("Authorization" -> Json.fromString(_))).some)

  // An HTTP request with the given `Authorization` header.
  private def request(authorization: String): Credentials[IO] =
    Credentials.Http(
      Request[IO]().putHeaders(Header.Raw(CIString("Authorization"), authorization)))

  // A cache keyed on the `Authorization` value, in front of an authenticator that calls `lookup`.
  private def cached(
      lookup: Option[String] => IO[Auth],
      config: AuthCacheConfig = AuthCacheConfig(1.minute)
  ): Resource[IO, Option[String] => IO[Auth]] =
    authenticator(lookup, config).map(a => key => a.authenticate(init(key)))

  private def authenticator(
      lookup: Option[String] => IO[Auth],
      config: AuthCacheConfig = AuthCacheConfig(1.minute)
  ): Resource[IO, Authenticator[IO]] =
    AuthCache.cached(Authenticator[IO](c => lookup(c.authorization)), config)(_.authorization)

  test("A request and a connection_init with the same Authorization value share one entry.") {
    counting(Auth(Env("user" -> "bob"))).flatMap {
      case (count, under) =>
        authenticator(under).use { a =>
          a.authenticate(request("Bearer bob")) *>
            a.authenticate(init("Bearer bob".some)) *>
            count.get.assertEquals(1)
        }
    }
  }

  test("A second key is a second call.") {
    counting(Auth(Env("user" -> "bob"))).flatMap {
      case (count, under) =>
        cached(under).use { lookup =>
          lookup("bob".some) *>
            lookup("sue".some) *>
            count.get.assertEquals(2)
        }
    }
  }

  test("An entry expires after the ttl.") {
    TestControl.executeEmbed {
      counting(Auth(Env("user" -> "bob"))).flatMap {
        case (count, under) =>
          cached(under).use { lookup =>
            lookup("bob".some) *>
              IO.sleep(1.minute) *>
              lookup("bob".some) *>
              count.get.assertEquals(2)
          }
      }
    }
  }

  test("An entry is still cached just before the ttl.") {
    TestControl.executeEmbed {
      counting(Auth(Env("user" -> "bob"))).flatMap {
        case (count, under) =>
          cached(under).use { lookup =>
            lookup("bob".some) *>
              IO.sleep(1.minute - 1.nano) *>
              lookup("bob".some) *>
              count.get.assertEquals(1)
          }
      }
    }
  }

  test("A denied result is not cached by default.") {
    counting(Auth.Denied("no")).flatMap {
      case (count, under) =>
        cached(under).use { lookup =>
          lookup("bob".some) *>
            lookup("bob".some) *>
            count.get.assertEquals(2)
        }
    }
  }

  test("cacheDenials caches a denied result.") {
    counting(Auth.Denied("no")).flatMap {
      case (count, under) =>
        cached(under, AuthCacheConfig(1.minute, cacheDenials = true)).use { lookup =>
          lookup("bob".some) *>
            lookup("bob".some) *>
            count.get.assertEquals(1)
        }
    }
  }

  test("An anonymous result is cached.") {
    counting(Auth.Anonymous).flatMap {
      case (count, under) =>
        cached(under).use { lookup =>
          lookup(None) *>
            lookup(None) *>
            count.get.assertEquals(1)
        }
    }
  }

  test("A failed lookup is not cached, and the failure reaches the caller.") {
    val boom = new RuntimeException("boom")
    Ref.of[IO, Int](0).flatMap { count =>
      // The first call fails. Every later call succeeds.
      val under: Option[String] => IO[Auth] = _ =>
        count
          .getAndUpdate(_ + 1)
          .flatMap(n => if (n == 0) IO.raiseError(boom) else IO.pure(Auth.Anonymous))
      cached(under).use { lookup =>
        lookup("bob".some).attempt.assertEquals(Left(boom)) *>
          lookup("bob".some).assertEquals(Auth.Anonymous) *>
          lookup("bob".some).assertEquals(Auth.Anonymous) *>
          count.get.assertEquals(2)
      }
    }
  }

  test("maxEntries evicts the oldest entries once the limit is reached.") {
    TestControl.executeEmbed {
      counting(Auth(Env("user" -> "bob"))).flatMap {
        case (count, under) =>
          cached(under, AuthCacheConfig(1.minute, maxEntries = 3)).use { lookup =>
            // One second between calls gives each entry its own expiry time. The fourth entry
            // evicts the oldest, because the limit is three.
            List("t0", "t1", "t2", "t3").traverse_(t => lookup(t.some) *> IO.sleep(1.second)) *>
              count.get.assertEquals(4) *>
              // "t1" is the oldest kept entry. Look it up first, because a miss on "t0" evicts it.
              lookup("t1".some) *>
              count.get.assertEquals(4) *>
              lookup("t0".some) *>
              count.get.assertEquals(5)
          }
      }
    }
  }
}
