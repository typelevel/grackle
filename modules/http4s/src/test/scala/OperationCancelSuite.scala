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

/**
 * The operations of one connection, each with a client-provided id. The graphql-transport-ws
 * protocol lets a client run more than one operation at a time. A client `complete` message
 * stops the operation with that id, and the protocol reserves close code 4409 for a `subscribe`
 * message that reuses an active id. This suite runs on the virtual clock: `slow` produces one
 * result after 10 seconds, and `ticks` never ends. A mutation takes the same path as a query on
 * a socket.
 */
final class OperationCancelSuite extends ConnectionSuite {

  private def slowQuery(id: String): FromClient =
    subscribe(id, "query { slow }")

  // The settle time gives every started operation time to finish.
  private def replies(ms: FromClient*): IO[List[Reply]] =
    repliesAfter(1.hour)(ms*)

  private def isNext(id: String)(r: Reply): Boolean = r match {
    case Reply.Send(FromServer.Next(`id`, _, _)) => true
    case _ => false
  }

  private def isPong(r: Reply): Boolean = r match {
    case Reply.Send(FromServer.Pong) => true
    case _ => false
  }

  private def countComplete(id: String)(rs: List[Reply]): Int =
    rs.count(_ == Reply.Send(FromServer.Complete(id)))

  // Every message that carries an operation id: `next`, `error` and `complete`.
  private def hasId(id: String)(r: Reply): Boolean = r match {
    case Reply.Send(FromServer.Next(`id`, _, _)) => true
    case Reply.Send(FromServer.Error(`id`, _)) => true
    case Reply.Send(FromServer.Complete(`id`)) => true
    case _ => false
  }

  private val alreadyExists: Reply =
    Reply.CloseWith(GraphQLWSError.SubscriberAlreadyExists("1"))

  // --- a client complete ----------------------------------------------------------

  // The client stopped listening, so the server sends nothing at all for the id: no result and
  // no `complete` either.
  test("a client complete cancels a running query and sends nothing for its id") {
    replies(slowQuery("1"), complete("1")).map { obt =>
      assert(!obt.exists(hasId("1")), s"expected no message for the canceled query, got $obt")
    }
  }

  test("a slow query does not block messages that arrive after it") {
    replies(slowQuery("1"), ping).map { obt =>
      val pong = obt.indexWhere(isPong)
      val next = obt.indexWhere(isNext("1"))
      assert(
        pong >= 0 && next >= 0 && pong < next,
        s"expected pong before the query result, got $obt")
    }
  }

  test("a query that runs to the end sends its result and then complete") {
    replies(slowQuery("1")).map { obt =>
      val next = obt.indexWhere(isNext("1"))
      val comp = obt.indexOf(Reply.Send(FromServer.Complete("1")))
      assert(next >= 0 && next < comp, s"expected a result and then complete, got $obt")
    }
  }

  test("the id of a canceled query is free for reuse") {
    replies(slowQuery("1"), complete("1"), slowQuery("1")).map { obt =>
      assert(!obt.exists(_.isTerminal), s"the reused id closed the socket, got $obt")
      assertEquals(
        obt.count(isNext("1")),
        1,
        s"expected one result for the second query, got $obt")
      // Only the second query completes. A `complete` from the cancel would end the second
      // query on the client before its result arrived.
      assertEquals(countComplete("1")(obt), 1, s"expected one complete for id 1, got $obt")
    }
  }

  test("a client complete for an id that was never used is ignored") {
    replies(complete("99")).map { obt =>
      assert(!obt.exists(hasId("99")), s"the unknown id produced a message, got $obt")
      assert(!obt.exists(_.isTerminal), s"the unknown id closed the socket, got $obt")
    }
  }

  // --- a duplicate id, close code 4409 ----------------------------------------------

  test(
    "a second subscribe with an active id closes the socket with code 4409 and ends the reply stream") {
    repliesAfter(1.second)(subscribe("1"), subscribe("1")).map { obt =>
      assertEquals(
        obt.lastOption,
        Some(alreadyExists),
        s"expected a 4409 close as the last reply, got $obt")
    }
  }

  test("a subscribe with a free id does not close the socket") {
    repliesAfter(1.second)(subscribe("1"), subscribe("2")).map { obt =>
      assert(!obt.contains(alreadyExists), s"the second id closed the socket, got $obt")
    }
  }
}
