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

import scala.annotation.tailrec

import cats.implicits._

/**
 * Schema-independent validation rules for executable documents.
 */
private[grackle] object DocumentChecks {

  /**
   * The names of the variables and fragments which a definition refers to directly. Each
   * fragment is paired with the source locations of its spreads.
   */
  type Refs = (Set[String], Map[String, List[(Int, Int)]])

  /**
   * The variables declarations and references of an operation.
   */
  case class Operation(variables: List[(String, Option[(Int, Int)])], refs: Refs)

  /**
   * Validates the variables and fragments of the operations `ops`, whose fragments are `frags`.
   *
   * Yields duplicate, cyclic and undefined fragments and undefined variables on the left, and,
   * if `reportUnused`, unused variables and fragments on the right.
   */
  def checkVariablesAndFragments(
      ops: List[Operation],
      frags: List[(String, Refs)],
      reportUnused: Boolean): List[Either[Problem, Problem]] = {
    val (uniqueFrags, duplicateFrags) =
      frags.map(_._1).foldLeft((Set.empty[String], Set.empty[String])) {
        case ((unique, duplicate), nme) =>
          if (unique.contains(nme)) (unique, duplicate + nme)
          else (unique + nme, duplicate)
      }

    if (duplicateFrags.nonEmpty)
      duplicateFrags
        .toList
        .map(nme => Problem(s"Fragment '$nme' is defined more than once").asLeft)
    else {
      val fragRefs: Map[String, Refs] = frags.toMap

      // The source locations of the spreads of `frag` in the fragment `from`
      def spreadLocations(from: String, frag: String): List[(Int, Int)] =
        fragRefs.get(from).flatMap(_._2.get(frag)).getOrElse(Nil)

      // Find a fragment which is reachable from itself, if any.
      //
      // `inProgress` is the stack of fragments which have been entered but not finished, most
      // recent first, each paired with its references yet to be explored. `seen` records each
      // fragment reached so far as `InProgress`, while it is on the stack, or `Done`, once its
      // references have been explored in full without discovering a cycle. Reaching an
      // `InProgress` fragment again is a cycle; reaching a `Done` fragment again isn't, because
      // it is merely reachable by more than one route.
      //
      // A cycle is yielded as the fragment which contains the spread that closes it, paired
      // with the fragment which that spread refers to.
      def findCycle: Option[(String, String)] = {
        sealed trait Visit
        case object InProgress extends Visit
        case object Done extends Visit

        def refs(frag: String): List[String] =
          fragRefs.get(frag).map(_._2.keys.toList).getOrElse(Nil)

        @tailrec
        def visit(
            inProgress: List[(String, List[String])],
            seen: Map[String, Visit]): Either[(String, String), Map[String, Visit]] =
          inProgress match {
            case Nil => Right(seen)
            case (frag, Nil) :: rest => visit(rest, seen.updated(frag, Done))
            case (frag, ref :: pending) :: rest =>
              seen.get(ref) match {
                case Some(InProgress) => Left((frag, ref))
                case Some(Done) => visit((frag, pending) :: rest, seen)
                case None =>
                  visit(
                    (ref, refs(ref)) :: (frag, pending) :: rest,
                    seen.updated(ref, InProgress))
              }
          }

        uniqueFrags
          .foldLeft(
            Right(Map.empty[String, Visit]): Either[(String, String), Map[String, Visit]]) {
            (acc, frag) =>
              acc.flatMap { seen =>
                if (seen.contains(frag)) Right(seen)
                else visit(List((frag, refs(frag))), seen.updated(frag, InProgress))
              }
          }
          .left
          .toOption
      }

      findCycle match {
        case Some((closing, from)) =>
          List(
            Problem(
              s"Fragment cycle starting from '$from'",
              inDocumentOrder(spreadLocations(closing, from))).asLeft)
        case _ =>
          def validateOp(
              op: Operation,
              pendingFrags: Set[String]): (List[Either[Problem, Problem]], Set[String]) = {
            val pendingVars = op.variables.map(_._1).toSet
            val (dqv, dqf) = op.refs

            @tailrec
            def closeRefs(
                pendingFrags: List[String],
                seenVars: Set[String],
                seenFrags: Set[String]): (Set[String], Set[String]) =
              pendingFrags match {
                case Nil => (seenVars, seenFrags)
                case hd :: tl =>
                  if (seenFrags.contains(hd)) closeRefs(tl, seenVars, seenFrags)
                  else {
                    fragRefs.get(hd) match {
                      case None =>
                        closeRefs(tl, seenVars, seenFrags + hd)
                      case Some((v, f)) =>
                        closeRefs(f.keys.toList ::: tl, seenVars ++ v, seenFrags + hd)
                    }
                  }
              }

            val (qv, qf) = closeRefs(dqf.keys.toList, dqv, Set.empty)

            val varProblems =
              if (qv == pendingVars) Nil
              else {
                val undefinedProblems =
                  qv.diff(pendingVars)
                    .toList
                    .map(nme => Problem(s"Variable '$nme' is undefined").asLeft)

                val unusedProblems =
                  if (!reportUnused) Nil
                  else
                    op.variables.collect {
                      case (nme, location) if !qv.contains(nme) =>
                        Problem(s"Variable '$nme' is unused", location.toList).asRight
                    }

                undefinedProblems ++ unusedProblems
              }

            val fragProblems =
              if (qf.subsetOf(uniqueFrags)) Nil
              else {
                val undefined = qf.diff(uniqueFrags)
                // The spreads of an undefined fragment, in the operation and in the
                // fragments which it reaches
                def undefinedLocations(nme: String): List[(Int, Int)] =
                  inDocumentOrder(
                    dqf.getOrElse(nme, Nil) ++ qf.toList.flatMap(spreadLocations(_, nme)))
                val undefinedProblems =
                  undefined
                    .toList
                    .map(nme =>
                      Problem(s"Fragment '$nme' is undefined", undefinedLocations(nme)).asLeft)
                undefinedProblems
              }

            (varProblems ++ fragProblems, pendingFrags.diff(qf))
          }

          val (opProblems, unreferencedFrags) =
            ops.foldLeft((List.empty[Either[Problem, Problem]], uniqueFrags)) {
              case ((acc, pendingFrags), op) =>
                val (problems, pendingFrags0) = validateOp(op, pendingFrags)
                (acc ++ problems, pendingFrags0)
            }

          val unreferencedFragProblems =
            if (!reportUnused) Nil
            else
              unreferencedFrags.toList.map(nme => Problem(s"Fragment '$nme' is unused").asRight)

          opProblems ++ unreferencedFragProblems
      }
    }
  }

  /**
   * The source locations `locations`, without duplicates and in document order
   */
  def inDocumentOrder(locations: List[(Int, Int)]): List[(Int, Int)] =
    locations.distinct.sorted
}
