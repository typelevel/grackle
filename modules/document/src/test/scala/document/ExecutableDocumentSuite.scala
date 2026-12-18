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

package document

import munit.CatsEffectSuite

import grackle.{
  DefinitionSummary,
  ExecutableDocument,
  FieldRef,
  GraphQLParser,
  OperationKind,
  Problem,
  Result,
  VariableDef
}
import grackle.VariableType.{ListOf, Named}

final class ExecutableDocumentSuite extends CatsEffectSuite {

  def definitions(text: String): List[DefinitionSummary] =
    ExecutableDocument.parse(text) match {
      case Result.Success(doc) => doc.definitions
      case other => fail(s"Expected a document, found $other")
    }

  def check(text: String, reportUnused: Boolean = true): Result[Unit] =
    ExecutableDocument.parse(text).flatMap(_.check(reportUnused))

  test("summarize an operation") {
    val text =
      """query Q($a: Int!, $b: [String!] = []) @dir(x: $b) {
        |  foo(f: { xs: [1, $a] }) {
        |    bar: baz @include(if: $c)
        |    ... on Quux { quuz ...F }
        |    ...F
        |  }
        |}""".stripMargin

    val expected =
      DefinitionSummary.Operation(
        OperationKind.Query,
        Some("Q"),
        List(
          VariableDef("a", Named("Int", true), false, Some((1, 9))),
          VariableDef("b", ListOf(Named("String", true), false), true, Some((1, 19)))),
        Set("a", "b", "c"),
        Map("F" -> List((4, 24), (5, 5))),
        List(
          FieldRef(None, "foo", Some((2, 3))),
          FieldRef(Some("bar"), "baz", Some((3, 5))),
          FieldRef(None, "quuz", Some((4, 19)))),
        Some((1, 1))
      )

    assertEquals(definitions(text), List(expected))
  }

  test("summarize a fragment without following its spreads") {
    val text =
      """{ ...F }
        |fragment F on Foo @dir(x: $a) { id ...G }
        |fragment G on Foo { name }""".stripMargin

    val expected =
      DefinitionSummary.Fragment(
        "F",
        "Foo",
        Set("a"),
        Map("G" -> List((2, 36))),
        List(FieldRef(None, "id", Some((2, 33)))))

    assertEquals(definitions(text).lift(1), Some(expected))
  }

  test("operation kinds") {
    val kinds =
      definitions("{ a } mutation M { a } subscription S { a }").collect {
        case op: DefinitionSummary.Operation => op.kind
      }

    assertEquals(
      kinds,
      List(OperationKind.Query, OperationKind.Mutation, OperationKind.Subscription))
  }

  test("render variable types") {
    val types = List("Int", "Int!", "[Int]", "[[Int!]!]!")
    val vars = types.zipWithIndex.map { case (tpe, i) => s"$$v$i: $tpe" }.mkString(", ")
    val rendered =
      definitions(s"query ($vars) { a }").collect {
        case op: DefinitionSummary.Operation => op.variables.map(_.tpe.render)
      }

    assertEquals(rendered, List(types))
  }

  test("type system definitions are ignored") {
    assertEquals(definitions("type Foo { id: ID! } { foo }").length, 1)
  }

  test("syntax errors are reported by parse") {
    assert(ExecutableDocument.parse("query Q {").isFailure)
  }

  test("the parser configuration is respected") {
    val text = "{ foo(a: [[[[[[[[1]]]]]]]]) }"
    val parser =
      GraphQLParser(
        GraphQLParser.defaultConfig.copy(terseError = false, maxInputValueDepth = 16))

    assert(ExecutableDocument.parse(text).isFailure)
    assert(ExecutableDocument.parse(text, parser).hasValue)
  }

  test("variables declared outside the document don't prevent parsing") {
    val text = "{ foo(a: $a) { clue_splice_0: __typename } }"

    assertEquals(definitions(text).map(_.usedVariables), List(Set("a")))
    assertEquals(
      definitions(text).flatMap(_.fields.map(_.resultName)),
      List("foo", "clue_splice_0"))
    assertEquals(check(text), Result.failure(Problem("Variable 'a' is undefined")))
  }

  test("valid document") {
    val text = """
      query Q($a: Int!, $b: Boolean!) { foo { ...F } }
      query R { foo }
      fragment F on Foo @dir(if: $b) { bar(a: $a) }
    """

    assertEquals(check(text), Result.unit)
  }

  test("no operations") {
    assertEquals(
      check("fragment F on Foo { id }"),
      Result.failure("At least one operation required"))
  }

  test("unused variables and fragments are warnings") {
    val text =
      """query Q($a: Int!) { foo }
        |fragment F on Foo { id }""".stripMargin

    assertEquals(
      check(text).toProblems.toList,
      List(Problem("Variable 'a' is unused", List((1, 9))), Problem("Fragment 'F' is unused")))
    assert(check(text).hasValue)
    assertEquals(check(text, reportUnused = false), Result.unit)
  }

  test("failures include unused variables") {
    val res = check("query Q($a: Int!) { foo(b: $b) }")

    assert(res.isFailure)
    assertEquals(
      res.toProblems.toList,
      List(
        Problem("Variable 'b' is undefined"),
        Problem("Variable 'a' is unused", List((1, 9)))))
  }

  test("undefined fragment") {
    assertEquals(
      check("{ foo { ...F } }"),
      Result.failure(Problem("Fragment 'F' is undefined", List((1, 9)))))
  }

  test("duplicate fragment") {
    assertEquals(
      check("{ ...F } fragment F on Foo { id } fragment F on Foo { id }"),
      Result.failure("Fragment 'F' is defined more than once"))
  }

  test("fragment cycle") {
    assertEquals(
      check("{ ...F } fragment F on Foo { ...G } fragment G on Foo { ...F }"),
      Result.failure(Problem("Fragment cycle starting from 'F'", List((1, 57)))))
  }

  test("the AST is not accessible") {
    assertEquals(compileErrors("ExecutableDocument.defaultParser.config"), "")
    assert(compileErrors("grackle.Ast.Name(\"a\")").contains("cannot be accessed"))
    assert(
      compileErrors("ExecutableDocument.defaultParser.parseText(\"\")").contains(
        "cannot be accessed"))
  }
}
