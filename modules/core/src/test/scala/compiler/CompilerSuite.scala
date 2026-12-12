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

package compiler

import cats.data.NonEmptyChain
import cats.effect.IO
import cats.implicits._
import io.circe.literal._
import munit.CatsEffectSuite

import grackle._
import grackle.Predicate._
import grackle.Query._
import grackle.QueryCompiler._
import grackle.QueryCompiler.ComponentElaborator.TrivialJoin
import grackle.UntypedOperation._
import grackle.Value._
import grackle.syntax._
import grackle.utils.QueryLocations._

final class CompilerSuite extends CatsEffectSuite {
  val queryParser = QueryParser(
    GraphQLParser(GraphQLParser.defaultConfig.copy(terseError = false)))

  test("simple query") {
    val query = """
      query {
        character(id: "1000") {
          name
        }
      }
    """

    val expected =
      UntypedSelect(
        "character",
        None,
        List(Binding("id", StringValue("1000"))),
        Nil,
        UntypedSelect("name", None, Nil, Nil, Empty, loc(4, 11)),
        loc(3, 9))

    val res = queryParser.parseText(query).map(_._1)
    assertEquals(res, Result.Success(List(UntypedQuery(None, expected, Nil, Nil, loc(2, 7)))))
  }

  test("simple mutation") {
    val query = """
      mutation {
        update_character(id: "1000", name: "Luke") {
          character {
            name
          }
        }
      }
    """

    val expected =
      UntypedSelect(
        "update_character",
        None,
        List(Binding("id", StringValue("1000")), Binding("name", StringValue("Luke"))),
        Nil,
        UntypedSelect(
          "character",
          None,
          Nil,
          Nil,
          UntypedSelect("name", None, Nil, Nil, Empty, loc(5, 13)),
          loc(4, 11)),
        loc(3, 9)
      )

    val res = queryParser.parseText(query).map(_._1)
    assertEquals(
      res,
      Result.Success(List(UntypedMutation(None, expected, Nil, Nil, loc(2, 7)))))
  }

  test("simple subscription") {
    val query = """
      subscription {
        character(id: "1000") {
          name
        }
      }
    """

    val expected =
      UntypedSelect(
        "character",
        None,
        List(Binding("id", StringValue("1000"))),
        Nil,
        UntypedSelect("name", None, Nil, Nil, Empty, loc(4, 11)),
        loc(3, 9))

    val res = queryParser.parseText(query).map(_._1)
    assertEquals(
      res,
      Result.Success(List(UntypedSubscription(None, expected, Nil, Nil, loc(2, 7)))))
  }

  test("simple nested query") {
    val query = """
      query {
        character(id: "1000") {
          name
          friends {
            name
          }
        }
      }
    """

    val expected =
      UntypedSelect(
        "character",
        None,
        List(Binding("id", StringValue("1000"))),
        Nil,
        UntypedSelect("name", None, Nil, Nil, Empty, loc(4, 11)) ~
          UntypedSelect(
            "friends",
            None,
            Nil,
            Nil,
            UntypedSelect("name", None, Nil, Nil, Empty, loc(6, 13)),
            loc(5, 11)),
        loc(3, 9)
      )

    val res = queryParser.parseText(query).map(_._1)
    assertEquals(res, Result.Success(List(UntypedQuery(None, expected, Nil, Nil, loc(2, 7)))))
  }

  test("shorthand query") {
    val query = """
      {
        hero(episode: NEWHOPE) {
          name
          friends {
            name
            friends {
              name
            }
          }
        }
      }
    """

    val expected =
      UntypedSelect(
        "hero",
        None,
        List(Binding("episode", EnumValue("NEWHOPE"))),
        Nil,
        UntypedSelect("name", None, Nil, Nil, Empty, loc(4, 11)) ~
          UntypedSelect(
            "friends",
            None,
            Nil,
            Nil,
            UntypedSelect("name", None, Nil, Nil, Empty, loc(6, 13)) ~
              UntypedSelect(
                "friends",
                None,
                Nil,
                Nil,
                UntypedSelect("name", None, Nil, Nil, Empty, loc(8, 15)),
                loc(7, 13)),
            loc(5, 11)
          ),
        loc(3, 9)
      )

    val res = queryParser.parseText(query).map(_._1)
    assertEquals(res, Result.Success(List(UntypedQuery(None, expected, Nil, Nil))))
  }

  test("field alias") {
    val query = """
      {
        user(id: 4) {
          id
          name
          smallPic: profilePic(size: 64)
          bigPic: profilePic(size: 1024)
        }
      }
    """

    val expected =
      UntypedSelect(
        "user",
        None,
        List(Binding("id", IntValue(4))),
        Nil,
        Group(
          List(
            UntypedSelect("id", None, Nil, Nil, Empty, loc(4, 11)),
            UntypedSelect("name", None, Nil, Nil, Empty, loc(5, 11)),
            UntypedSelect(
              "profilePic",
              Some("smallPic"),
              List(Binding("size", IntValue(64))),
              Nil,
              Empty,
              loc(6, 11)),
            UntypedSelect(
              "profilePic",
              Some("bigPic"),
              List(Binding("size", IntValue(1024))),
              Nil,
              Empty,
              loc(7, 11))
          )),
        loc(3, 9)
      )

    val res = queryParser.parseText(query).map(_._1)
    assertEquals(res, Result.Success(List(UntypedQuery(None, expected, Nil, Nil))))
  }

  test("introspection query") {
    val query = """
      query IntrospectionQuery {
        __schema {
          queryType {
            name
          }
          mutationType {
            name
          }
          subscriptionType {
            name
          }
        }
      }
    """

    val expected =
      UntypedSelect(
        "__schema",
        None,
        Nil,
        Nil,
        UntypedSelect(
          "queryType",
          None,
          Nil,
          Nil,
          UntypedSelect("name", None, Nil, Nil, Empty, loc(5, 13)),
          loc(4, 11)) ~
          UntypedSelect(
            "mutationType",
            None,
            Nil,
            Nil,
            UntypedSelect("name", None, Nil, Nil, Empty, loc(8, 13)),
            loc(7, 11)) ~
          UntypedSelect(
            "subscriptionType",
            None,
            Nil,
            Nil,
            UntypedSelect("name", None, Nil, Nil, Empty, loc(11, 13)),
            loc(10, 11)),
        loc(3, 9)
      )

    val res = queryParser.parseText(query).map(_._1)
    assertEquals(
      res,
      Result.Success(
        List(UntypedQuery(Some("IntrospectionQuery"), expected, Nil, Nil, loc(2, 7)))))
  }

  test("simple selector elaborated query") {
    val query = """
      query {
        character(id: "1000") {
          name
          friends {
            name
          }
        }
      }
    """

    val expected =
      Select(
        "character",
        None,
        Unique(
          Filter(
            Eql(AtomicMapping.CharacterType / "id", Const("1000")),
            Select("name", None, Empty, loc(4, 11)) ~
              Select("friends", None, Select("name", None, Empty, loc(6, 13)), loc(5, 11))
          )
        ),
        loc(3, 9)
      )

    val res = AtomicMapping.compiler.compile(query)

    assertEquals(res.map(_.query), Result.Success(expected))
  }

  test("invalid: object subselection set empty") {
    val query = """
      query {
        character(id: "1000")
      }
    """

    val expected =
      Problem(
        "Non-leaf field 'character' of Query must have a non-empty subselection set",
        List((3, 9)))

    val res = AtomicMapping.compiler.compile(query)

    assertEquals(res, Result.Failure(NonEmptyChain(expected)))
  }

  test("invalid: object subselection set invalid") {
    val query = """
      query {
        character(id: "1000") {
          foo
        }
      }
    """

    val expected = Problem("No field 'foo' for type Character", List((4, 11)))

    val res = AtomicMapping.compiler.compile(query)

    assertEquals(res, Result.Failure(NonEmptyChain(expected)))
  }

  test("select elaborator failure has location") {
    val query = """
      query {
        character(id: "1000") {
          name
          friends {
            name
          }
        }
      }
    """

    val expected = Problem("friends is not available", List((5, 11)))

    val res = FailingSelectMapping.compiler.compile(query)

    assertEquals(res, Result.Failure(NonEmptyChain(expected)))
  }

  test("select elaborator failure keeps a location set by the elaborator") {
    val query = """
      query {
        character(id: "1000") {
          id
        }
      }
    """

    val expected = Problem("id is not available", List((1, 1)))

    val res = FailingSelectMapping.compiler.compile(query)

    assertEquals(res, Result.Failure(NonEmptyChain(expected)))
  }

  test("select elaborator child transform failure has location") {
    val query = """
      query {
        character(id: "bogus") {
          name
        }
      }
    """

    val expected = Problem("Unknown character 'bogus'", List((3, 9)))

    val res = FailingSelectMapping.compiler.compile(query)

    assertEquals(res, Result.Failure(NonEmptyChain(expected)))
  }

  test("inline fragment with unknown type condition has location") {
    val query = """
      query {
        character(id: "1000") {
          ... on Bogus {
            name
          }
        }
      }
    """

    val expected =
      Problem("Unknown type 'Bogus' in type condition of inline fragment", List((4, 11)))

    val res = AtomicMapping.compiler.compile(query)

    assertEquals(res, Result.Failure(NonEmptyChain(expected)))
  }

  test("incompatible fragment spread has location") {
    val query = """
      query {
        character(id: "1000") {
          ...F
        }
      }
      fragment F on Query {
        character(id: "1000") { name }
      }
    """

    val expected =
      Problem("Fragment 'F' is not compatible with type 'Character?'", List((4, 11)))

    val res = AtomicMapping.compiler.compile(query)

    assertEquals(res, Result.Failure(NonEmptyChain(expected)))
  }

  test("invalid variable usage in fragment spread directive has location") {
    val query = """
      query ($v: Boolean) {
        character(id: "1000") {
          ...F @include(if: $v)
        }
      }
      fragment F on Character { name }
    """

    val expected = Problem(
      "Variable '$v' of type 'Boolean' is not compatible with argument 'if' of type 'Boolean!' in directive 'include'",
      List((4, 11)))

    // A value is supplied so that argument coercion succeeds and the usage rule is reached.
    val res = AtomicMapping.compiler.compile(query, untypedVars = Some(json"""{"v": true}"""))

    assertEquals(res, Result.Failure(NonEmptyChain(expected)))
  }

  test("undefined fragment has the locations of its spreads") {
    val query = """
      query {
        character(id: "1000") {
          ...A
          ...B
        }
      }
      fragment A on Character {
        ...B
      }
    """

    val expected = Problem("Fragment 'B' is undefined", List((5, 11), (9, 9)))

    val res = AtomicMapping.compiler.compile(query)

    assertEquals(res, Result.Failure(NonEmptyChain(expected)))
  }

  test("disabled introspection has a location") {
    val query = """
      query {
        character(id: "1000") {
          name
        }
        __schema {
          queryType { name }
        }
      }
    """

    val expected = Problem("Introspection is disabled", List((6, 9)))

    val res = AtomicMapping
      .compiler
      .compile(query, introspectionLevel = IntrospectionLevel.TypenameOnly)

    assertEquals(res, Result.Failure(NonEmptyChain(expected)))
  }

  test("invalid: leaf subselection set not empty (1)") {
    val query = """
      query {
        character(id: "1000") {
          name {
            __typename
          }
        }
      }
    """

    val expected = Problem(
      "Leaf field 'name' of Character must have an empty subselection set",
      List((4, 11)))

    val res = AtomicMapping.compiler.compile(query)

    assertEquals(res, Result.Failure(NonEmptyChain(expected)))
  }

  test("invalid: leaf subselection set not empty (2)") {
    val query = """
      query {
        character(id: "1000") {
          name {
            foo
          }
        }
      }
    """

    val expected = Problem(
      "Leaf field 'name' of Character must have an empty subselection set",
      List((4, 11)))

    val res = AtomicMapping.compiler.compile(query)

    assertEquals(res, Result.Failure(NonEmptyChain(expected)))
  }

  test("invalid: bogus field argument") {
    val query = """
      query {
        character(id: "1000", quux: 23) {
          name
        }
      }
    """

    val expected =
      Problem("Unknown argument(s) 'quux' in field character of type Query", List((3, 9)))

    val res = AtomicMapping.compiler.compile(query)

    assertEquals(res, Result.Failure(NonEmptyChain(expected)))
  }

  test("simple component elaborated query") {
    val query = """
      query {
        componenta {
          fielda1
          fielda2 {
            componentb {
              fieldb1
              fieldb2 {
                componentc {
                  fieldc1
                }
              }
            }
          }
        }
      }
    """

    val expected =
      Component(
        ComponentA,
        TrivialJoin,
        Select(
          "componenta",
          None,
          Select("fielda1", None, Empty, loc(4, 11)) ~
            Select(
              "fielda2",
              None,
              Component(
                ComponentB,
                TrivialJoin,
                Select(
                  "componentb",
                  None,
                  Select("fieldb1", None, Empty, loc(7, 15)) ~
                    Select(
                      "fieldb2",
                      None,
                      Component(
                        ComponentC,
                        TrivialJoin,
                        Select(
                          "componentc",
                          None,
                          Select("fieldc1", None, Empty, loc(10, 19)),
                          loc(9, 17))
                      ),
                      loc(8, 15)),
                  loc(6, 13)
                )
              ),
              loc(5, 11)
            ),
          loc(3, 9)
        )
      )

    val res = TestComposedMapping.compiler.compile(query)

    assertEquals(res.map(_.query), Result.Success(expected))
  }

  test("malformed query (1)") {
    val query =
      """|query {
         |  character(id: "1000" {
         |    name
         |  }
         |}""".stripMargin

    val expected =
      """|query {
         |  character(id: "1000" {
         |                       ^
         |expectation:
         |* must be char: ')'
         |    name
         |  }""".stripMargin

    val res = queryParser.parseText(query)

    assertEquals(res, Result.failure(expected))
  }

  test("malformed query (2)") {
    val query = ""

    val res = queryParser.parseText(query)

    assertEquals(res, Result.failure("At least one operation required"))
  }

  test("malformed query (3)") {
    val query =
      """|query {
         |  character(id: "1000") {
         |    name
         |  }""".stripMargin

    val expected =
      """|...
         |  character(id: "1000") {
         |    name
         |  }
         |   ^
         |expectation:
         |* must be char: '}'""".stripMargin

    val res = queryParser.parseText(query)
    // println(res.toProblems.toList.head.message)

    assertEquals(res, Result.failure(expected))
  }

  test("operations: at least one required") {
    val query = ""

    val expected = Problem("At least one operation required")

    val res = AtomicMapping.compiler.compile(query)

    assertEquals(res, Result.Failure(NonEmptyChain(expected)))
  }

  test("operations: name required to select from multiple") {
    val query =
      """|query Foo { character(id: "1000") { name } }
         |query Bar { character(id: "1001") { name } }
         |""".stripMargin

    val expected = Problem("Operation name required to select unique operation")

    val res = AtomicMapping.compiler.compile(query)

    assertEquals(res, Result.Failure(NonEmptyChain(expected)))
  }

  test("operations: query shorthand excludes multiple") {
    val query =
      """|query { character(id: "1000") { name } }
         |query Bar { character(id: "1001") { name } }
         |""".stripMargin

    val expected = Problem("Query shorthand cannot be combined with multiple operations")

    val res = AtomicMapping.compiler.compile(query, name = Some("Foo"))

    assertEquals(res, Result.Failure(NonEmptyChain(expected)))
  }

  test("operations: specified name doesn't exist") {
    val query =
      """|query Foo { character(id: "1000") { name } }
         |query Bar { character(id: "1001") { name } }
         |""".stripMargin

    val expected = Problem("No operation named 'Baz'")

    val res = AtomicMapping.compiler.compile(query, name = Some("Baz"))

    assertEquals(res, Result.Failure(NonEmptyChain(expected)))
  }

  test("operations: multiple with the specified name") {
    val query =
      """|query Foo { character(id: "1000") { name } }
         |query Foo { character(id: "1001") { name } }
         |""".stripMargin

    val expected = Problem("Multiple operations named 'Foo'")

    val res = AtomicMapping.compiler.compile(query, name = Some("Foo"))

    assertEquals(res, Result.Failure(NonEmptyChain(expected)))
  }
}

object AtomicMapping extends TestMapping {
  val schema =
    schema"""
      type Query {
        character(id: String!): Character
      }
      type Character {
        id: String!
        name: String
        friends: [Character!]
      }
    """

  val QueryType = schema.ref("Query")
  val CharacterType = schema.ref("Character")

  override val selectElaborator = SelectElaborator {
    case (QueryType, "character", List(Binding("id", StringValue(id)))) =>
      Elab.transformChild(child => Unique(Filter(Eql(CharacterType / "id", Const(id)), child)))
  }
}

object FailingSelectMapping extends TestMapping {
  import AtomicMapping.CharacterType

  val schema = AtomicMapping.schema

  override val selectElaborator = SelectElaborator {
    case (AtomicMapping.QueryType, "character", List(Binding("id", StringValue("bogus")))) =>
      Elab.transformChild(_ => Result.failure[Query]("Unknown character 'bogus'"))
    case (CharacterType, "friends", _) =>
      Elab.failure("friends is not available")
    case (CharacterType, "id", _) =>
      Elab.failure(Problem("id is not available", List((1, 1))))
  }
}

trait DummyComponent extends TestMapping {
  val schema = schema"type Query { dummy: Int }"
}

object ComponentA extends DummyComponent
object ComponentB extends DummyComponent
object ComponentC extends DummyComponent

object TestComposedMapping extends ComposedMapping[IO] {
  val schema =
    schema"""
      type Query {
        componenta: ComponentA!
      }
      type ComponentA {
        fielda1: String!
        fielda2: FieldA2
      }
      type FieldA2 {
        componentb: ComponentB
      }
      type ComponentB {
        fieldb1: String!
        fieldb2: FieldB2
      }
      type FieldB2 {
        componentc: ComponentC
      }
      type ComponentC {
        fieldc1: Int
      }
    """

  val QueryType = schema.ref("Query")
  val FieldA2Type = schema.ref("FieldA2")
  val FieldB2Type = schema.ref("FieldB2")

  override val typeMappings =
    List(
      ObjectMapping(
        tpe = QueryType,
        fieldMappings = List(
          Delegate("componenta", ComponentA)
        )
      ),
      ObjectMapping(
        tpe = FieldA2Type,
        fieldMappings = List(
          Delegate("componentb", ComponentB)
        )
      ),
      ObjectMapping(
        tpe = FieldB2Type,
        fieldMappings = List(
          Delegate("componentc", ComponentC)
        )
      )
    )
}
