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
import io.circe.Json
import io.circe.literal._
import munit.CatsEffectSuite

import grackle._
import grackle.Query._
import grackle.Value._
import grackle.syntax._

final class VariablesSuite extends CatsEffectSuite {
  test("simple variables query") {
    val query = """
      query getZuckProfile($devicePicSize: Int) {
        user(id: 4) {
          id
          name
          profilePic(size: $devicePicSize)
        }
      }
    """

    val variables = json"""
      {
        "devicePicSize": 60
      }
    """

    val expected =
      UntypedSelect(
        "user",
        None,
        List(Binding("id", IDValue("4"))),
        Nil,
        Group(
          List(
            UntypedSelect("id", None, Nil, Nil, Empty),
            UntypedSelect("name", None, Nil, Nil, Empty),
            UntypedSelect("profilePic", None, List(Binding("size", IntValue(60))), Nil, Empty)
          ))
      )

    val compiled = VariablesMapping.compiler.compile(query, untypedVars = Some(variables))

    assertEquals(compiled.map(_.query), Result.Success(expected))
  }

  test("list variable query") {
    val query = """
      query getProfile($ids: [ID!]!) {
        users(ids: $ids) {
          name
        }
      }
    """

    val variables = json"""
      {
        "ids": [1, 2, 3]
      }
    """

    val expected =
      UntypedSelect(
        "users",
        None,
        List(Binding("ids", ListValue(List(IDValue("1"), IDValue("2"), IDValue("3"))))),
        Nil,
        UntypedSelect("name", None, Nil, Nil, Empty)
      )

    val compiled = VariablesMapping.compiler.compile(query, untypedVars = Some(variables))

    assertEquals(compiled.map(_.query), Result.Success(expected))
  }

  test("enum variable query") {
    val query = """
      query getUserType($userType: UserType!) {
        usersByType(userType: $userType) {
          name
        }
      }
    """

    val variables = json"""
      {
        "userType": "ADMIN"
      }
    """

    val expected =
      UntypedSelect(
        "usersByType",
        None,
        List(Binding("userType", EnumValue("ADMIN"))),
        Nil,
        UntypedSelect("name", None, Nil, Nil, Empty)
      )

    val compiled = VariablesMapping.compiler.compile(query, untypedVars = Some(variables))

    assertEquals(compiled.map(_.query), Result.Success(expected))
  }

  test("scalar variable query") {
    val query = """
      query getLoggedInByDate($date: Date!) {
        usersLoggedInByDate(date: $date) {
          name
        }
      }
    """

    val variables = json"""
      {
        "date": "2021-02-22"
      }
    """

    val expected =
      UntypedSelect(
        "usersLoggedInByDate",
        None,
        List(Binding("date", StringValue("2021-02-22"))),
        Nil,
        UntypedSelect("name", None, Nil, Nil, Empty)
      )

    val compiled = VariablesMapping.compiler.compile(query, untypedVars = Some(variables))

    assertEquals(compiled.map(_.query), Result.Success(expected))
  }

  test("scalar variable query bigdecimal") {
    val query = """
      query queryWithBigDecimal($input: BigDecimal!) {
        queryWithBigDecimal(input: $input) {
          name
        }
      }
    """

    val variables = json"""
      {
        "input": 2021
      }
    """

    val expected =
      UntypedSelect(
        "queryWithBigDecimal",
        None,
        List(Binding("input", IntValue(2021))),
        Nil,
        UntypedSelect("name", None, Nil, Nil, Empty)
      )

    val compiled = VariablesMapping.compiler.compile(query, untypedVars = Some(variables))

    assertEquals(compiled.map(_.query), Result.Success(expected))
  }

  test("object variable query") {
    val query = """
      query doSearch($pattern: Pattern!) {
        search(pattern: $pattern) {
          name
          id
        }
      }
    """

    val variables = json"""
      {
        "pattern": {
          "name": "Foo",
          "age": 23,
          "id": 123
        }
      }
    """

    val expected =
      UntypedSelect(
        "search",
        None,
        List(
          Binding(
            "pattern",
            ObjectValue(
              List(
                ("name", StringValue("Foo")),
                ("age", IntValue(23)),
                ("id", IDValue("123")),
                ("userType", AbsentValue),
                ("date", AbsentValue)
              ))
          )),
        Nil,
        Group(
          List(
            UntypedSelect("name", None, Nil, Nil, Empty),
            UntypedSelect("id", None, Nil, Nil, Empty)
          ))
      )

    val compiled = VariablesMapping.compiler.compile(query, untypedVars = Some(variables))

    assertEquals(compiled.map(_.query), Result.Success(expected))
  }

  test("invalid: bogus input object field") {
    val query = """
      query doSearch($pattern: Pattern!) {
        search(pattern: $pattern) {
          name
          id
        }
      }
    """

    val variables = json"""
      {
        "pattern": {
          "name": "Foo",
          "age": 23,
          "id": 123,
          "quux": 23
        }
      }
    """

    val expected = Problem(
      "Unknown field(s) 'quux' in input object value of type Pattern in variable values")

    val compiled = VariablesMapping.compiler.compile(query, untypedVars = Some(variables))

    assertEquals(compiled.map(_.query), Result.Failure(NonEmptyChain.one(expected)))
  }

  test("variable within list query") {
    val query = """
      query getProfile($id: ID!) {
        users(ids: [1, $id, 3]) {
          name
        }
      }
    """

    val variables = json"""
      {
        "id": 2
      }
    """

    val expected =
      UntypedSelect(
        "users",
        None,
        List(Binding("ids", ListValue(List(IDValue("1"), IDValue("2"), IDValue("3"))))),
        Nil,
        UntypedSelect("name", None, Nil, Nil, Empty)
      )

    val compiled = VariablesMapping.compiler.compile(query, untypedVars = Some(variables))

    assertEquals(compiled.map(_.query), Result.Success(expected))
  }

  test("simple variable within an object query") {
    val query = """
      query doSearch($age: Int) {
        search(pattern: { name: "Foo", age: $age, id: 123} ) {
          name
          id
        }
      }
    """

    val variables = json"""
      {
        "age": 23
      }
    """

    val expected =
      UntypedSelect(
        "search",
        None,
        List(
          Binding(
            "pattern",
            ObjectValue(
              List(
                ("name", StringValue("Foo")),
                ("age", IntValue(23)),
                ("id", IDValue("123")),
                ("userType", AbsentValue),
                ("date", AbsentValue)
              ))
          )),
        Nil,
        Group(
          List(
            UntypedSelect("name", None, Nil, Nil, Empty),
            UntypedSelect("id", None, Nil, Nil, Empty)
          ))
      )

    val compiled = VariablesMapping.compiler.compile(query, untypedVars = Some(variables))

    assertEquals(compiled.map(_.query), Result.Success(expected))
  }

  test("enum variable within an object query") {
    val query = """
      query doSearch($userType: UserType) {
        search(pattern: { name: "Foo", age: 23, id: 123, userType: $userType} ) {
          name
          id
        }
      }
    """

    val variables = json"""
      {
        "userType": "ADMIN"
      }
    """

    val expected =
      UntypedSelect(
        "search",
        None,
        List(
          Binding(
            "pattern",
            ObjectValue(
              List(
                ("name", StringValue("Foo")),
                ("age", IntValue(23)),
                ("id", IDValue("123")),
                ("userType", EnumValue("ADMIN")),
                ("date", AbsentValue)
              ))
          )),
        Nil,
        Group(
          List(
            UntypedSelect("name", None, Nil, Nil, Empty),
            UntypedSelect("id", None, Nil, Nil, Empty)
          ))
      )

    val compiled = VariablesMapping.compiler.compile(query, untypedVars = Some(variables))

    assertEquals(compiled.map(_.query), Result.Success(expected))
  }

  test("scalar variable within an object query") {
    val query = """
      query doSearch($date: Date) {
        search(pattern: { name: "Foo", age: 23, id: 123, date: $date} ) {
          name
          id
        }
      }
    """

    val variables = json"""
      {
        "date": "2021-02-22"
      }
    """

    val expected =
      UntypedSelect(
        "search",
        None,
        List(
          Binding(
            "pattern",
            ObjectValue(
              List(
                ("name", StringValue("Foo")),
                ("age", IntValue(23)),
                ("id", IDValue("123")),
                ("userType", AbsentValue),
                ("date", StringValue("2021-02-22"))
              ))
          )),
        Nil,
        Group(
          List(
            UntypedSelect("name", None, Nil, Nil, Empty),
            UntypedSelect("id", None, Nil, Nil, Empty)
          ))
      )

    val compiled = VariablesMapping.compiler.compile(query, untypedVars = Some(variables))

    assertEquals(compiled.map(_.query), Result.Success(expected))
  }

  test("variables in directive argument") {
    val query = """
      query getZuckProfile($skipName: Boolean!) {
        user(id: 4) {
          id
          name @skip(if: $skipName)
        }
      }
    """

    val variables = json"""
      {
        "skipName": true
      }
    """

    val expected =
      UntypedSelect(
        "user",
        None,
        List(Binding("id", IDValue("4"))),
        Nil,
        UntypedSelect("id", None, Nil, Nil, Empty)
      )

    val compiled = VariablesMapping.compiler.compile(query, untypedVars = Some(variables))

    assertEquals(compiled.map(_.query), Result.Success(expected))
  }

  test("variable not defined (1)") {
    val query = """
      query getZuckProfile {
        user(id: 4) {
          id
          name
          profilePic(size: $devicePicSize)
        }
      }
    """

    val compiled = VariablesMapping.compiler.compile(query)

    val expected = Result.failure("Variable 'devicePicSize' is undefined")

    assertEquals(compiled, expected)
  }

  test("variable declared but not provided is treated as absent") {
    val query = """
      query getZuckProfile($devicePicSize: Int) {
        user(id: 4) {
          id
          name
          profilePic(size: $devicePicSize)
        }
      }
    """

    val expected =
      UntypedSelect(
        "user",
        None,
        List(Binding("id", IDValue("4"))),
        Nil,
        Group(
          List(
            UntypedSelect("id", None, Nil, Nil, Empty),
            UntypedSelect("name", None, Nil, Nil, Empty),
            UntypedSelect("profilePic", None, List(Binding("size", AbsentValue)), Nil, Empty)
          ))
      )

    val compiled = VariablesMapping.compiler.compile(query)

    assertEquals(compiled.map(_.query), Result.Success(expected))
  }

  test("variable not defined (3)") {
    val query = """
      query getZuckProfile($skipPic: Boolean) {
        user(id: 4) {
          id
          name
          profilePic(size: $devicePicSize) @skip(if: $skipPic)
        }
      }
    """

    val expected = Result.failure("Variable 'devicePicSize' is undefined")

    val compiled = VariablesMapping.compiler.compile(query)

    assertEquals(compiled.map(_.query), expected)
  }

  test("variable not defined (4)") {
    val query = """
      query getZuckProfile {
        user(id: 4) {
          id
          name @skip(if: $skipName)
        }
      }
    """

    val expected = Result.failure("Variable 'skipName' is undefined")

    val compiled = VariablesMapping.compiler.compile(query)

    assertEquals(compiled.map(_.query), expected)
  }

  test("variable not defined (5)") {
    val query = """
      query getZuckProfile($skipName: Boolean) {
        user(id: 4) {
          id
          name @skip(if: $skipName)
        }
      }
    """

    val expected = Result.failure(
      Problem("Expected Boolean found 'null' for 'if' in directive skip", List((5, 11))))

    val compiled = VariablesMapping.compiler.compile(query)

    assertEquals(compiled.map(_.query), expected)
  }

  test("variable unused (1)") {
    val query = """
      query getZuckProfile($devicePicSize: Int) {
        user(id: 4) {
          id
          name
        }
      }
    """

    val compiled = VariablesMapping.compiler.compile(query)

    val expected = Result.failure(Problem("Variable 'devicePicSize' is unused", List((2, 28))))

    assertEquals(compiled, expected)
  }

  test("variables used only in the directives of a definition") {
    val query = """
      query Q($a: Boolean!, $b: Boolean!) @dir(if: $a) {
        ...F
      }
      fragment F on Query @dir(if: $b) {
        user(id: 4) {
          id
        }
      }
    """

    val problems =
      VariablesMapping.queryParser.parseText(query).map {
        case (ops, frags) =>
          VariablesMapping
            .compiler
            .validateVariablesAndFragments(ops, frags, reportUnused = true)
      }

    assertEquals(problems, Result.success(Nil))
  }

  test("variable undefined in the directives of an operation") {
    val query = """
      query Q @dir(if: $a) {
        user(id: 4) {
          id
        }
      }
    """

    val compiled = VariablesMapping.compiler.compile(query)

    assertEquals(compiled, Result.failure(Problem("Variable 'a' is undefined")))
  }

  test("variable unused (2)") {
    val query = """
      query getZuckProfile($devicePicSize: Int) {
        user(id: 4) {
          id
          name
        }
      }
    """

    val compiled = VariablesMapping.compiler.compile(query, reportUnused = false)

    val expected =
      Operation(
        UntypedSelect(
          "user",
          None,
          List(Binding("id", IDValue("4"))),
          Nil,
          Group(
            List(
              UntypedSelect("id", None, Nil, Nil, Empty),
              UntypedSelect("name", None, Nil, Nil, Empty)
            )
          )
        ),
        VariablesMapping.QueryType,
        Nil
      )

    assertEquals(compiled, Result.success(expected))
  }

  test("multiple variables used in one input object are all detected as used") {
    val query = """
      query doSearch($name: String, $age: Int, $id: ID) {
        search(pattern: { name: $name, age: $age, id: $id }) {
          name
          id
        }
      }
    """

    val variables = json"""
      {
        "name": "Foo",
        "age": 23,
        "id": "123"
      }
    """

    val compiled = VariablesMapping.compiler.compile(query, untypedVars = Some(variables))

    assertEquals(compiled.toProblems.toList, List.empty[Problem])
  }

  test("variable in input value should be seen as 'used'") {
    val query = """
      query getZuckProfile($x: String) {
        search(
          pattern: {
            name: $x
          }
        ) {
          id
        }
      }
    """

    val compiled = VariablesMapping.compiler.compile(query)

    assertEquals(compiled.toProblems.toList, List.empty[Problem])
  }

  test("variable default applies when no variables are supplied") {
    val query = """
      query getZuckProfile($devicePicSize: Int = 60) {
        user(id: 4) {
          profilePic(size: $devicePicSize)
        }
      }
    """

    val expected =
      UntypedSelect(
        "user",
        None,
        List(Binding("id", IDValue("4"))),
        Nil,
        UntypedSelect("profilePic", None, List(Binding("size", IntValue(60))), Nil, Empty)
      )

    val compiled = VariablesMapping.compiler.compile(query)

    assertEquals(compiled.map(_.query), Result.Success(expected))
  }

  test("variable in input value with explicit empty variables object") {
    val query = """
      query getZuckProfile($x: String) {
        search(
          pattern: {
            name: $x
          }
        ) {
          id
        }
      }
    """

    val compiled =
      VariablesMapping
        .compiler
        .compile(query, reportUnused = false, untypedVars = Some(json"{}"))

    assertEquals(compiled.toProblems.toList, List.empty[Problem])
  }

  test("non-nullable variable with no value provided is an error") {
    val query = """
      query getZuckProfile($x: Int!) {
        user(id: 4) {
          profilePic(size: $x)
        }
      }
    """

    val compiled = VariablesMapping.compiler.compile(query)

    val expected = Result.failure("Value of type Int required for 'x' in variable values")

    assertEquals(compiled.map(_.query), expected)
  }

  test("oneOf variables") {
    val query = """
      query oneOfTest($input: OneOfInObj!) {
        oneOfTest(input: $input)
      }
    """

    val variables = json"""
      {
        "input": {
          "b": true
        }
      }
    """

    val expected =
      UntypedSelect(
        "oneOfTest",
        None,
        List(
          Binding(
            "input",
            ObjectValue(
              List(
                ("a", AbsentValue),
                ("b", BooleanValue(true)),
                ("c", AbsentValue)
              ))
          )),
        Nil,
        Empty
      )

    val compiled = VariablesMapping.compiler.compile(query, untypedVars = Some(variables))

    assertEquals(compiled.map(_.query), Result.Success(expected))
  }

  test("oneOf variables invalid (multiple fields)") {
    val query = """
      query oneOfTest($input: OneOfInObj!) {
        oneOfTest(input: $input)
      }
    """
    val variables = json"""
      {
        "input": {
          "a": 23,
          "b": true
        }
      }
    """

    val expected = Problem(
      "Exactly one key must be specified for oneOf input object OneOfInObj in field 'oneOfTest' of type 'Query', but found 'a', 'b'",
      List((3, 9)))
    val compiled = VariablesMapping.compiler.compile(query, untypedVars = Some(variables))
    assertEquals(compiled.map(_.query), Result.Failure(NonEmptyChain.one(expected)))
  }

  test("oneOf variables invalid (null value)") {
    val query = """
      query oneOfTest($input: OneOfInObj!) {
        oneOfTest(input: $input)
      }
    """
    val variables = json"""
      {
        "input": {
          "a": null
        }
      }
    """

    val expected = Problem(
      "Value for member field 'a' must be non-null for OneOfInObj in field 'oneOfTest' of type 'Query'",
      List((3, 9)))
    val compiled = VariablesMapping.compiler.compile(query, untypedVars = Some(variables))
    assertEquals(compiled.map(_.query), Result.Failure(NonEmptyChain.one(expected)))
  }

  test("oneOf variables invalid (absent value)") {
    val query = """
      query oneOfTest($input: OneOfInObj!) {
        oneOfTest(input: $input)
      }
    """
    val variables = json"""
      { "input": { } }
    """

    val expected = Problem(
      "Exactly one key must be specified for oneOf input object OneOfInObj in field 'oneOfTest' of type 'Query'",
      List((3, 9)))
    val compiled = VariablesMapping.compiler.compile(query, untypedVars = Some(variables))
    assertEquals(compiled.map(_.query), Result.Failure(NonEmptyChain.one(expected)))
  }

  test("oneOf variables invalid (null and another field)") {
    val query = """
      query oneOfTest($input: OneOfInObj!) {
        oneOfTest(input: $input)
      }
    """
    val variables = json"""
      {
        "input": {
          "a": null,
          "b": true
        }
      }
    """

    val expected = Problem(
      "Exactly one key must be specified for oneOf input object OneOfInObj in field 'oneOfTest' of type 'Query', but found 'a', 'b'",
      List((3, 9)))
    val compiled = VariablesMapping.compiler.compile(query, untypedVars = Some(variables))
    assertEquals(compiled.map(_.query), Result.Failure(NonEmptyChain.one(expected)))
  }

  test("oneOf variables invalid (mix of fields and variables)") {
    val query = """
      query oneOfTest($a: Int) {
        oneOfTest(input: { a: $a, b: true })
      }
      """
    val variables = json"""
      { "a": 23 }
    """

    val expected = Problem(
      "Exactly one key must be specified for oneOf input object OneOfInObj in field 'oneOfTest' of type 'Query', but found 'a', 'b'",
      List((3, 9)))
    val compiled = VariablesMapping.compiler.compile(query, untypedVars = Some(variables))
    assertEquals(compiled.map(_.query), Result.Failure(NonEmptyChain.one(expected)))
  }

  def nestedNode(depth: Int): Json =
    (1 until depth).foldLeft(Json.obj())((acc, _) => Json.obj("child" -> acc))

  def problems(res: Result[Operation]): List[String] =
    res.toProblems.toList.map(_.message)

  test("variable value at the maximum input value depth") {
    val query = "query ($n: Node) { tree(node: $n) }"
    val limit = GraphQLParser.defaultConfig.maxInputValueDepth

    assert(
      VariablesMapping
        .compiler
        .compile(query, untypedVars = Some(Json.obj("n" -> nestedNode(limit))))
        .hasValue)
    assertEquals(
      problems(
        VariablesMapping
          .compiler
          .compile(query, untypedVars = Some(Json.obj("n" -> nestedNode(limit + 1))))),
      List(s"Value of variable 'n' exceeds the maximum input value depth of $limit")
    )
  }

  test("deeply nested variable value") {
    val query = "query ($n: Node) { tree(node: $n) }"

    assertEquals(
      problems(
        VariablesMapping
          .compiler
          .compile(query, untypedVars = Some(Json.obj("n" -> nestedNode(100000))))),
      List("Value of variable 'n' exceeds the maximum input value depth of 5")
    )
  }

  test("variable value in an error message is abbreviated") {
    val query = "query ($l: [[Int]]) { nestedList(values: $l) }"

    // A value deeper than its type is reported compactly
    assertEquals(
      problems(
        VariablesMapping
          .compiler
          .compile(query, untypedVars = Some(json"""{ "l": [[[[1]]]] }"""))),
      List("Expected Int found '[[1]]' for 'l' in variable values")
    )

    // A large value is truncated. The value found where an Int is expected is `[[1, ..., 10000]]`
    val ints = Json.fromValues((1 to 10000).map(Json.fromInt))
    val large = Json.obj("l" -> Json.arr(Json.arr(Json.arr(ints))))
    val found = Json.arr(ints).noSpaces.take(100)
    assertEquals(
      problems(VariablesMapping.compiler.compile(query, untypedVars = Some(large))),
      List(s"Expected Int found '$found...' for 'l' in variable values")
    )
  }

  test("unknown input object fields in an error message are abbreviated") {
    val query = "query ($pattern: Pattern!) { search(pattern: $pattern) { id } }"

    val names = (1 to 1000).map(i => s"f$i")
    val variables = Json.obj("pattern" -> Json.obj(names.map(_ -> Json.fromInt(1)): _*))
    val unknown = names.map(n => s"'$n'").mkString(", ").take(100)
    assertEquals(
      problems(VariablesMapping.compiler.compile(query, untypedVars = Some(variables))),
      List(
        s"Unknown field(s) $unknown... in input object value of type Pattern in variable values")
    )
  }
}

object VariablesMapping extends TestMapping {
  val schema =
    schema"""
      type Query {
        user(id: ID!): User!
        users(ids: [ID!]!): [User!]!
        search(pattern: Pattern!): [User!]!
        usersByType(userType: UserType!): [User!]!
        usersLoggedInByDate(date: Date!): [User!]!
        queryWithBigDecimal(input: BigDecimal!): [User!]!
        oneOfTest(input: OneOfInObj!): String!
        tree(node: Node): String!
        nestedList(values: [[Int]]): String!
      }
      type User {
        id: String!
        name: String!
        profilePic(size: Int): String!
      }
      input Pattern {
        name: String
        age: Int
        id: ID
        userType: UserType
        date: Date
      }
      input Node {
        child: Node
      }
      input OneOfInObj @oneOf {
        a: Int
        b: Boolean
        c: String
      }
      enum UserType {
        ADMIN
        NORMAL
      }
      scalar Date
      scalar BigDecimal
    """

  val QueryType = schema.ref("Query").dealias

  override val selectElaborator = PreserveArgsElaborator
}
