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

import cats.data.NonEmptyChain

/**
 * A representation of an executable GraphQL document, suitable for schema-independent
 * validation.
 */
final case class ExecutableDocument(definitions: List[DefinitionSummary]) {

  /**
   * Checks this document against the schema-independent validation rules for variables and
   * fragments.
   *
   * Unused variables and fragments are reported as warnings, if `reportUnused`. All other
   * violations are failures.
   */
  def check(reportUnused: Boolean = true): Result[Unit] = {
    val ops = definitions.collect {
      case op: DefinitionSummary.Operation =>
        DocumentChecks.Operation(
          op.variables.map(v => (v.name, v.location)),
          (op.usedVariables, op.fragmentSpreads))
    }
    val frags = definitions.collect {
      case frag: DefinitionSummary.Fragment =>
        (frag.name, (frag.usedVariables, frag.fragmentSpreads))
    }

    if (ops.isEmpty) Result.failure("At least one operation required")
    else {
      val problems = DocumentChecks.checkVariablesAndFragments(ops, frags, reportUnused)
      NonEmptyChain.fromSeq(problems.map(_.merge)).fold(Result.unit) { ps =>
        if (problems.exists(_.isLeft)) Result.Failure(ps) else Result.Warning(ps, ())
      }
    }
  }
}

object ExecutableDocument {

  val defaultParser: GraphQLParser = GraphQLParser(GraphQLParser.defaultConfig)

  /**
   * Parses `text` to a summary of its operations and fragments, in document order.
   *
   * Only syntax errors are reported. Type system definitions are ignored.
   */
  def parse(text: String, parser: GraphQLParser = defaultParser): Result[ExecutableDocument] =
    parser.parseText(text).map { doc =>
      ExecutableDocument(
        doc.collect { case defn: Ast.ExecutableDefinition => DefinitionSummary.fromAst(defn) })
    }
}
