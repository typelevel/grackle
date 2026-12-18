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

import cats.data.Chain
import cats.implicits._

/**
 * A summary of an operation or fragment definition.
 *
 * References are those of the definition's own body, at any depth. Fragment spreads are not
 * expanded.
 */
sealed trait DefinitionSummary {

  /**
   * The names variables used in field and directive arguments
   */
  def usedVariables: Set[String]

  /**
   * The names referenced fragment, with the source locations of their spreads
   */
  def fragmentSpreads: Map[String, List[(Int, Int)]]

  /**
   * The fields selected, in document order
   */
  def fields: List[FieldRef]
}

object DefinitionSummary {
  case class Operation(
      kind: OperationKind,
      name: Option[String],
      variables: List[VariableDef],
      usedVariables: Set[String],
      fragmentSpreads: Map[String, List[(Int, Int)]],
      fields: List[FieldRef],
      location: Option[(Int, Int)]
  ) extends DefinitionSummary

  case class Fragment(
      name: String,
      typeCondition: String,
      usedVariables: Set[String],
      fragmentSpreads: Map[String, List[(Int, Int)]],
      fields: List[FieldRef]
  ) extends DefinitionSummary

  private[grackle] def fromAst(defn: Ast.ExecutableDefinition): DefinitionSummary =
    defn match {
      case Ast.OperationDefinition.Operation(opType, nme, vds, dirs, sels, _, location) =>
        val (vars, spreads, fields) = selectionRefs(sels)
        Operation(
          OperationKind.fromAst(opType),
          nme.map(_.value),
          vds.map(VariableDef.fromAst),
          directiveRefs(dirs) ++ vars,
          spreads,
          fields.toList,
          location)

      case Ast.OperationDefinition.QueryShorthand(sels) =>
        val (vars, spreads, fields) = selectionRefs(sels)
        Operation(OperationKind.Query, None, Nil, vars, spreads, fields.toList, None)

      case Ast.FragmentDefinition(nme, tpe, dirs, sels, _) =>
        val (vars, spreads, fields) = selectionRefs(sels)
        Fragment(nme.value, tpe.name, directiveRefs(dirs) ++ vars, spreads, fields.toList)
    }

  private[grackle] def selectionRefs(sels: List[Ast.Selection])
      : (Set[String], Map[String, List[(Int, Int)]], Chain[FieldRef]) =
    sels.foldMap {
      case Ast.Selection.Field(alias, nme, args, dirs, child, location) =>
        val (vars, spreads, fields) = selectionRefs(child)
        (
          argumentRefs(args) ++ directiveRefs(dirs) ++ vars,
          spreads,
          FieldRef(alias.map(_.value), nme.value, location) +: fields)
      case Ast.Selection.FragmentSpread(nme, dirs, location) =>
        (directiveRefs(dirs), Map(nme.value -> location.toList), Chain.empty)
      case Ast.Selection.InlineFragment(_, dirs, child, _) =>
        val (vars, spreads, fields) = selectionRefs(child)
        (directiveRefs(dirs) ++ vars, spreads, fields)
    }

  private[grackle] def directiveRefs(dirs: List[Ast.Directive]): Set[String] =
    dirs.foldMap(dir => argumentRefs(dir.arguments))

  private[grackle] def argumentRefs(args: List[(Ast.Name, Ast.Value)]): Set[String] =
    args.foldMap { case (_, value) => valueRefs(value) }

  private[grackle] def valueRefs(value: Ast.Value): Set[String] =
    value match {
      case Ast.Value.Variable(nme) => Set(nme.value)
      case Ast.Value.ListValue(elems) => elems.foldMap(valueRefs)
      case Ast.Value.ObjectValue(fields) => fields.foldMap { case (_, v) => valueRefs(v) }
      case _ => Set.empty
    }
}

sealed trait OperationKind

object OperationKind {
  case object Query extends OperationKind
  case object Mutation extends OperationKind
  case object Subscription extends OperationKind

  private[grackle] def fromAst(opType: Ast.OperationType): OperationKind =
    opType match {
      case Ast.OperationType.Query => Query
      case Ast.OperationType.Mutation => Mutation
      case Ast.OperationType.Subscription => Subscription
    }
}

case class VariableDef(
    name: String,
    tpe: VariableType,
    hasDefault: Boolean,
    location: Option[(Int, Int)]
)

object VariableDef {
  private[grackle] def fromAst(vd: Ast.VariableDefinition): VariableDef =
    VariableDef(
      vd.name.value,
      VariableType.fromAst(vd.tpe),
      vd.defaultValue.isDefined,
      vd.location)
}

sealed trait VariableType {
  def nonNull: Boolean
  def nullable: VariableType
  def render: String
}

object VariableType {
  case class Named(name: String, nonNull: Boolean) extends VariableType {
    def nullable: VariableType = copy(nonNull = false)
    def render: String = if (nonNull) s"$name!" else name
  }

  case class ListOf(ofType: VariableType, nonNull: Boolean) extends VariableType {
    def nullable: VariableType = copy(nonNull = false)
    def render: String = if (nonNull) s"[${ofType.render}]!" else s"[${ofType.render}]"
  }

  private[grackle] def fromAst(tpe: Ast.Type): VariableType =
    tpe match {
      case Ast.Type.Named(nme) => Named(nme.value, false)
      case Ast.Type.List(elem) => ListOf(fromAst(elem), false)
      case Ast.Type.NonNull(Left(named)) => Named(named.name, true)
      case Ast.Type.NonNull(Right(list)) => ListOf(fromAst(list.ofType), true)
    }
}

case class FieldRef(
    alias: Option[String],
    name: String,
    location: Option[(Int, Int)]
) {
  def resultName: String = alias.getOrElse(name)
}
