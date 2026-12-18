package io.joern.dataflowengineoss.queryengine

import io.joern.dataflowengineoss.queryengine.AccessPathUsage.toTrackedBaseAndAccessPathSimple
import io.shiftleft.codepropertygraph.generated.Operators
import io.shiftleft.codepropertygraph.generated.nodes.*
import io.shiftleft.semanticcpg.accesspath.{AccessPath, MatchResult}
import io.shiftleft.semanticcpg.language.*
import io.shiftleft.semanticcpg.utils.MemberAccess

/** Validates object field accesses across method boundaries in completed paths.
  *
  * The reaching-definition pass treats an object as a container of its fields. This is a useful over-approximation, but
  * on its own it allows a write such as `obj.val = x` to flow through `obj` into a callee that reads `this.safe`. When
  * the complete path contains both the write outside the callee and the read inside it, their access paths can be
  * compared: disjoint field names cannot form a realizable flow, while exact, nested and variable accesses can.
  */
private[queryengine] object ObjectAccessPathValidator {

  def hasDisjointAccess(path: Vector[PathElement]): Boolean = {
    path.sliding(4).exists {
      case Vector(write, _, PathElement(param: MethodParameterIn, _, _, _, _), read) =>
        read.node match {
          case readCall: Call if readCall.method == param.method =>
            (accessPathOf(write.node), accessPathOf(readCall)) match {
              case (Some(writePath), Some(readPath)) => !accessPathsOverlap(writePath, readPath)
              case _                                 => false
            }
          case _ => false
        }
      case _ => false
    }
  }

  private[queryengine] def accessPathsOverlap(writePath: AccessPath, readPath: AccessPath): Boolean = {
    writePath.matchAndDiff(readPath.elements)._1 != MatchResult.NO_MATCH
  }

  private def accessPathOf(node: AstNode): Option[AccessPath] = {
    node match {
      case call: Call if MemberAccess.isGenericMemberAccessName(call.name) =>
        nonEmptyAccessPath(call)
      case call: Call if call.name == Operators.assignment =>
        call.argumentOption(1).flatMap(accessPathOf)
      case _ => None
    }
  }

  private def nonEmptyAccessPath(call: Call): Option[AccessPath] = {
    val accessPath = toTrackedBaseAndAccessPathSimple(call)._2
    Option.when(accessPath.elements.elements.nonEmpty)(accessPath)
  }
}
