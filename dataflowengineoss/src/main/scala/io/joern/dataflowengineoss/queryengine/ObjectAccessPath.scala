package io.joern.dataflowengineoss.queryengine

import io.joern.dataflowengineoss.queryengine.AccessPathUsage.toTrackedBaseAndAccessPathSimple
import io.shiftleft.codepropertygraph.generated.Operators
import io.shiftleft.codepropertygraph.generated.nodes.*
import io.shiftleft.semanticcpg.accesspath.{AccessPath, MatchResult, TrackedNamedVariable}
import io.shiftleft.semanticcpg.language.*
import io.shiftleft.semanticcpg.utils.MemberAccess

/** Object field access paths used to keep interprocedural object data flows field-sensitive. */
private[queryengine] object ObjectAccessPath {

  /** The field path through which `path` uses the object parameter it starts at. The path begins at the parameter and
    * continues towards the sink; the relevant read is the first access in the same method, before control leaves
    * through its return.
    */
  def readAccessPath(path: Vector[PathElement]): Option[AccessPath] = {
    path.headOption.flatMap {
      case PathElement(param: MethodParameterIn, _, _, _, _) =>
        path
          .drop(1)
          .takeWhile(element => !element.node.isInstanceOf[Return] && !element.node.isInstanceOf[MethodReturn])
          .flatMap { element =>
            element.node match {
              case call: Call if call.method == param.method && isBasedOnParameter(call, param) => accessPathOf(call)
              case _                                                                            => None
            }
          }
          .headOption
      case _ => None
    }
  }

  /** Express `readPath`, which is relative to a callee parameter, in the access-path frame of the call-site argument
    * `sink`. For example, when the argument is `h.config` and the callee reads `c.url`, the comparable path is
    * `config.url`. Returns `None` when the paths cannot be concatenated; callers should then keep the conservative
    * unfiltered behavior.
    */
  def accessPathInSinkFrame(readPath: AccessPath, sink: AstNode): Option[AccessPath] = {
    accessPathOf(sink) match {
      case None                   => Some(readPath)
      case Some(sinkArgumentPath) => sinkArgumentPath ++ readPath
    }
  }

  /** Whether a write of `writePath` can be the source of a read of `readPath`. Exact paths overlap, and so do paths
    * where one is a prefix of the other: a write to a container affects its elements, and a write to an element affects
    * its container. Variable accesses are treated as overlapping by `AccessPath.matchAndDiff`.
    */
  def accessPathsOverlap(writePath: AccessPath, readPath: AccessPath): Boolean = {
    writePath.matchAndDiff(readPath.elements)._1 != MatchResult.NO_MATCH
  }

  /** The non-empty access path read by a member access. */
  def accessPathOf(node: AstNode): Option[AccessPath] = {
    node match {
      case call: Call if MemberAccess.isGenericMemberAccessName(call.name) =>
        nonEmptyAccessPath(call)
      case _ => None
    }
  }

  /** The non-empty access path written by an assignment. */
  def writeAccessPathOf(node: AstNode): Option[AccessPath] = {
    node match {
      case call: Call if call.name == Operators.assignment =>
        call.argumentOption(1).flatMap(accessPathOf)
      case call: Call if MemberAccess.isGenericMemberAccessName(call.name) && isAssignmentTarget(call) =>
        nonEmptyAccessPath(call)
      case _ => None
    }
  }

  private def isBasedOnParameter(call: Call, param: MethodParameterIn): Boolean = {
    toTrackedBaseAndAccessPathSimple(call)._1 match {
      case TrackedNamedVariable(name) => name == param.name
      case _                          => false
    }
  }

  private def isAssignmentTarget(call: Call): Boolean = {
    call.astParentOption match {
      case Some(parent: Call) if parent.name == Operators.assignment => parent.argumentOption(1).contains(call)
      case _                                                         => false
    }
  }

  private def nonEmptyAccessPath(call: Call): Option[AccessPath] = {
    val accessPath = toTrackedBaseAndAccessPathSimple(call)._2
    Option.when(accessPath.elements.elements.nonEmpty)(accessPath)
  }
}
