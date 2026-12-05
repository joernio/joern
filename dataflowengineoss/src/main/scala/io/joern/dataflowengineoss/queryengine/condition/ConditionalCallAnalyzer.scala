package io.joern.dataflowengineoss.queryengine.condition

import io.shiftleft.codepropertygraph.generated.{ControlStructureTypes, DispatchTypes, Operators}
import io.shiftleft.codepropertygraph.generated.nodes.*
import io.shiftleft.semanticcpg.language.*

import scala.collection.mutable

/** One path from a method entry to a call that matched a target [[CallRule]] under the supplied initial conditions.
  *
  * @param root
  *   the method whose CFG was walked
  * @param target
  *   the matching call (the "bad call")
  * @param path
  *   CFG nodes from the method's first successor through `target`, in visit order
  */
final case class ConditionalCallResult(root: Method, target: Call, path: List[CfgNode])

private final case class SwitchPruneInfo(cases: List[(JumpTarget, Option[Expression])], hasDefault: Boolean)

/** CFG walker that finds calls matching `targetCalls` which remain reachable after seeding parameters, pruning `if` /
  * `switch` branches when the discriminant is known, and optionally descending into static callees.
  *
  * @param root
  *   entry method (reported on every [[ConditionalCallResult]])
  * @param initialConditions
  *   known integer values of incoming parameters for the entry method
  * @param targetCalls
  *   rules identifying the "bad calls" to report
  * @param hardStops
  *   rules identifying known dead ends (`panic`, `exit`, …)
  * @param maxCallDepth
  *   how many nested callee bodies to explore (entry method counts as one level)
  */
class ConditionalCallAnalyzer(
  root: Method,
  initialConditions: Map[MethodParameterIn, BigInt],
  targetCalls: Vector[CallRule],
  hardStops: Vector[CallRule],
  maxCallDepth: Int = 6
) {

  def analyze(): Vector[ConditionalCallResult] =
    walkMethod(
      method = root,
      conditions = initialConditions,
      pathPrefix = Nil,
      callStack = Set(root.id),
      depthRemaining = maxCallDepth
    )

  private def walkMethod(
    method: Method,
    conditions: Map[MethodParameterIn, BigInt],
    pathPrefix: List[CfgNode],
    callStack: Set[Long],
    depthRemaining: Int
  ): Vector[ConditionalCallResult] = {
    val state        = conditions.map { case (param, value) => param.name -> value }
    val branchBodies = branchBodiesFor(method)
    val switchByCond = switchPruneFor(method)
    val results      = mutable.ArrayBuffer.empty[ConditionalCallResult]
    val visited      = mutable.HashSet.empty[Long]
    val queue        = mutable.Queue.empty[(CfgNode, List[CfgNode])]

    def enqueue(node: CfgNode, path: List[CfgNode]): Unit = {
      if (visited.add(node.id)) queue.enqueue((node, path))
    }

    def successors(node: CfgNode): Iterator[CfgNode] = {
      val next = node.cfgNext
      node match {
        case call: Call if branchBodies.contains(call.id) =>
          evalGuard(call, state) match {
            case Some(true) =>
              val falseIds = branchBodies(call.id)._2
              next.filterNot(successor => falseIds.contains(successor.id))
            case Some(false) =>
              val trueIds = branchBodies(call.id)._1
              next.filterNot(successor => trueIds.contains(successor.id))
            case None =>
              next
          }
        case condNode if switchByCond.contains(condNode.id) =>
          filterSwitchSuccessors(condNode, next, switchByCond(condNode.id), state)
        case _ => next
      }
    }

    def descendIntoCallee(call: Call, localPath: List[CfgNode]): Unit = {
      if (depthRemaining <= 1 || !isDescendableCall(call)) return
      implicit val resolver: ICallResolver = NoResolve
      call.callee.foreach { callee =>
        if (callee.isExternal || callStack.contains(callee.id)) ()
        else {
          val seed       = seedCalleeConditions(callee, call, state)
          val callPrefix = pathPrefix ++ localPath
          val nested     = walkMethod(
            method = callee,
            conditions = seed,
            pathPrefix = callPrefix,
            callStack = callStack + callee.id,
            depthRemaining = depthRemaining - 1
          )
          results ++= nested
        }
      }
    }

    method.cfgNext.foreach(entry => enqueue(entry, List(entry)))

    while (queue.nonEmpty) {
      val (node, path) = queue.dequeue()
      node match {
        case call: Call if hardStops.exists(_.matches(call)) =>
        case call: Call                                      =>
          if (targetCalls.exists(_.matches(call))) {
            results += ConditionalCallResult(root, call, pathPrefix ++ path)
          }
          successors(call).foreach(succ => enqueue(succ, path :+ succ))
          descendIntoCallee(call, path)
        case other =>
          successors(other).foreach(succ => enqueue(succ, path :+ succ))
      }
    }
    results.toVector
  }

  private def isDescendableCall(call: Call): Boolean =
    call.dispatchType != DispatchTypes.INLINED && !call.name.startsWith("<")

  private def seedCalleeConditions(
    callee: Method,
    callSite: Call,
    callerState: Map[String, BigInt]
  ): Map[MethodParameterIn, BigInt] =
    callee.parameter.l.flatMap { param =>
      callSite.argumentOption(param.index).flatMap(expr => evalExpr(expr, callerState)).map(param -> _)
    }.toMap

  private def branchBodiesFor(method: Method): Map[Long, (Set[Long], Set[Long])] =
    method.controlStructure
      .filter(_.controlStructureType == ControlStructureTypes.IF)
      .flatMap { cs =>
        val trueIds  = Iterator.single(cs).whenTrue.ast.collectAll[CfgNode].id.toSet
        val falseIds = Iterator.single(cs).whenFalse.ast.collectAll[CfgNode].id.toSet
        Iterator.single(cs).condition.collectAll[Call].map(cond => cond.id -> (trueIds, falseIds))
      }
      .toMap

  private def switchPruneFor(method: Method): Map[Long, SwitchPruneInfo] =
    method.controlStructure
      .filter(_.controlStructureType == ControlStructureTypes.SWITCH)
      .flatMap { cs =>
        val caseEntries = mutable.ListBuffer.empty[(JumpTarget, Option[Expression])]
        var hasDefault  = false
        cs.whenTrue.headOption.foreach { body =>
          val children = body.astChildren.l.sortBy(_.order)
          var idx      = 0
          while (idx < children.length) {
            children(idx) match {
              case jt: JumpTarget =>
                if (jt.name == "default") {
                  hasDefault = true
                  caseEntries += (jt -> None)
                  idx += 1
                } else {
                  val labelExpr = children.lift(idx + 1).collect {
                    case expr: Expression if !expr.isInstanceOf[JumpTarget] => expr
                  }
                  caseEntries += (jt -> labelExpr)
                  idx += (if (labelExpr.isDefined) 2 else 1)
                }
              case _ =>
                idx += 1
            }
          }
        }
        val info = SwitchPruneInfo(caseEntries.toList, hasDefault)
        cs.condition.collectAll[CfgNode].map(cond => cond.id -> info)
      }
      .toMap

  private def filterSwitchSuccessors(
    condNode: CfgNode,
    next: Iterator[CfgNode],
    info: SwitchPruneInfo,
    state: Map[String, BigInt]
  ): Iterator[CfgNode] =
    condNode match {
      case expr: Expression =>
        evalExpr(expr, state) match {
          case None        => next
          case Some(value) =>
            var anyUnknown = false
            val matchedIds = mutable.Set.empty[Long]
            info.cases.foreach { case (jt, labelExpr) =>
              labelExpr match {
                case None        =>
                case Some(label) =>
                  evalExpr(label, state) match {
                    case None                            => anyUnknown = true
                    case Some(labelV) if labelV == value => matchedIds += jt.id
                    case Some(_)                         =>
                  }
              }
            }
            if (anyUnknown) next
            else if (matchedIds.nonEmpty) {
              next.filter {
                case jt: JumpTarget => matchedIds.contains(jt.id)
                case _              => false
              }
            } else if (info.hasDefault) {
              next.filter {
                case jt: JumpTarget => jt.name == "default"
                case _              => false
              }
            } else {
              next.filterNot(_.isInstanceOf[JumpTarget])
            }
        }
      case _ => next
    }

  private def evalGuard(call: Call, state: Map[String, BigInt]): Option[Boolean] = {
    if (call.name != Operators.equals && call.name != Operators.notEquals) return None
    val lhs = call.argumentOption(1).flatMap(evalExpr(_, state))
    val rhs = call.argumentOption(2).flatMap(evalExpr(_, state))
    (lhs, rhs) match {
      case (Some(l), Some(r)) =>
        val eq = l == r
        Some(if (call.name == Operators.equals) eq else !eq)
      case _ => None
    }
  }

  private def evalExpr(expr: Expression, state: Map[String, BigInt]): Option[BigInt] = expr match {
    case id: Identifier =>
      state.get(id.name)
    case lit: Literal =>
      CallRule.parseNumericLiteral(lit.code)
    case call: Call if call.dispatchType == DispatchTypes.INLINED =>
      call.macroExpansion.collectFirst { case lit: Literal => CallRule.parseNumericLiteral(lit.code) }.flatten
    case _ => None
  }

}
