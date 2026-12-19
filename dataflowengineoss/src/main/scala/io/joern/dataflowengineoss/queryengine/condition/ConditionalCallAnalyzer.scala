package io.joern.dataflowengineoss.queryengine.condition

import io.shiftleft.codepropertygraph.generated.{ControlStructureTypes, DispatchTypes, Operators}
import io.shiftleft.codepropertygraph.generated.neighboraccessors.Lang.*
import io.shiftleft.codepropertygraph.generated.nodes.*
import io.shiftleft.semanticcpg.language.*
import io.shiftleft.semanticcpg.language.operatorextension.allAssignmentTypes

import scala.collection.mutable

/** One path from a method entry to a call that matched a target [[CallRule]] under the supplied initial conditions.
  *
  * @param root
  *   the method whose CFG was walked
  * @param target
  *   the matching call (the "bad call")
  * @param path
  *   interprocedural call chain from an entry-method call site through nested callees to `target`, in visit order
  */
final case class ConditionalCallResult(root: Method, target: Call, path: List[CfgNode])

private final case class RelativeHit(target: Call, relativePath: Vector[Call])

private final case class SwitchPruneInfo(cases: List[(JumpTarget, Option[Expression])], hasDefault: Boolean)

private final case class MethodStructure(
  branchBodies: Map[Long, (Set[Long], Set[Long])],
  loopByCond: Map[Long, LoopInfo],
  switchByCond: Map[Long, SwitchPruneInfo]
)

private final case class LoopInfo(
  bodyIds: Set[Long],
  conditionNames: Set[String],
  bodyMutated: Set[String],
  conditionMutated: Set[String]
)

private final case class WalkOutcome(hits: Vector[RelativeHit], canReturnNormally: Boolean, truncated: Boolean)

/** CFG walker that finds calls matching `targetCalls` which remain reachable after seeding parameters, pruning `if` /
  * `switch` / loop edges when the controlling expression is a known constant, and descending into static callees.
  *
  * Per-node constant environments are joined at CFG merges so disagreeing locals widen to unknown instead of forking
  * paths. Reuse one analyzer instance across many entry methods to share `outcomeCache` and callee resolution.
  *
  * @param targetCalls
  *   rules identifying the "bad calls" to report
  * @param hardStops
  *   rules identifying known dead ends (`panic`, `exit`, …)
  * @param maxCallDepth
  *   how many nested callee bodies to explore (entry method counts as one level)
  * @param fixedGlobals
  *   assumed integer values for external globals (e.g. `cold`); masked only by parameters and block-scope locals, not
  *   file-scope or unresolved global placeholders or `extern` declarations; dropped after a write in the walked region
  */
class ConditionalCallAnalyzer(
  targetCalls: Seq[CallRule],
  hardStops: Seq[CallRule],
  maxCallDepth: Int = 12,
  fixedGlobals: Map[String, BigInt] = Map.empty
) {

  private val outcomeCache                   = mutable.HashMap.empty[(Long, Vector[(String, BigInt)]), WalkOutcome]
  private val structureCache                 = mutable.HashMap.empty[Long, MethodStructure]
  private val calleeCache                    = mutable.HashMap.empty[Long, Vector[Method]]
  private val stepLimit                      = 8192
  private val mutatingOperators: Set[String] = allAssignmentTypes.toSet + Operators.addressOf

  private[joern] var lastWalkSteps: Int = 0

  def analyze(
    root: Method,
    initialConditions: Map[MethodParameterIn, BigInt] = Map.empty
  ): Vector[ConditionalCallResult] = {
    val outcome =
      walkMethod(root, initialConditions, Set(root.id), maxCallDepth)
    outcome.hits.map(hit => ConditionalCallResult(root, hit.target, hit.relativePath.toList))
  }

  private def walkMethod(
    method: Method,
    conditions: Map[MethodParameterIn, BigInt],
    callStack: Set[Long],
    depthRemaining: Int
  ): WalkOutcome = {
    val callDepth    = maxCallDepth - depthRemaining + 1
    val initialState = entryStateFor(method, conditions)
    val cacheKey     = (method.id, stateKey(initialState))
    outcomeCache.get(cacheKey) match {
      case Some(cached) =>
        lastWalkSteps = 0
        return cached
      case None =>
    }

    val state        = resolveLocalConstants(method, initialState)
    val struct       = structureFor(method)
    val hits         = mutable.ArrayBuffer.empty[RelativeHit]
    val resultKeys   = mutable.HashSet.empty[(Long, Vector[Long])]
    val nodeStates   = mutable.HashMap.empty[Long, Map[String, BigInt]]
    val nodePaths    = mutable.HashMap.empty[Long, List[CfgNode]]
    val inQueue      = mutable.HashSet.empty[Long]
    val queue        = mutable.Queue.empty[Long]
    var reachesExit  = false
    var wasTruncated = false
    var steps        = 0

    def schedule(node: CfgNode, path: List[CfgNode], incoming: Map[String, BigInt]): Unit = {
      val merged = nodeStates.get(node.id) match {
        case None           => incoming
        case Some(existing) => joinStates(existing, incoming)
      }
      val previous = nodeStates.get(node.id)
      if (!previous.contains(merged)) {
        nodeStates(node.id) = merged
        if (!nodePaths.contains(node.id)) nodePaths(node.id) = path
        if (inQueue.add(node.id)) queue.enqueue(node.id)
      }
    }

    def recordHit(call: Call): Unit = {
      val chain = Vector(call)
      val key   = (call.id, chain.map(_.id))
      if (resultKeys.add(key)) hits += RelativeHit(call, chain)
    }

    def descendIntoCallee(call: Call, incoming: Map[String, BigInt]): Boolean = {
      if (!isDescendableCall(call)) return true
      val callees = resolveCallees(call)
      if (callees.isEmpty) true
      else if (depthRemaining <= 1) {
        wasTruncated = true
        true
      } else {
        var anyCanReturn = false
        callees.foreach { callee =>
          if (callStack.contains(callee.id)) {
            wasTruncated = true
            anyCanReturn = true
          } else {
            val seed   = seedCalleeConditions(callee, call, incoming)
            val nested = walkMethod(callee, seed, callStack + callee.id, depthRemaining - 1)
            nested.hits.foreach { hit =>
              if (callDepth + hit.relativePath.size <= maxCallDepth + 1) {
                val chain = call +: hit.relativePath
                val key   = (hit.target.id, chain.map(_.id))
                if (resultKeys.add(key)) hits += RelativeHit(hit.target, chain)
              } else {
                wasTruncated = true
              }
            }
            if (nested.canReturnNormally) anyCanReturn = true
            if (nested.truncated) wasTruncated = true
          }
        }
        anyCanReturn
      }
    }

    cfgOut(method).foreach(entry => schedule(entry, List(entry), state))

    while (queue.nonEmpty) {
      if (steps == stepLimit) {
        wasTruncated = true
        queue.clear()
        inQueue.clear()
      } else {
        steps += 1
        val nodeId = queue.dequeue()
        inQueue.remove(nodeId)
        val incoming = nodeStates(nodeId)
        val path     = nodePaths.getOrElse(nodeId, Nil)
        lookupCfgNode(method, nodeId).foreach { cfgNode =>
          def fanOut(): Unit =
            successorStates(cfgNode, incoming, struct).foreach { case (successor, outgoing) =>
              schedule(successor, path :+ successor, outgoing)
            }
          cfgNode match {
            case _: MethodReturn =>
              reachesExit = true
            case call: Call if hardStops.exists(_.matches(call, incoming)) =>
            case call: Call                                                =>
              if (targetCalls.exists(_.matches(call, incoming))) recordHit(call)
              val calleeReturns = descendIntoCallee(call, incoming)
              if (calleeReturns) fanOut()
            case _ =>
              fanOut()
          }
        }
      }
    }

    lastWalkSteps = steps
    val outcome = WalkOutcome(hits.toVector, reachesExit || wasTruncated, wasTruncated)
    if (!wasTruncated) outcomeCache.put(cacheKey, outcome)
    outcome
  }

  private def lookupCfgNode(method: Method, nodeId: Long): Option[CfgNode] =
    method.ast.isCfgNode.find(_.id == nodeId)

  private def entryStateFor(method: Method, conditions: Map[MethodParameterIn, BigInt]): Map[String, BigInt] = {
    val paramNames   = method.parameter.name.toSet
    val shadowNames  = method.local.filter(localShadowsFixedGlobal).name.toSet
    val seededParams = conditions.map { case (param, value) => param.name -> value }
    (fixedGlobals -- paramNames -- shadowNames) ++ seededParams
  }

  private def localShadowsFixedGlobal(local: Local): Boolean =
    !isExternLocal(local) && !isGlobalPlaceholderLocal(local)

  private def isExternLocal(local: Local): Boolean = {
    val storageExtern =
      local.tag.exists(tagNode => tagNode.name == "STORAGE_CLASS" && tagNode.value == "extern")
    val codeTokens = local.code.trim.split("\\s+")
    storageExtern || codeTokens.contains("extern")
  }

  private def isGlobalPlaceholderLocal(local: Local): Boolean = {
    val candidateCodes = local.code :: local.referencingIdentifiers.code.l
    candidateCodes.exists { code =>
      val trimmed = code.trim
      trimmed.startsWith("<global>") || trimmed.startsWith("<unknown>")
    }
  }

  private def stateKey(incoming: Map[String, BigInt]): Vector[(String, BigInt)] =
    incoming.toVector.sortBy { case (name, _) => name }

  private def joinStates(left: Map[String, BigInt], right: Map[String, BigInt]): Map[String, BigInt] =
    left.keySet
      .union(right.keySet)
      .flatMap { name =>
        (left.get(name), right.get(name)) match {
          case (Some(leftVal), Some(rightVal)) if leftVal == rightVal => Some(name -> leftVal)
          case _                                                      => None
        }
      }
      .toMap

  private def structureFor(method: Method): MethodStructure =
    structureCache.getOrElseUpdate(
      method.id, {
        MethodStructure(
          branchBodies = branchBodiesFor(method),
          loopByCond = loopInfoFor(method),
          switchByCond = switchPruneFor(method)
        )
      }
    )

  private def resolveCallees(call: Call): Vector[Method] =
    calleeCache.getOrElseUpdate(
      call.id, {
        implicit val resolver: ICallResolver = NoResolve
        call.callee.isNotStub.filterNot(_.isExternal).toVector.distinctBy(_.id)
      }
    )

  private def resolveLocalConstants(method: Method, initialState: Map[String, BigInt]): Map[String, BigInt] = {
    val assignsByLhs = method.call
      .nameExact(Operators.assignment)
      .l
      .flatMap { assign =>
        assign.argumentOption(1).collect { case id: Identifier => id.name -> assign.argumentOption(2) }
      }
      .groupMap(_._1)(_._2)
    var curState = initialState
    var changed  = true
    while (changed) {
      changed = false
      assignsByLhs.toVector.sortBy(_._1).foreach { case (name, rhsOpts) =>
        if (!curState.contains(name) && rhsOpts.size == 1) {
          rhsOpts.head.flatMap(rhs => evalExpr(rhs, curState)).foreach { value =>
            curState = curState.updated(name, value)
            changed = true
          }
        }
      }
    }
    curState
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

  private def cfgOut(node: CfgNode): Vector[CfgNode] =
    Iterator
      .single(node)
      ._cfgOut
      .collect { case successor: CfgNode => successor }
      .toVector
      .sortBy(_.id)

  private def kill(state: Map[String, BigInt], names: Set[String]): Map[String, BigInt] =
    if (names.isEmpty) state else state -- names

  private def writtenName(call: Call): Option[String] =
    if (!mutatingOperators.contains(call.name)) None
    else call.argumentOption(1).collect { case identifier: Identifier => identifier.name }

  private def mutatedNames(roots: Iterator[AstNode]): Set[String] =
    roots.ast.collectAll[Call].flatMap(writtenName).toSet

  private def transfer(node: CfgNode, state: Map[String, BigInt]): Map[String, BigInt] =
    node match {
      case call: Call if call.name == Operators.assignment =>
        call.argumentOption(1) match {
          case Some(identifier: Identifier) =>
            call.argumentOption(2).flatMap(rhs => evalExpr(rhs, state - identifier.name)) match {
              case Some(value) => state.updated(identifier.name, value)
              case None        => state - identifier.name
            }
          case _ => state
        }
      case call: Call =>
        writtenName(call).map(name => state - name).getOrElse(state)
      case _ => state
    }

  private def loopCannotTerminate(loop: LoopInfo): Boolean =
    loop.conditionNames.intersect(loop.bodyMutated ++ loop.conditionMutated).isEmpty

  private def successorStates(
    node: CfgNode,
    state: Map[String, BigInt],
    struct: MethodStructure
  ): Vector[(CfgNode, Map[String, BigInt])] = {
    val outgoing     = cfgOut(node)
    val nextState    = transfer(node, state)
    val branchBodies = struct.branchBodies
    val loopByCond   = struct.loopByCond
    val switchByCond = struct.switchByCond
    loopByCond.get(node.id) match {
      case Some(loop) =>
        val intoBody  = outgoing.filter(successor => loop.bodyIds.contains(successor.id))
        val outOfLoop = outgoing.filterNot(successor => loop.bodyIds.contains(successor.id))
        node match {
          case expr: Expression =>
            evalGuard(expr, state) match {
              case Some(false) =>
                outOfLoop.map(successor => successor -> kill(nextState, loop.conditionMutated))
              case Some(true) if loopCannotTerminate(loop) =>
                intoBody.map(successor => successor -> nextState)
              case _ =>
                val exitState = kill(nextState, loop.bodyMutated ++ loop.conditionMutated)
                intoBody.map(successor => successor -> nextState) ++
                  outOfLoop.map(successor => successor -> exitState)
            }
          case _ =>
            outgoing.map(successor => successor -> nextState)
        }
      case None =>
        branchBodies.get(node.id) match {
          case Some((trueIds, falseIds)) =>
            val chosen = node match {
              case expr: Expression =>
                evalGuard(expr, state) match {
                  case Some(true) =>
                    val inTrue = outgoing.filter(successor => trueIds.contains(successor.id))
                    if (inTrue.nonEmpty) inTrue
                    else outgoing.filterNot(successor => falseIds.contains(successor.id))
                  case Some(false) =>
                    if (falseIds.nonEmpty) outgoing.filter(successor => falseIds.contains(successor.id))
                    else outgoing.filterNot(successor => trueIds.contains(successor.id))
                  case None =>
                    outgoing
                }
              case _ => outgoing
            }
            chosen.map(successor => successor -> nextState)
          case None =>
            switchByCond.get(node.id) match {
              case Some(info) =>
                filterSwitchSuccessors(node, outgoing.iterator, info, state).toVector
                  .map(successor => successor -> nextState)
              case None =>
                outgoing.map(successor => successor -> nextState)
            }
        }
    }
  }

  private def branchBodiesFor(method: Method): Map[Long, (Set[Long], Set[Long])] =
    method.controlStructure
      .filter(_.controlStructureType == ControlStructureTypes.IF)
      .flatMap { cs =>
        val trueIds  = Iterator.single(cs).whenTrue.ast.collectAll[CfgNode].id.toSet
        val falseIds = Iterator.single(cs).whenFalse.ast.collectAll[CfgNode].id.toSet
        Iterator.single(cs).condition.map(cond => cond.id -> (trueIds, falseIds))
      }
      .toMap

  private def loopInfoFor(method: Method): Map[Long, LoopInfo] =
    method.controlStructure.flatMap { controlStructure =>
      val kind = controlStructure.controlStructureType
      if (
        kind != ControlStructureTypes.WHILE &&
        kind != ControlStructureTypes.FOR &&
        kind != ControlStructureTypes.DO
      ) Iterator.empty
      else {
        val conditionNodes = Iterator.single(controlStructure).condition.toVector
        conditionNodes.iterator.map { condition =>
          val bodyRoots =
            controlStructure.astChildren.filterNot(child => conditionNodes.exists(_.id == child.id)).toVector
          val bodyIds        = bodyRoots.iterator.ast.collectAll[CfgNode].map(_.id).toSet
          val conditionNames = Iterator.single(condition).ast.collectAll[Identifier].map(_.name).toSet
          condition.id -> LoopInfo(
            bodyIds = bodyIds,
            conditionNames = conditionNames,
            bodyMutated = mutatedNames(bodyRoots.iterator),
            conditionMutated = mutatedNames(Iterator.single(condition))
          )
        }
      }
    }.toMap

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
        Iterator.single(cs).condition.map(cond => cond.id -> info)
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

  private def evalGuard(expr: Expression, state: Map[String, BigInt]): Option[Boolean] =
    evalExpr(expr, state).map(_ != 0)

  private def evalExpr(expr: Expression, state: Map[String, BigInt]): Option[BigInt] =
    CallRule.evalConstantExpr(expr, state)

}

object ConditionalCallAnalyzer {

  def analyze(
    root: Method,
    initialConditions: Map[MethodParameterIn, BigInt],
    targetCalls: Vector[CallRule],
    hardStops: Vector[CallRule],
    maxCallDepth: Int = 12,
    fixedGlobals: Map[String, BigInt] = Map.empty
  ): Vector[ConditionalCallResult] =
    new ConditionalCallAnalyzer(targetCalls, hardStops, maxCallDepth, fixedGlobals).analyze(root, initialConditions)
}
