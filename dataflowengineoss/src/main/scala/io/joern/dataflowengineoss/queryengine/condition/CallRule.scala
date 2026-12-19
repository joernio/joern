package io.joern.dataflowengineoss.queryengine.condition

import io.shiftleft.codepropertygraph.generated.{DispatchTypes, ModifierTypes, Operators}
import io.shiftleft.codepropertygraph.generated.nodes.{Call, Expression, Identifier, Literal, Member, Method, TypeRef}
import io.shiftleft.semanticcpg.language.*

/** A declarative matcher over [[Call]] nodes, used by [[ConditionalCallAnalyzer]] to recognise "bad calls" and "hard
  * stops" while conditionally walking a method's CFG.
  *
  * A rule matches a call iff every set constraint holds simultaneously (logical AND):
  *
  *   - `name` – the call's `name` property equals this string exactly.
  *   - `argument` – the call's argument at `argumentIndex` carries `expectedValue`. How the value is extracted depends
  *     on `expanded` (see below).
  *   - `mask` – bitwise constraint on the resolved argument value. When `argument` is also set, the matcher compares
  *     only the masked bits: `(actual & mask) == (expected & mask)`. When `argument` is absent, the matcher checks that
  *     any bit of `mask` is set in the actual value: `(actual & mask) != 0`. This supports flag-bit arguments such as
  *     `M_WAITOK | M_NOWAIT` where the rule only cares that the `M_WAITOK` bit is present.
  *   - `expanded` – when `true`, the argument at `argumentIndex` (or the call itself, when `argument` is unset) is
  *     expected to be a preprocessor macro expansion. c2cpg models object-like and function-like macro uses as [[Call]]
  *     nodes with `dispatchType = INLINED` and a `macroExpansion` edge to the lowered expression; the matcher follows
  *     that edge to recover the expanded literal value. When `false`, the argument must be a direct [[Literal]] whose
  *     `code` parses to the expected `BigInt`.
  *
  * `argument` and `mask` both need a concrete value at the matched index. Value extraction is best-effort: if the
  * argument is neither a literal nor an inline macro expansion that lowers to a literal (or a constant expression in
  * the current parameter environment when evaluated by [[ConditionalCallAnalyzer]]), the constraint fails (no match),
  * which is the safe outcome for a security-relevant "bad call" detector.
  *
  * @param name
  *   exact call name to match (e.g. `"malloc"`, `"panic"`).
  * @param argument
  *   optional `(argumentIndex, expectedValue)` pair. `argumentIndex` follows the CPG `ARGUMENT_INDEX` convention used
  *   by c2cpg (first user argument is index 1).
  * @param mask
  *   optional bitmask applied to the resolved argument value.
  * @param expanded
  *   whether the matched argument/call is a macro expansion whose value must be recovered via `macroExpansion`.
  */
final case class CallRule(
  name: String,
  argument: Option[(Int, BigInt)] = None,
  mask: Option[BigInt] = None,
  expanded: Boolean = false
) {

  /** Test whether `call` satisfies this rule using `state` to resolve constant expressions over parameters. */
  def matches(call: Call, state: Map[String, BigInt] = Map.empty): Boolean =
    call.name == name && !(expanded && call.dispatchType == DispatchTypes.INLINED) &&
      argumentMatches(call, state) && maskMatches(call, state)

  private def argumentMatches(call: Call, state: Map[String, BigInt]): Boolean = argument match {
    case None                  => true
    case Some((idx, expected)) =>
      valueAt(call, idx, state) match {
        case None         => false
        case Some(actual) =>
          mask match {
            case None       => actual == expected
            case Some(bits) => (actual & bits) == (expected & bits)
          }
      }
  }

  private def maskMatches(call: Call, state: Map[String, BigInt]): Boolean = (mask, argument) match {
    case (None, _)          => true
    case (Some(_), Some(_)) => true // already handled by argumentMatches
    case (Some(bits), None) =>
      // No exact value requested: just require one of the masked bits to be set.
      valueAt(call, 1, state).exists(actual => (actual & bits) != 0)
  }

  /** Resolve the `BigInt` value of the call's argument at `idx`, honouring the `expanded` flag and `state`. */
  private def valueAt(call: Call, idx: Int, state: Map[String, BigInt]): Option[BigInt] =
    call
      .argumentOption(idx)
      .flatMap(expr => CallRule.evalConstantExpr(expr, state, allowInlined = expanded || state.nonEmpty))

}

object CallRule {

  private val IntSuffixRegex = "(?i)[uUlL]+$".r

  /** Parse a C-style integer token (`42`, `0x2`, `1UL`, `-0X10`) to [[BigInt]]. Returns [[None]] on failure rather than
    * throwing.
    */
  private[condition] def parseNumericLiteral(code: String): Option[BigInt] =
    try {
      val trimmed = code.trim
      if (trimmed == "true") Some(BigInt(1))
      else if (trimmed == "false") Some(BigInt(0))
      else {
        val stripped = IntSuffixRegex.replaceFirstIn(trimmed, "")
        if (stripped.startsWith("0x") || stripped.startsWith("0X"))
          Some(BigInt(stripped.drop(2), 16))
        else if (stripped.startsWith("-0x") || stripped.startsWith("-0X"))
          Some(-BigInt(stripped.drop(3), 16))
        else if (stripped.startsWith("+0x") || stripped.startsWith("+0X"))
          Some(BigInt(stripped.drop(3), 16))
        else if (stripped.startsWith("0b") || stripped.startsWith("0B"))
          Some(BigInt(stripped.drop(2), 2))
        else if (stripped.startsWith("-0b") || stripped.startsWith("-0B"))
          Some(-BigInt(stripped.drop(3), 2))
        else
          Some(BigInt(stripped))
      }
    } catch {
      case _: NumberFormatException | _: StringIndexOutOfBoundsException => None
    }

  /** Best-effort constant integer evaluator over C expressions and seeded parameter values. */
  private[condition] def evalConstantExpr(
    expr: Expression,
    state: Map[String, BigInt],
    allowInlined: Boolean = true,
    seen: Set[Long] = Set.empty
  ): Option[BigInt] = {
    if (seen.contains(expr.id)) None
    else {
      val nextSeen = seen + expr.id
      expr match {
        case id: Identifier =>
          state.get(id.name)
        case lit: Literal =>
          parseNumericLiteral(lit.code)
        case call: Call if call.dispatchType == DispatchTypes.INLINED =>
          if (!allowInlined) None
          else
            call.macroExpansion
              .collect { case node: Expression if !node.isInstanceOf[TypeRef] => node }
              .toVector
              .lastOption
              .flatMap(evalConstantExpr(_, state, allowInlined = true, nextSeen))
              .orElse(call.macroExpansion.collectFirst { case lit: Literal => parseNumericLiteral(lit.code) }.flatten)
        case call: Call if call.name == Operators.fieldAccess =>
          evalEnumFieldAccess(call, state, nextSeen)
        case call: Call if call.name == Operators.cast =>
          call
            .argumentOption(2)
            .orElse(call.argumentOption(1))
            .flatMap(evalConstantExpr(_, state, allowInlined, nextSeen))
        case call: Call if call.name == Operators.conditional =>
          call.argumentOption(1).flatMap(evalConstantExpr(_, state, allowInlined, nextSeen)).flatMap { cond =>
            val branchIdx = if (cond != 0) 2 else 3
            call.argumentOption(branchIdx).flatMap(evalConstantExpr(_, state, allowInlined, nextSeen))
          }
        case call: Call if call.name.startsWith("<operator") && call.dispatchType != DispatchTypes.DYNAMIC_DISPATCH =>
          evalOperatorCall(call, state, allowInlined, nextSeen)
        case _ => None
      }
    }
  }

  private def evalEnumFieldAccess(call: Call, state: Map[String, BigInt], seen: Set[Long]): Option[BigInt] =
    call.referencedMember.headOption.flatMap { member =>
      if (
        seen.contains(member.id) ||
        !member.astChildren
          .collectAll[io.shiftleft.codepropertygraph.generated.nodes.Modifier]
          .exists(_.modifierType == ModifierTypes.FINAL)
      ) None
      else {
        val nextSeen = seen + member.id
        member.astParent.astChildren
          .collectAll[Method]
          .filter(_.name == "<clinit>")
          .flatMap(_.call.nameExact(Operators.assignment))
          .collectFirst {
            case assign
                if assign
                  .argumentOption(1)
                  .exists {
                    case id: Identifier => id.refsTo.contains(member)
                    case lhs: Call      => lhs.referencedMember.contains(member)
                    case _              => false
                  } =>
              assign.argumentOption(2)
          }
          .flatten
          .flatMap(evalConstantExpr(_, state, allowInlined = true, nextSeen))
      }
    }

  private def evalOperatorCall(
    call: Call,
    state: Map[String, BigInt],
    allowInlined: Boolean,
    seen: Set[Long]
  ): Option[BigInt] = {
    def arg(index: Int): Option[BigInt] =
      call.argumentOption(index).flatMap(evalConstantExpr(_, state, allowInlined, seen))

    call.name match {
      case Operators.plus       => arg(1)
      case Operators.minus      => arg(1).map(-_)
      case Operators.not        => arg(1).map(~_)
      case Operators.logicalNot => arg(1).map(value => if (value == 0) BigInt(1) else BigInt(0))
      case Operators.logicalAnd =>
        arg(1) match {
          case Some(left) if left == 0 => Some(BigInt(0))
          case Some(_)                 => arg(2).map(right => if (right != 0) BigInt(1) else BigInt(0))
          case None                    =>
            arg(2).collect { case right if right == 0 => BigInt(0) }
        }
      case Operators.logicalOr =>
        arg(1) match {
          case Some(left) if left != 0 => Some(BigInt(1))
          case Some(_)                 => arg(2).map(right => if (right != 0) BigInt(1) else BigInt(0))
          case None                    =>
            arg(2).collect { case right if right != 0 => BigInt(1) }
        }
      case _ =>
        for {
          left  <- arg(1)
          right <- arg(2)
          res   <- evalBinaryOp(call.name, left, right)
        } yield res
    }
  }

  private def evalBinaryOp(opName: String, left: BigInt, right: BigInt): Option[BigInt] = opName match {
    case Operators.or                                    => Some(left | right)
    case Operators.and                                   => Some(left & right)
    case Operators.xor                                   => Some(left ^ right)
    case Operators.addition                              => Some(left + right)
    case Operators.subtraction                           => Some(left - right)
    case Operators.multiplication                        => Some(left * right)
    case Operators.division if right != 0                => Some(left / right)
    case Operators.modulo if right != 0                  => Some(left % right)
    case Operators.shiftLeft if right >= 0 && right < 64 => Some(left << right.toInt)
    case (Operators.arithmeticShiftRight | Operators.logicalShiftRight) if right >= 0 && right < 64 =>
      Some(left >> right.toInt)
    case Operators.equals            => Some(if (left == right) BigInt(1) else BigInt(0))
    case Operators.notEquals         => Some(if (left != right) BigInt(1) else BigInt(0))
    case Operators.lessThan          => Some(if (left < right) BigInt(1) else BigInt(0))
    case Operators.lessEqualsThan    => Some(if (left <= right) BigInt(1) else BigInt(0))
    case Operators.greaterThan       => Some(if (left > right) BigInt(1) else BigInt(0))
    case Operators.greaterEqualsThan => Some(if (left >= right) BigInt(1) else BigInt(0))
    case _                           => None
  }

  /** Build a name-only rule. Matches any call with this `name`, regardless of arguments. */
  def apply(name: String): CallRule = new CallRule(name = name)

  /** Build a rule matching `name` whose argument at `index` equals `value` (literal, not macro-expanded). */
  def apply(name: String, index: Int, value: BigInt): CallRule =
    new CallRule(name = name, argument = Some((index, value)), expanded = false)

  /** Build a rule matching `name` whose argument carries the bits in `mask`. See class Scaladoc for the bitwise
    * semantics.
    */
  def apply(name: String, mask: BigInt): CallRule =
    new CallRule(name = name, mask = Some(mask))
}
