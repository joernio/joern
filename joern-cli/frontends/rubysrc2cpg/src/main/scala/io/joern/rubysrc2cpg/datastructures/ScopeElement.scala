package io.joern.rubysrc2cpg.datastructures

import io.joern.rubysrc2cpg.astcreation.RubyIntermediateAst.{RubyFieldIdentifier, RubyExpression}
import io.joern.rubysrc2cpg.passes.Defines
import io.joern.x2cpg.datastructures.{NamespaceLikeScope, TypedScopeElement}
import io.shiftleft.codepropertygraph.generated.nodes.NewBlock

sealed trait AnonymousClassNameCreator {
  private var tmpClassCounter = 0

  def getNextClassTmp: String = {
    val anonClassName = s"<anon-class-$tmpClassCounter>"
    tmpClassCounter = tmpClassCounter + 1

    anonClassName
  }
}

sealed trait ProcParamNameCreator {
  private var tmpProcParamCounter = 0

  def getNextProcParamTmp: String = {
    val procParamName = s"<proc-param-$tmpProcParamCounter>"
    tmpProcParamCounter = tmpProcParamCounter + 1

    procParamName
  }
}

sealed trait AnonymousVariableNameCreator {
  private var tmpVarCounter = 0

  def getNextVarTmp: String = {
    val tmpVarName = s"<tmp-$tmpVarCounter>"
    tmpVarCounter = tmpVarCounter + 1

    tmpVarName
  }
}

sealed trait ClosureNameCreator {
  private var tmpClosureCounter = 0

  def getNextClosureName: String = {
    val closureName = s"<lambda>$tmpClosureCounter"
    tmpClosureCounter = tmpClosureCounter + 1

    closureName
  }
}

/** The namespace.
  * @param fullName
  *   the namespace path.
  */
case class NamespaceScope(fullName: String)
    extends NamespaceLikeScope
    with AnonymousClassNameCreator
    with AnonymousVariableNameCreator
    with ClosureNameCreator

case class FieldDecl(
  name: String,
  typeFullName: String,
  isStatic: Boolean,
  isInitialized: Boolean,
  node: RubyExpression & RubyFieldIdentifier
) extends TypedScopeElement

/** A type-like scope with a full name.
  */
trait TypeLikeScope
    extends TypedScopeElement
    with AnonymousClassNameCreator
    with AnonymousVariableNameCreator
    with ClosureNameCreator
    with ProcParamNameCreator {

  /** @return
    *   the full name of the type-like.
    */
  def fullName: String
}

/** A file-level module.
  *
  * @param fileName
  *   the relative file name.
  */
case class ProgramScope(fileName: String) extends TypeLikeScope {
  override def fullName: String = s"$fileName${Defines.Main}"
}

/** Identifies whether a visibility entry applies to an instance method or a singleton method.
  */
case class MethodVisibilityKey(methodName: String, isSingleton: Boolean)

/** A Ruby module/abstract class.
  * @param fullName
  *   the type full name.
  */
case class ModuleScope(fullName: String, visibilityMap: Map[MethodVisibilityKey, String] = Map.empty)
    extends TypeLikeScope

/** A class or interface.
  *
  * @param fullName
  *   the type full name.
  */
case class TypeScope(
  fullName: String,
  fields: List[FieldDecl],
  visibilityMap: Map[MethodVisibilityKey, String] = Map.empty
) extends TypeLikeScope

/** Represents scope objects that map to a method node.
  */
trait MethodLikeScope
    extends TypedScopeElement
    with AnonymousClassNameCreator
    with AnonymousVariableNameCreator
    with ClosureNameCreator {
  def fullName: String
  def procParam: Either[String, String]
  def hasYield: Boolean
}

case class MethodScope(fullName: String, procParam: Either[String, String], hasYield: Boolean = false)
    extends MethodLikeScope

case class ConstructorScope(fullName: String, procParam: Either[String, String], hasYield: Boolean = false)
    extends MethodLikeScope

/** Represents scope objects that map to a block node.
  */
case class BlockScope(block: NewBlock) extends TypedScopeElement
