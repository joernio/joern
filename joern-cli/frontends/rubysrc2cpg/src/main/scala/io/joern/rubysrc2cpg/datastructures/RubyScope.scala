package io.joern.rubysrc2cpg.datastructures

import io.joern.rubysrc2cpg.passes.{GlobalTypes, Defines as RubyDefines}
import io.joern.x2cpg.Defines
import io.joern.x2cpg.datastructures.*
import io.shiftleft.semanticcpg.utils.FileUtil.*
import io.shiftleft.codepropertygraph.generated.NodeTypes
import io.shiftleft.codepropertygraph.generated.nodes.{DeclarationNew, NewLocal, NewMethodParameterIn}
import io.shiftleft.semanticcpg.language.types.structure.NamespaceTraversal
import io.shiftleft.semanticcpg.utils.FileUtil

import java.io.File as JFile
import java.nio.file.{Files, Paths}
import scala.collection.mutable
import scala.reflect.ClassTag
import scala.collection.mutable
import scala.util.Try

class RubyScope(summary: RubyProgramSummary, projectRoot: Option[String])
    extends Scope[String, DeclarationNew, TypedScopeElement]
    with TypedScope[RubyMethod, RubyField, RubyType](summary) {

  private var tmpClassCounter     = 0
  private var tmpProcParamCounter = 0
  private var tmpClosureCounter   = 0

  private val builtinMethods = GlobalTypes.kernelFunctions
    .map(m => RubyMethod(m, List.empty, Defines.Any, Some(GlobalTypes.kernelPrefix)))
    .toList

  // Insertion ordered, as type resolution picks the first match among the types in scope
  override val typesInScope: mutable.Set[RubyType] =
    mutable.LinkedHashSet(RubyType(GlobalTypes.kernelPrefix, builtinMethods, List.empty))

  // Add some built-in methods that are significant
  typesInScope.addAll(
    Seq(
      RubyType(
        RubyDefines.prefixAsCoreType(RubyDefines.Array),
        List(
          RubyMethod(
            "[]",
            List.empty,
            RubyDefines.prefixAsCoreType(RubyDefines.Array),
            Option(RubyDefines.prefixAsCoreType(RubyDefines.Array))
          )
        ),
        List.empty
      ),
      RubyType(
        RubyDefines.prefixAsCoreType(RubyDefines.Hash),
        List(
          RubyMethod(
            "[]",
            List.empty,
            RubyDefines.prefixAsCoreType(RubyDefines.Hash),
            Option(RubyDefines.prefixAsCoreType(RubyDefines.Hash))
          )
        ),
        List.empty
      )
    )
  )

  override val membersInScope: mutable.Set[MemberLike] = mutable.LinkedHashSet(builtinMethods*)

  /** @return
    *   using the stack, will initialize a new module scope object.
    */
  def newProgramScope: Option[ProgramScope] =
    surroundingScopeFullName.map(_.stripSuffix(NamespaceTraversal.globalNamespaceName)).map(ProgramScope.apply)

  /** @return
    *   true if the top of the stack is the program/module.
    */
  def isSurroundedByProgramScope: Boolean = {
    stack
      .take(2)
      .filterNot {
        case ScopeElement(BlockScope(_), _) => true
        case _                              => false
      }
      .headOption match {
      case Some(ScopeElement(ProgramScope(_), _)) => true
      case _                                      => false
    }
  }

  def pushField(field: FieldDecl): Unit = {
    popScope().foreach {
      case TypeScope(fullName, fields, visMap) =>
        pushNewScope(TypeScope(fullName, fields :+ field, visMap))
      case scope =>
        pushField(field)
        pushNewScope(scope)
    }
  }

  def getFieldsInScope: List[FieldDecl] =
    stack.collect { case ScopeElement(TypeScope(_, fields, _), _) => fields }.flatten

  def findFieldInScope(fieldName: String): Option[FieldDecl] = {
    getFieldsInScope.find(_.name == fieldName)
  }

  override def pushNewScope(scopeNode: TypedScopeElement): Unit = {
    // Use the summary to determine if there is a constructor present
    val mappedScopeNode = scopeNode match {
      case n: NamespaceLikeScope =>
        typesInScope.addAll(summary.typesUnderNamespaceSorted(n.fullName))
        n
      case n: ProgramScope =>
        typesInScope.addAll(summary.typesUnderNamespaceSorted(n.fullName))
        n
      case TypeScope(name, _, _) =>
        typesInScope.addAll(summary.matchingTypes(name))
        scopeNode
      case _ => scopeNode
    }

    super.pushNewScope(mappedScopeNode)
  }

  /** Variables entering children scope persist into parent scopes, so the variables should be transferred to the
    * top-level method, returning the next block so that locals can be attached.
    */
  override def addToScope(identifier: String, variable: DeclarationNew): TypedScopeElement = {
    variable match {
      case _: NewMethodParameterIn => super.addToScope(identifier, variable)
      case _                       =>
        stack.collectFirst {
          case x @ ScopeElement(_: MethodLikeScope, _) => x
          case x @ ScopeElement(_: ProgramScope, _)    => x
        } match {
          case Some(target) =>
            val newTarget = target.addVariable(identifier, variable)

            val targetIdx = stack.indexOf(target)
            val prefix    = stack.take(targetIdx)
            val suffix    = stack.takeRight(stack.size - targetIdx - 1)
            stack = prefix ++ List(newTarget) ++ suffix
            prefix.lastOption.map(_.scopeNode).getOrElse(newTarget.scopeNode)
          case None => super.addToScope(identifier, variable)
        }
    }
  }

  def lookupCapturedVariable(identifier: String): Option[DeclarationNew] = {
    val outerStack     = stack.drop(1)
    val methodBoundary = outerStack.indexWhere {
      case ScopeElement(m: MethodLikeScope, _) if !m.fullName.contains("<lambda>") => true
      case _                                                                       => false
    }
    val reachableScopes = if (methodBoundary >= 0) outerStack.take(methodBoundary + 1) else outerStack
    reachableScopes.collectFirst {
      case scopeElement if scopeElement.variables.contains(identifier) =>
        scopeElement.variables(identifier)
    }
  }

  def lookupSelfInCurrentScope: Option[DeclarationNew] = {
    stack.headOption.collectFirst {
      case scopeElement if scopeElement.variables.contains(RubyDefines.Self) =>
        scopeElement.variables(RubyDefines.Self)
    }
  }

  def addRequire(
    projectRoot: String,
    currentFilePath: String,
    requiredPath: String,
    isRelative: Boolean,
    isWildCard: Boolean = false
  ): Unit = {
    val path = requiredPath.stripSuffix(":<global>") // Sometimes the require call provides a processed path
    // We assume the project root is the sole LOAD_PATH of the project sources
    // NB: Tracking whatever has been added to $LOADER is dynamic and requires post-processing step!
    val resolvedPath =
      if (isRelative) {
        Try((Paths.get(currentFilePath).getParent / path).toAbsolutePath.normalize().toString).toOption
          .map(_.stripPrefix(s"$projectRoot${JFile.separator}"))
          .getOrElse(path)
      } else {
        path
      }

    val pathsToImport =
      if (isWildCard) {
        val dir = Paths.get(projectRoot) / resolvedPath
        if (Files.isDirectory(dir))
          dir
            .listFiles()
            .map(_.toString.stripPrefix(s"$projectRoot${JFile.separator}").stripSuffix(".rb").replaceAll("\\\\", "/"))
            .toList
            .sorted // directory listing order is file system dependent
        else Nil
      } else {
        resolvedPath :: Nil
      }

    pathsToImport.foreach { pathName =>
      // Pull in type / module defs
      summary.pathToType.getOrElse(pathName, Set()) match {
        case x if x.nonEmpty =>
          x.foreach { ty => addImportedTypeOrModule(ty.name) }
          addImportedFunctions(pathName)
        case _ =>
          addRequireGem(path)
      }
    }
  }

  def getNewClassTmp: String = {
    val surroundingFullName = this.surroundingScopeFullName.getOrElse(RubyDefines.Main)

    stack.collectFirst {
      case ScopeElement(scopeNode: NamespaceScope, _) => s"$surroundingFullName.${scopeNode.getNextClassTmp}"
      case ScopeElement(node: TypeLikeScope, _)       => s"$surroundingFullName.${node.getNextClassTmp}"
      case ScopeElement(node: MethodLikeScope, _)     => s"$surroundingFullName.${node.getNextClassTmp}"
    }.get
  }

  def getNewVarTmp: String = {
    stack.collectFirst {
      case ScopeElement(scopeNode: NamespaceScope, _) => s"${scopeNode.getNextVarTmp}"
      case ScopeElement(node: TypeLikeScope, _)       => s"${node.getNextVarTmp}"
      case ScopeElement(node: MethodLikeScope, _) if !node.fullName.contains("<lambda>") => s"${node.getNextVarTmp}"
    }.get
  }

  def getNewProcParam: Either[String, String] = {
    stack.collectFirst { case ScopeElement(node: TypeLikeScope, _) =>
      Left(s"${node.getNextProcParamTmp}")
    }.get
  }

  def getNewClosureName: String = {
    stack.collectFirst {
      case ScopeElement(scopeNode: NamespaceScope, _) => s"${scopeNode.getNextClosureName}"
      case ScopeElement(node: TypeLikeScope, _)       => s"${node.getNextClosureName}"
      case ScopeElement(node: MethodLikeScope, _)     => s"${node.getNextClosureName}"
    }.get
  }

  def addImportedFunctions(importName: String): Unit = {
    val matchingTypes = summary.allTypesSorted.filter { candidateType =>
      candidateType.name.startsWith(importName)
    }

    typesInScope.addAll(matchingTypes)
  }

  def addInclude(typeOrModule: String): Unit = {
    addImportedMember(typeOrModule)
  }

  def addRequireGem(gemName: String): Unit = {
    val matchingTypes = summary.allTypesSorted.filter(_.name.startsWith(gemName))
    typesInScope.addAll(matchingTypes)
  }

  /** @return
    *   the full name of the surrounding scope.
    */
  def surroundingScopeFullName: Option[String] = stack.collectFirst {
    case ScopeElement(x: NamespaceLikeScope, _) => x.fullName
    case ScopeElement(x: TypeLikeScope, _)      => x.fullName
    case ScopeElement(x: MethodLikeScope, _)    => x.fullName
  }

  /** Locates a position in the stack matching a partial function, modifies it and emits a result
    * @param pf
    *   Tests ScopeElements of the stack. If they match, return the new value and the result to emi
    * @return
    *   the emitted result if the position was found and modifies
    */
  def updateSurrounding[T](
    pf: PartialFunction[
      ScopeElement[String, DeclarationNew, TypedScopeElement],
      (ScopeElement[String, DeclarationNew, TypedScopeElement], T)
    ]
  ): Option[T] = {
    stack.zipWithIndex
      .collectFirst { case (pf(elem, res), i) =>
        (elem, res, i)
      }
      .map { case (elem, res, i) =>
        stack = stack.updated(i, elem)
        res
      }
  }

  /** Get the name of the implicit or explict proc param and mark the method scope as using the proc param
    */
  def useProcParam: Option[String] = updateSurrounding {
    case ScopeElement(MethodScope(fullName, param, _), variables) =>
      (ScopeElement(MethodScope(fullName, param, true), variables), param.fold(x => x, x => x))
    case ScopeElement(ConstructorScope(fullName, param, _), variables) =>
      (ScopeElement(ConstructorScope(fullName, param, true), variables), param.fold(x => x, x => x))
  }

  /** Get the name of the implicit or explicit proc param */
  def anonProcParam: Option[String] = stack.collectFirst {
    case ScopeElement(x: MethodLikeScope, _) if x.procParam.isLeft =>
      x.procParam match {
        case Left(param)  => param
        case Right(param) =>
          param // this is just so that we don't get a pattern match warning, but should never be triggered
      }
  }

  /** Set the name of explicit proc param */
  def setProcParam(param: String, paramNode: NewMethodParameterIn): Unit = updateSurrounding {
    case ScopeElement(MethodScope(fullName, _, _), variables) =>
      (ScopeElement(MethodScope(fullName, Right(param), true), variables ++ Map(paramNode.name -> paramNode)), ())
    case ScopeElement(ConstructorScope(fullName, _, _), variables) =>
      (ScopeElement(ConstructorScope(fullName, Right(param), true), variables ++ Map(paramNode.name -> paramNode)), ())
  }

  /** If a proc param is used, provides the node to add to the AST.
    */
  def procParamName: Option[NewMethodParameterIn] = {
    stack
      .collectFirst { case ScopeElement(x: MethodLikeScope, _) => x }
      .filter(_.hasYield)
      .map(_.procParam.fold(identity, identity))
      .flatMap(lookupVariable(_).collect { case p: NewMethodParameterIn => p })
  }

  def surroundingTypeFullName: Option[String] = stack.collectFirst { case ScopeElement(x: TypeLikeScope, _) =>
    x.fullName
  }

  def isSurroundedByTypeScope: Boolean = {
    stack
      .collectFirst { case ScopeElement(x: TypeLikeScope, _) => x }
      .exists(typeScope => !typeScope.isInstanceOf[ProgramScope])
  }

  def isSurroundedByTypeDeclBody: Boolean = {
    stack
      .collectFirst { case ScopeElement(x: MethodLikeScope, _) => x.fullName }
      .exists(_.endsWith(s".${RubyDefines.TypeDeclBody}"))
  }

  def visibilityForMethod(methodName: String, isSingleton: Boolean = false): Option[String] = {
    val key = MethodVisibilityKey(methodName, isSingleton)
    stack.collectFirst {
      case ScopeElement(x: TypeScope, _) if x.visibilityMap.contains(key)   => x.visibilityMap(key)
      case ScopeElement(x: ModuleScope, _) if x.visibilityMap.contains(key) => x.visibilityMap(key)
    }
  }

  /** Searches the surrounding classes for a class that matches the given value. Returns it if found.
    */
  def getSurroundingType(value: String): Option[TypeLikeScope] = {
    stack
      .collect { case ScopeElement(x: TypeLikeScope, _) => x }
      .collectFirst {
        case x: TypeLikeScope if x.fullName.split('.').toSeq.endsWith(value.split('.')) =>
          x
      }
  }

  /** @return
    *   the corresponding node label according to the scope element.
    */
  def surroundingAstLabel: Option[String] = stack.collectFirst {
    case ScopeElement(_: NamespaceLikeScope, _) => NodeTypes.NAMESPACE_BLOCK
    case ScopeElement(_: ProgramScope, _)       => NodeTypes.METHOD
    case ScopeElement(_: TypeLikeScope, _)      => NodeTypes.TYPE_DECL
    case ScopeElement(_: MethodLikeScope, _)    => NodeTypes.METHOD
  }

  def surrounding[T <: TypedScopeElement](implicit tag: ClassTag[T]): Option[T] = stack.collectFirst {
    case ScopeElement(elem: T, _) => elem
  }

  /** @return
    *   true if one should still generate a default constructor for the enclosing type decl.
    */
  def shouldGenerateDefaultConstructor: Boolean = stack
    .collectFirst {
      case ScopeElement(_: ModuleScope, _)   => false
      case ScopeElement(x: TypeLikeScope, _) => !typesInScope.find(_.name == x.fullName).exists(_.hasConstructor)
      case _                                 => false
    }
    .getOrElse(false)

  /** When a singleton class is introduced into the scope, the base variable will now have the singleton's functionality
    * mixed in. This method finds base variable and appends the singleton type.
    *
    * @param singletonClassName
    *   the singleton type full name.
    * @param variableName
    *   the base variable
    */
  def pushSingletonClassDeclaration(singletonClassName: String, variableName: String): Unit = {
    lookupVariable(variableName).foreach {
      case local: NewLocal =>
        local.possibleTypes(local.possibleTypes :+ singletonClassName)
      case param: NewMethodParameterIn => param.possibleTypes(param.possibleTypes :+ singletonClassName)
      case _                           =>
    }
  }

  override def typeForMethod(m: RubyMethod): Option[RubyType] = {
    typesInScope.find(t => Option(t.name) == m.baseTypeFullName).orElse { super.typeForMethod(m) }
  }

  override def tryResolveTypeReference(typeName: String): Option[RubyType] = {
    val normalizedTypeName = typeName.replaceAll("::", ".")

    /** Given a typeName, attempts to resolve full name using internal types currently in scope
      * @param typeName
      *   the shorthand name
      * @return
      *   the type meta-data if found
      */
    def tryResolveInternalTypeReference(typeName: String): Option[RubyType] = {
      typesInScope.collectFirst {
        case typ if !typ.isInstanceOf[RubyStubbedType] && typ.name.split("[.]").endsWith(typeName.split("[.]")) => typ
      }
    }

    /** Given a typeName, attempts to resolve full name using stubbed types currently in scope
      * @param typeName
      *   the shorthand name
      * @return
      *   the type meta-data if found
      */
    def tryResolveStubbedTypeReference(typeName: String): Option[RubyType] = {
      typesInScope.collectFirst {
        case typ if typ.isInstanceOf[RubyStubbedType] && typ.name.split("[.]").endsWith(typeName.split("[.]")) => typ
      }
    }

    // TODO: While we find better ways to understand how the implicit class loading works,
    //  we can approximate that all types are in scope in the mean time.
    tryResolveInternalTypeReference(typeName)
      .orElse(tryResolveStubbedTypeReference(typeName))
      .orElse {
        super.tryResolveTypeReference(normalizedTypeName) match {
          case None if GlobalTypes.kernelFunctions.contains(normalizedTypeName) =>
            Option(RubyType(RubyDefines.prefixAsKernelDefined(normalizedTypeName), List.empty, List.empty))
          case None if GlobalTypes.bundledClasses.contains(normalizedTypeName) =>
            Option(RubyType(RubyDefines.prefixAsCoreType(normalizedTypeName), List.empty, List.empty))
          case None =>
            None
          case x => x
        }
      }
  }

  /** @param identifier
    *   the name of the variable.
    * @return
    *   the full name of the variable's scope, if available.
    */
  def variableScopeFullName(identifier: String): Option[String] = {
    stack
      .collectFirst {
        case scopeElement if scopeElement.variables.contains(identifier) =>
          scopeElement
      }
      .flatMap {
        case ScopeElement(x: NamespaceLikeScope, _) => Some(x.fullName)
        case ScopeElement(x: TypeLikeScope, _)      => Some(x.fullName)
        case ScopeElement(x: MethodLikeScope, _)    => Some(x.fullName)
        case _                                      => None
      }
  }

}
