package io.joern.c2cpg.astcreation

import io.joern.c2cpg.passes.FunctionDeclNodePass
import io.joern.x2cpg.AstNodeBuilder.dependencyNode
import io.joern.x2cpg.Ast
import io.shiftleft.codepropertygraph.generated.EdgeTypes
import io.shiftleft.codepropertygraph.generated.nodes.{ExpressionNew, NewCall, NewNode, NewTag}
import io.shiftleft.semanticcpg.language.importresolver.EvaluatedImport
import org.eclipse.cdt.core.dom.ast.*
import org.eclipse.cdt.core.dom.ast.c.{ICASTArrayDesignator, ICASTDesignatedInitializer, ICASTFieldDesignator}
import org.eclipse.cdt.core.dom.ast.cpp.*
import org.eclipse.cdt.internal.core.dom.parser.IASTInternalScope
import org.eclipse.cdt.internal.core.dom.parser.c.{CASTArrayRangeDesignator, CVariable}
import org.eclipse.cdt.internal.core.dom.parser.cpp.{ClassTypeHelper, CPPASTArrayRangeDesignator, ICPPEvaluation}

import java.nio.file.{Path, Paths}
import scala.collection.mutable
import scala.util.control.NonFatal
import scala.util.{Success, Try}

trait AstCreatorHelper { this: AstCreator =>

  private val resolvedInputPath: Path = Paths.get(config.inputPath).toAbsolutePath.normalize()

  private val scopeLocalUniqueNames: mutable.Map[String, Int] = mutable.HashMap.empty
  private val file2OffsetTable: Array[Int]                    = genFileOffsetTable()
  private val relativePathCache: mutable.Map[String, String]  = mutable.HashMap.empty

  // We use our own call ast creation function since the version in x2cpg treats
  // base as receiver if no receiver is given which does not fit the needs of this
  // frontend.
  protected def createCallAst(
    callNode: NewCall,
    arguments: Seq[Ast] = List(),
    base: Option[Ast] = None,
    receiver: Option[Ast] = None
  ): Ast = {
    setArgumentIndices(arguments)

    val baseRoot = base.flatMap(_.root).toList
    baseRoot match {
      case List(x: ExpressionNew) => x.argumentIndex = 0
      case _                      => // do nothing
    }

    val bse = base.getOrElse(Ast())
    var ast = Ast(callNode).withChild(bse)

    val receiverRoot = receiver.flatMap(_.root)
    if (receiver.isDefined && receiver != base) {
      receiverRoot.get.asInstanceOf[ExpressionNew].argumentIndex = -1
      ast = ast.withChild(receiver.get)
    }

    ast = ast
      .withChildren(arguments)
      .withArgEdges(callNode, baseRoot)
      .withArgEdges(callNode, arguments.flatMap(_.root))

    receiverRoot.foreach { root =>
      ast = ast.withReceiverEdge(callNode, root)
    }
    ast
  }

  protected def scopeLocalUniqueName(targetName: String, fullName: String = ""): String = {
    val name      = if (targetName.isEmpty) "<anonymous>" else s"<$targetName>"
    val scopePath = if (fullName.isEmpty) scope.computeScopePath else fullName.stripSuffix(".")
    val key       = s"$scopePath:$name"
    val idx       = scopeLocalUniqueNames.getOrElseUpdate(key, 0)
    scopeLocalUniqueNames.update(key, idx + 1)
    s"$name$idx"
  }

  protected def scopeLocalUniqueNamespaceFullName(fullName: String): String = {
    val newFullName = fullName match {
      case ""     => "<anonymous>"
      case s"$p." => s"$p.<anonymous>"
      case other  => other
    }
    scopeLocalUniqueNames.get(newFullName) match {
      case None =>
        scopeLocalUniqueNames.update(newFullName, 0)
        newFullName
      case Some(index) =>
        val suffix = s"${Defines.NamespaceExtension}$index"
        s"$newFullName$suffix"
    }
  }

  protected def scopeLocalUniqueName(name: String, fullName: String, targetName: String): (String, String) = {
    if (name.isEmpty && (fullName.isEmpty || fullName.endsWith("."))) {
      val newName           = scopeLocalUniqueName(targetName, fullName)
      val resultingFullName = s"$fullName$newName"
      (newName, resultingFullName)
    } else {
      (name, fullName)
    }
  }

  protected def nullSafeFileLocation(node: IASTNode): Option[IASTFileLocation] =
    Option(cdtAst.flattenLocationsToFile(node.getNodeLocations)).map(_.asFileLocation())

  protected def nullSafeFileLocationLast(node: IASTNode): Option[IASTFileLocation] =
    Option(cdtAst.flattenLocationsToFile(node.getNodeLocations.lastOption.toArray)).map(_.asFileLocation())

  protected def offsetToColumn(offset: Int): Int = {
    val index           = java.util.Arrays.binarySearch(file2OffsetTable, offset)
    val tableIndex      = if (index < 0) -(index + 1) else index + 1
    val lineStartOffset = if (tableIndex == 0) 0 else file2OffsetTable(tableIndex - 1)
    offset - lineStartOffset + 1
  }

  protected def registerType(typeName: String): String = {
    val fixedTypeName = replaceQualifiedNameSeparator(typeName)
    accumulator.registerType(fixedTypeName)
    fixedTypeName
  }

  protected def registerMethodDeclaration(fullName: String, methodInfo: FunctionDeclNodePass.MethodInfo): Unit = {
    accumulator.registerMethodDeclaration(fullName, methodInfo)
  }

  protected def registerMethodDefinition(fullName: String): Unit = {
    accumulator.registerMethodDefinition(fullName)
  }

  /** Wraps a call into Eclipse CDT's type/binding/evaluation resolution.
    *
    * In case of unresolved includes etc. this may fail throwing an unrecoverable exception. Additionally, CDT's heavily
    * recursive analysis can run into unbounded mutual recursion for certain inputs (see
    * https://github.com/joernio/joern/issues/6261), throwing a `StackOverflowError`. That is a `VirtualMachineError`
    * which `scala.util.Try`/`NonFatal` do not catch, so we catch it explicitly here and degrade to `None` instead of
    * losing the whole file.
    */
  protected def safeCdtCall[T](call: => T): Option[T] = {
    try { Option(call) }
    catch {
      case _: StackOverflowError => None
      case NonFatal(_)           => None
    }
  }

  protected def safeGetEvaluation(expr: ICPPASTExpression): Option[ICPPEvaluation] = {
    safeCdtCall(expr.getEvaluation)
  }

  protected def safeGetBinding(idExpression: IASTIdExpression): Option[IBinding] = {
    // In case of unresolved includes etc. this may fail throwing an unrecoverable exception
    safeGetBinding(idExpression.getName).collect {
      case binding: IBinding if !binding.isInstanceOf[IProblemBinding] => binding
    }
  }

  protected def safeGetBinding(spec: IASTNamedTypeSpecifier): Option[IBinding] = {
    // In case of unresolved includes etc. this may fail throwing an unrecoverable exception
    safeGetBinding(spec.getName).collect {
      case binding: IBinding if !binding.isInstanceOf[IProblemBinding] => binding
    }
  }

  protected def safeGetBinding(name: IASTName): Option[IBinding] = {
    safeCdtCall(name.resolveBinding())
  }

  protected def addCLinkageTag(node: NewNode, binding: IBinding): Unit = {
    binding match {
      case variable: CVariable if safeCdtCall(variable.getScope).exists {
            case scope: IASTInternalScope => scope.getPhysicalNode.isInstanceOf[IASTTranslationUnit]
            case _                        => false
          } =>
        safeCdtCall(variable.isStatic).foreach { isStatic =>
          val tag = NewTag().name("C_LINKAGE").value(if (isStatic) "internal" else "external")
          diffGraph.addNode(tag)
          diffGraph.addEdge(node, tag, EdgeTypes.TAGGED_BY)
        }
      case _ =>
    }
  }

  /** [class.virtual]/2: a function that overrides a virtual member function is itself virtual, whether or not it is
    * declared with the `virtual` keyword.
    */
  protected def isVirtual(method: ICPPMethod): Boolean = {
    method.isPureVirtual || safeCdtCall(ClassTypeHelper.isVirtual(method)).getOrElse(method.isVirtual)
  }

  protected def notHandledYet(node: IASTNode): Ast = {
    if (!node.isInstanceOf[IASTProblem] && !node.isInstanceOf[IASTProblemHolder]) {
      val text = notHandledText(node)
      logger.info(text)
    }
    Ast(unknownNode(node, code(node)))
  }

  protected def nullSafeCode(node: IASTNode): String = {
    Option(node).map(code).getOrElse("")
  }

  protected def nullSafeAst(node: IASTExpression, argIndex: Int): Ast = {
    val r = nullSafeAst(node)
    r.root match {
      case Some(x: ExpressionNew) =>
        x.argumentIndex = argIndex
      case _ =>
    }
    r
  }

  protected def nullSafeAst(node: IASTInitializer): Ast =
    Option(node).map(astForNode).getOrElse(Ast())

  protected def nullSafeAst(node: IASTExpression): Ast =
    Option(node).map(astForNode).getOrElse(Ast())

  protected def nullSafeAst(node: IASTDeclaration): Seq[Ast] =
    Option(node).map(n => astsForDeclaration(n)).getOrElse(Seq.empty)

  protected def nullSafeAst(node: IASTStatement): Seq[Ast] = {
    Option(node).map(astsForStatement).getOrElse(Seq.empty)
  }

  /** An include the preprocessor performed but could not find is marked with `UNKNOWN_IMPORT`, the tag the import
    * resolver already defines for an import that did not resolve. Without it a header that was found and parsed and a
    * header that is missing produce the same DEPENDENCY and IMPORT pair, so a consumer cannot tell declarations that
    * are genuinely absent from declarations that were never available.
    *
    * `isActive` is what keeps the mark honest: an include under a false `#if` was never performed, so it is not a
    * missing header and is left unmarked.
    */
  protected def astsForDependenciesAndImports(iASTTranslationUnit: IASTTranslationUnit): Seq[Ast] = {
    val allIncludes = iASTTranslationUnit.getIncludeDirectives.iterator.filterNot(isIncludedNode).toSeq
    allIncludes.map { include =>
      val name       = include.getName.toString
      val dependency = dependencyNode(name, name, "include")
      val importNode = newImportNode(code(include), name, name, include)
      diffGraph.addNode(dependency)
      diffGraph.addEdge(importNode, dependency, EdgeTypes.IMPORTS)
      if (include.isActive && !include.isResolved) {
        val unresolvedTag = NewTag().name(EvaluatedImport.UNKNOWN_IMPORT).value(name)
        diffGraph.addNode(unresolvedTag)
        diffGraph.addEdge(importNode, unresolvedTag, EdgeTypes.TAGGED_BY)
      }
      Ast(importNode)
    }
  }

  protected def astsForComments(iASTTranslationUnit: IASTTranslationUnit): Seq[Ast] = {
    if (config.includeComments)
      iASTTranslationUnit.getComments.iterator.filterNot(isIncludedNode).map(comment => astForComment(comment)).toSeq
    else Seq.empty
  }

  protected def isIncludedNode(node: IASTNode): Boolean = fileName(node) != filename

  protected def fileName(node: IASTNode): String = {
    val rawPath = Try(node.getContainingFilename) match {
      case Success(value) if value.nonEmpty => value
      case _                                => filename
    }
    relativePathCache.getOrElseUpdate(
      rawPath, {
        val absPath = Paths.get(rawPath).normalize()
        if (absPath.equals(resolvedInputPath)) {
          absPath.getFileName.toString
        } else if (absPath.startsWith(resolvedInputPath)) {
          resolvedInputPath.relativize(absPath).toString
        } else {
          rawPath
        }
      }
    )
  }

  protected def astForNode(node: IASTNode): Ast = {
    if (isUnsupportedCoroutineKeyword(node)) {
      return astForUnsupportedCoroutineNode(node)
    }

    node match {
      case expr: IASTExpression                       => astForExpression(expr)
      case name: IASTName                             => astForIdentifier(name)
      case decl: IASTDeclSpecifier                    => astForIdentifier(decl)
      case l: IASTInitializerList                     => astForInitializerList(l)
      case c: ICPPASTConstructorInitializer           => astForCPPASTConstructorInitializer(c)
      case d: ICASTDesignatedInitializer              => astForCASTDesignatedInitializer(d)
      case d: IASTEqualsInitializer                   => astForNode(d.getInitializerClause)
      case d: ICPPASTDesignatedInitializer            => astForCPPASTDesignatedInitializer(d)
      case d: CASTArrayRangeDesignator                => astForCASTArrayRangeDesignator(d)
      case d: CPPASTArrayRangeDesignator              => astForCPPASTArrayRangeDesignator(d)
      case d: ICASTArrayDesignator                    => nullSafeAst(d.getSubscriptExpression)
      case d: ICPPASTArrayDesignator                  => nullSafeAst(d.getSubscriptExpression)
      case d: ICPPASTFieldDesignator                  => astForNode(d.getName)
      case d: ICASTFieldDesignator                    => astForNode(d.getName)
      case decl: ICPPASTDecltypeSpecifier             => astForDecltypeSpecifier(decl)
      case arrMod: IASTArrayModifier                  => astForArrayModifier(arrMod)
      case e: IASTEnumerationSpecifier.IASTEnumerator => astForEnumeratorWithInit(e)
      case _                                          => notHandledYet(node)
    }
  }

  private def genFileOffsetTable(): Array[Int] = {
    val chars   = cdtAst.getRawSignature.toCharArray
    val buf     = new scala.collection.mutable.ArrayBuffer[Int](256)
    var charIdx = 0
    while (charIdx < chars.length) {
      if (chars(charIdx) == '\n') buf += charIdx + 1
      charIdx += 1
    }
    buf.toArray
  }

  private def notHandledText(node: IASTNode): String = {
    s"""Node '${node.getClass.getSimpleName}' not handled yet!
       |  Code: '${shortenCode(node.getRawSignature)}'
       |  File: '$filename'
       |  Line: ${line(node).getOrElse(-1)}
       |  """.stripMargin
  }

  /** Asks the declaration specifier for its storage class. CDT may hand out no decl specifier at all (e.g. for
    * ambiguous or problem nodes where parsing failed); only in that case the (less precise) `fallback` on the
    * declaration's source text is used. Currently used for `typedef` and `static`.
    */
  protected def hasStorageClass(declSpecifier: IASTDeclSpecifier, storageClass: Int, fallback: => Boolean): Boolean =
    Option(declSpecifier) match {
      case Some(spec) => spec.getStorageClass == storageClass
      case None       => fallback
    }

}
