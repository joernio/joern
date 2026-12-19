package io.joern.javasrc2cpg.astcreation

import com.github.javaparser.ast.`type`.{ClassOrInterfaceType, Type}
import com.github.javaparser.ast.body.{MethodDeclaration, TypeDeclaration}
import com.github.javaparser.ast.expr.*
import com.github.javaparser.ast.nodeTypes.{NodeWithName, NodeWithSimpleName}
import com.github.javaparser.ast.{CompilationUnit, ImportDeclaration, Node, PackageDeclaration}
import com.github.javaparser.printer.configuration.DefaultPrinterConfiguration.ConfigOption
import com.github.javaparser.printer.configuration.{DefaultConfigurationOption, DefaultPrinterConfiguration}
import com.github.javaparser.resolution.UnsolvedSymbolException
import com.github.javaparser.resolution.declarations.{ResolvedMethodLikeDeclaration, ResolvedReferenceTypeDeclaration}
import com.github.javaparser.resolution.types.ResolvedType
import com.github.javaparser.resolution.types.parametrization.ResolvedTypeParametersMap
import com.github.javaparser.symbolsolver.JavaSymbolSolver
import io.joern.javasrc2cpg.astcreation.declarations.{AstForDeclarationsCreator, BinarySignatureCalculator}
import io.joern.javasrc2cpg.astcreation.expressions.AstForExpressionsCreator
import io.joern.javasrc2cpg.astcreation.statements.AstForStatementsCreator
import io.joern.javasrc2cpg.passes.AstCreationPass
import io.joern.javasrc2cpg.scope.Scope
import io.joern.javasrc2cpg.scope.Scope.*
import io.joern.javasrc2cpg.typesolvers.TypeInfoCalculator
import io.joern.javasrc2cpg.typesolvers.TypeInfoCalculator.TypeConstants
import io.joern.javasrc2cpg.util.BindingTable.createBindingTable
import io.joern.javasrc2cpg.util.MultiBindingTableAdapterForJavaparser.{
  InnerClassDeclaration,
  JavaparserBindingDeclType,
  RegularClassDeclaration
}
import io.joern.javasrc2cpg.util.*
import io.joern.x2cpg.report.{Category, ProblemSink}
import io.joern.x2cpg.utils.OffsetUtils
import io.joern.x2cpg.{Ast, AstCreatorBase, Defines, ValidationMode}
import io.shiftleft.codepropertygraph.generated.DiffGraphBuilder
import io.shiftleft.codepropertygraph.generated.nodes.{NewClosureBinding, NewFile, NewImport, NewNamespaceBlock}
import org.slf4j.LoggerFactory

import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.jdk.OptionConverters.RichOptional
import scala.language.{existentials, implicitConversions}
import scala.util.{Failure, Success, Try}

case class ClosureBindingEntry(node: ScopeVariable, binding: NewClosureBinding)

case class ExpectedType(fullName: Option[String], resolvedType: Option[ResolvedType] = None)
object ExpectedType {
  def empty: ExpectedType   = ExpectedType(None, None)
  val Int: ExpectedType     = ExpectedType(Some(TypeConstants.Int))
  val Boolean: ExpectedType = ExpectedType(Some(TypeConstants.Boolean))
  val Void: ExpectedType    = ExpectedType(Some(TypeConstants.Void))
}

case class AstWithStaticInit(ast: Seq[Ast], staticInits: Seq[Ast])

object AstWithStaticInit {
  val empty: AstWithStaticInit = AstWithStaticInit(Seq.empty, Seq.empty)

  def apply(ast: Ast): AstWithStaticInit = {
    AstWithStaticInit(Seq(ast), staticInits = Seq.empty)
  }
}

/** Translate a Java Parser AST into a CPG AST
  */
class AstCreator(
  val filename: String,
  javaParserAst: CompilationUnit,
  fileContent: Option[String],
  accumulator: AstCreationPass.Accumulator,
  val symbolSolver: JavaSymbolSolver,
  protected val keepTypeArguments: Boolean,
  val loggedExceptionCounts: scala.collection.concurrent.Map[Class[?], Int],
  sourceMap: DelombokSourceMap = DelombokSourceMap.Identity,
  problems: ProblemSink = ProblemSink.LogOnly
)(implicit withSchemaValidation: ValidationMode, disableTypeFallback: Boolean)
    extends AstCreatorBase[Node, AstCreator](filename)
    with AstForDeclarationsCreator
    with AstForExpressionsCreator
    with AstForStatementsCreator {

  private val logger = LoggerFactory.getLogger(this.getClass)

  private[astcreation] val scope = Scope()

  private[astcreation] val typeInfoCalc: TypeInfoCalculator =
    TypeInfoCalculator(accumulator, symbolSolver, keepTypeArguments)
  private[astcreation] val bindingTableCache = mutable.HashMap.empty[String, BindingTable]
  private[astcreation] val binarySignatureCalculator: BinarySignatureCalculator = new BinarySignatureCalculator(scope)

  private[astcreation] val tempNameProvider: TemporaryNameProvider = new TemporaryNameProvider
  private[astcreation] val captureUseFinder                        = new CaptureUseFinder()

  /** Entry point of AST creation. Translates a compilation unit created by JavaParser into a DiffGraph containing the
    * corresponding CPG AST.
    */
  def createAst(): DiffGraphBuilder = {
    val fileNode = NewFile().name(filename).order(0)
    fileContent.foreach(fileNode.content(_))
    val ast = Ast(fileNode).withChild(astForTranslationUnit(javaParserAst))
    storeInDiffGraph(ast)
    diffGraph
  }

  /** Copy nodes/edges of given `AST` into the diff graph
    */
  def storeInDiffGraph(ast: Ast): Unit = {
    Ast.storeInDiffGraph(ast, diffGraph)
  }

  def toOptionList[T](items: collection.Seq[Option[T]]): Option[List[T]] = {
    items.foldLeft[Option[List[T]]](Some(Nil)) {
      case (Some(acc), Some(value)) => Some(acc :+ value)
      case _                        => None
    }
  }

  private[astcreation] def getTypeFullName(expectedType: ExpectedType): Option[String] = {
    Option.unless(disableTypeFallback)(expectedType.fullName).flatten
  }

  private[astcreation] def defaultTypeFallback(typ: Type): String = {
    defaultTypeFallback(code(typ))
  }

  private[astcreation] def defaultTypeFallback(typ: String): String = {
    if (disableTypeFallback) {
      s"${Defines.UnresolvedNamespace}.${Util.stripGenericTypes(typ)}"
    } else
      TypeConstants.Any
  }

  private[astcreation] def defaultTypeFallback(): String = {
    TypeConstants.Any
  }

  private[astcreation] def isResolvedTypeFullName(typeFullName: String): Boolean = {
    typeFullName != TypeConstants.Any && !typeFullName.startsWith(Defines.UnresolvedNamespace)
  }

  /** Custom printer that omits comments. To be used by [[code]] */
  private val codePrinterOptions = new DefaultPrinterConfiguration()
    .removeOption(new DefaultConfigurationOption(ConfigOption.PRINT_COMMENTS))
    .removeOption(new DefaultConfigurationOption(ConfigOption.PRINT_JAVADOC))

  protected def line(node: Node): Option[Int] =
    node.getBegin.map(_.line).toScala.map(sourceMap.translateLine)

  protected def column(node: Node): Option[Int] =
    for {
      begin <- node.getBegin.toScala
      lineNumber = sourceMap.translateLine(begin.line)
      column <- Option(sourceMap.translateColumn(begin.line, begin.column))
    } yield column

  protected def lineEnd(node: Node): Option[Int] = {
    val translatedEnd = node.getEnd.map(_.line).toScala.map(sourceMap.translateLine)
    translatedEnd.map { endLine =>
      val startLine = line(node).getOrElse(endLine)
      math.max(endLine, startLine)
    }
  }

  protected def columnEnd(node: Node): Option[Int] =
    for {
      end <- node.getEnd.toScala
      column = sourceMap.translateColumn(end.line, end.column)
    } yield column
  protected def code(node: Node): String = node.toString(codePrinterOptions).replaceAll("\r\n", "\n")

  private val lineOffsetTable = OffsetUtils.getLineOffsetTable(fileContent)

  override protected def offsetSource: Option[OffsetUtils.OffsetSourceType] =
    Option.when(fileContent.isDefined)(OffsetUtils.OffsetSourceType.Utf_16)

  override protected def unadjustedOffset(node: Node): Option[(Int, Int)] = {
    for {
      lineNr      <- line(node)
      columnNr    <- column(node)
      lineEndNr   <- lineEnd(node)
      columnEndNr <- columnEnd(node)
    } yield OffsetUtils.coordinatesToOffset(lineOffsetTable, lineNr - 1, columnNr - 1, lineEndNr - 1, columnEndNr - 1)
  }

  private def getImportCode(importDeclaration: ImportDeclaration): String = {
    importDeclaration.toString.trim.stripSuffix(";")
  }

  private def addImportsToScope(compilationUnit: CompilationUnit): Seq[NewImport] = {
    val (asteriskImports, specificImports) = compilationUnit.getImports.asScala.toList.partition(_.isAsterisk)
    val specificImportNodes                = specificImports.map { importStmt =>
      val name         = importStmt.getName.getIdentifier
      val typeFullName = importStmt.getNameAsString // fully qualified name
      if (importStmt.isStatic) {
        importStmt.getName.getQualifier.toScala.foreach { declaringType =>
          typeInfoCalc.registerType(declaringType.asString)
          scope.addStaticImport(name, declaringType.asString)
        }
      } else {
        typeInfoCalc.registerType(typeFullName)
      }

      val importNode = newImportNode(
        code = getImportCode(importStmt),
        importedEntity = typeFullName,
        importedAs = name,
        include = importStmt,
        isModuleImport = importStmt.isModule
      )

      if (!importStmt.isStatic && !importStmt.isModule) {
        scope.addTopLevelType(name, typeFullName)
      }
      importNode
    }

    val (staticAsteriskImports, nonStaticAsteriskImports) = asteriskImports.partition(_.isStatic)

    staticAsteriskImports.foreach(imp => scope.addStaticWildcardImport(imp.getNameAsString))

    val asteriskImportNodes = nonStaticAsteriskImports.map { imp =>
      val typeFullName = imp.getNameAsString
      val importNode   = newImportNode(
        code = getImportCode(imp),
        importedEntity = typeFullName,
        importedAs = NameConstants.WildcardImportName,
        include = imp,
        isWildcard = true
      )
      scope.addWildcardImport(typeFullName)
      importNode
    }
    specificImportNodes ++ asteriskImportNodes
  }

  /** Translate compilation unit into AST
    */
  private def astForTranslationUnit(compilationUnit: CompilationUnit): Ast = {
    try {
      val namespaceBlock = namespaceBlockForPackageDecl(compilationUnit.getPackageDeclaration.toScala)

      scope.pushNamespaceScope(namespaceBlock)

      val importNodes = addImportsToScope(compilationUnit).map(Ast(_))

      val typeDeclAsts = compilationUnit.getTypes.asScala.map { typ =>
        astForTypeDeclaration(typ)
      }

      // TODO: Add ASTs
      scope.popNamespaceScope()
      Ast(namespaceBlock).withChildren(typeDeclAsts).withChildren(importNodes)
    } catch {
      case exception: UnsolvedSymbolException =>
        problems.warn(
          Category.FileProcessing,
          "Unsolved symbol exception caught",
          Some(filename),
          Some(exception),
          logger
        )
        Ast()
      case t: Throwable =>
        problems.warn(Category.FileProcessing, "Failed to process the file", Some(filename), Some(t), logger)
        Ast()
    }
  }

  /** Translate package declaration into AST consisting of a corresponding namespace block.
    */
  private def namespaceBlockForPackageDecl(packageDecl: Option[PackageDeclaration]): NewNamespaceBlock = {
    packageDecl match {
      case Some(decl) =>
        val packageName = decl.getName.toString
        val fullName    = s"$filename:$packageName"
        NewNamespaceBlock()
          .name(packageName)
          .fullName(fullName)
          .filename(filename)
      case None =>
        globalNamespaceBlock()
    }
  }

  private[astcreation] def tryWithSafeStackOverflow[T](expr: => T): Try[T] = {
    try {

      /** JavaParser throws UnsolvedSymbolExceptions if a type cannot be solved, which is usually an expected occurrence
        * that does not warrant specific failure logging. Since it's impossible to tell whether these are legitimately
        * unresolved types or a bug, don't log them.
        */
      Try(expr) match {
        case success: Success[_]                         => success
        case Failure(exception: UnsolvedSymbolException) => Failure(exception)
        case failure: Failure[_]                         =>
          val exceptionType = failure.exception.getClass

          val loggedCount = loggedExceptionCounts.updateWith(exceptionType) {
            case Some(value) => Some(value + 1)
            case None        => Some(1)
          }

          if (loggedCount.exists(_ <= 3)) {
            logger.debug("tryWithFailureLogging encountered exception", failure.exception)
          }

          failure
      }
    } catch {
      // This is really, really ugly, but there's a bug in the JavaParser symbol solver that can lead to
      // unterminated recursion in some cases where types cannot be resolved.
      case e: StackOverflowError =>
        logger.debug(s"Caught StackOverflowError in '$filename'")
        Failure(e)
    }
  }

  private def fullNameForBindingTable(typeDecl: ResolvedReferenceTypeDeclaration): String = {
    typeInfoCalc.fullNameWithoutRegistering(typeDecl).getOrElse {
      val qualifiedName = typeDecl.getQualifiedName
      logger.warn(s"Could not get full name for resolved type decl $qualifiedName. THIS SHOULD NOT HAPPEN!")
      qualifiedName
    }
  }

  def getMultiBindingTable(typeDecl: JavaparserBindingDeclType): BindingTable = {
    val fullName = typeDecl match {
      case RegularClassDeclaration(resolvedRefType, _) => fullNameForBindingTable(resolvedRefType)

      case innerClassDeclaration: InnerClassDeclaration => innerClassDeclaration.fullName
    }
    bindingTableCache.getOrElseUpdate(
      fullName,
      createBindingTable(
        fullName,
        typeDecl,
        getMultiBindingTable,
        new MultiBindingTableAdapterForJavaparser(methodSignature)
      )
    )
  }

  def getBindingTable(typeDecl: ResolvedReferenceTypeDeclaration): BindingTable = {
    getMultiBindingTable(RegularClassDeclaration(typeDecl, ResolvedTypeParametersMap.empty()))
  }

  def expressionReturnTypeFullName(expr: Expression): Option[String] = {
    val resolvedTypeOption = tryWithSafeStackOverflow(expr.calculateResolvedType()) match {
      case Failure(ex) =>
        ex match {
          // If ast parser fails to resolve type, try resolving locally from the declarations of the called method.
          // Precaution when resolving locally, we only want to resolve for case when the expr is solely a MethodCallExpr
          // and doesn't have a scope to it
          case _: UnsolvedSymbolException =>
            expr match {
              case callExpr: MethodCallExpr if callExpr.getScope.isEmpty => unscopedCallReturnTypeFullName(callExpr)
              case _                                                     => None
            }
          case _ => None
        }
      case Success(resolvedType) => typeInfoCalc.fullNameWithoutRegistering(resolvedType)
    }
    resolvedTypeOption.orElse(exprNameFromStack(expr))
  }

  /** Fallback for an unscoped call that JavaParser cannot resolve, e.g., because a type involved is not on the
    * classpath. The name of the symbol JavaParser failed on is not used: it may belong to a parameter of any overload
    * and which one is hit first depends on the iteration order of an identity-hashed set inside JavaParser.
    *
    * Instead, the candidate declarations are collected from the enclosing types and their ancestors, in a fixed order.
    * The return type is only returned if all candidates that could accept the arguments agree on it.
    */
  private def unscopedCallReturnTypeFullName(callExpr: MethodCallExpr): Option[String] = {
    val argumentCount = callExpr.getArguments.size()
    val candidates    = candidateMethodsForUnscopedCall(callExpr).filter { method =>
      val parameters = method.getParameters.asScala
      parameters.size == argumentCount ||
      (parameters.lastOption.exists(_.isVarArgs) && argumentCount >= parameters.size - 1)
    }

    val returnTypes = candidates.map(method => declaredReturnTypeFullName(method.getType))
    returnTypes.distinct match {
      case List(Some(returnType)) => Some(returnType)
      case _                      => None
    }
  }

  /** The methods named like the call in the innermost enclosing type (including its ancestors) that declares any, as
    * Java does not consider outer types once an inner type has a member with that name.
    */
  private def candidateMethodsForUnscopedCall(callExpr: MethodCallExpr): List[MethodDeclaration] = {
    val enclosingTypes =
      Iterator
        .iterate(callExpr.findAncestor(classOf[TypeDeclaration[?]]).toScala)(
          _.flatMap(_.findAncestor(classOf[TypeDeclaration[?]]).toScala)
        )
        .takeWhile(_.isDefined)
        .flatten
        .toList

    enclosingTypes.iterator
      .map { typeDecl =>
        val ancestorDecls = tryWithSafeStackOverflow(typeDecl.resolve().getAllAncestors.asScala.toList).getOrElse(Nil)
        val ancestorAsts  = ancestorDecls.flatMap(_.getTypeDeclaration.toScala).flatMap(_.toAst.toScala)
        (typeDecl :: ancestorAsts.collect { case decl: TypeDeclaration[?] => decl })
          .flatMap(_.getMethodsByName(callExpr.getNameAsString).asScala)
      }
      .find(_.nonEmpty)
      .getOrElse(Nil)
  }

  private def declaredReturnTypeFullName(returnType: Type): Option[String] = {
    tryWithSafeStackOverflow(symbolSolver.toResolvedType(returnType, classOf[ResolvedType])) match {
      case Success(resolvedType)               => typeInfoCalc.fullNameWithoutRegistering(resolvedType)
      case Failure(_: UnsolvedSymbolException) =>
        returnType match {
          case classType: ClassOrInterfaceType => scope.lookupType(classType.getNameWithScope, includeWildcards = false)
          case _                               => None
        }
      case Failure(_) => None
    }
  }

  private def exprNameFromStack(expr: Expression): Option[String] = expr match {
    case annotation: AnnotationExpr =>
      scope.lookupType(annotation.getNameAsString)
    case namedExpr: NodeWithName[_] =>
      scope.lookupVariableOrType(namedExpr.getNameAsString)
    case namedExpr: NodeWithSimpleName[_] if !expr.isMethodCallExpr =>
      scope.lookupVariableOrType(namedExpr.getNameAsString)
    // JavaParser doesn't handle literals well for some reason
    case _: BooleanLiteralExpr   => Some("boolean")
    case _: CharLiteralExpr      => Some("char")
    case _: DoubleLiteralExpr    => Some("double")
    case _: IntegerLiteralExpr   => Some("int")
    case _: LongLiteralExpr      => Some("long")
    case _: NullLiteralExpr      => Some("null")
    case _: StringLiteralExpr    => Some("java.lang.String")
    case _: TextBlockLiteralExpr => Some("java.lang.String")
    case _                       => None
  }

  def argumentTypesForMethodLike(
    maybeResolvedMethodLike: Option[ResolvedMethodLikeDeclaration]
  ): Option[List[String]] = {
    maybeResolvedMethodLike
      .flatMap(calcParameterTypes(_, ResolvedTypeParametersMap.empty()))
  }

  def unknownAst(node: Node): Ast = Ast(unknownNode(node, node.toString))

}
