package io.joern.c2cpg.passes

import io.joern.c2cpg.C2Cpg
import io.joern.c2cpg.Config
import io.joern.c2cpg.astcreation.AstCreator
import io.joern.c2cpg.parser.CdtParser
import io.joern.c2cpg.parser.CdtParser.HeaderFileParserLanguage
import io.joern.c2cpg.parser.FileDefaults
import io.joern.c2cpg.parser.HeaderFileFinder
import io.joern.c2cpg.parser.JSONCompilationDatabaseParser
import io.joern.c2cpg.parser.JSONCompilationDatabaseParser.CompilationDatabase
import io.joern.x2cpg.SourceFiles
import io.joern.x2cpg.frontendspecific.c2cpg.Defines.{CalledDeclarationTag, DynamicTypeTag, VirtualBaseTag}
import io.joern.x2cpg.report.{Category, Problem, ScanReport, Severity}
import io.joern.x2cpg.utils.TimeUtils
import io.shiftleft.codepropertygraph.generated.Cpg
import io.shiftleft.codepropertygraph.generated.EdgeTypes
import io.shiftleft.codepropertygraph.generated.nodes.{AbstractNode, NewNode, NewTag}
import io.shiftleft.passes.ForkJoinParallelCpgPassWithAccumulator
import io.shiftleft.semanticcpg.language.*
import org.apache.commons.lang3.StringUtils
import org.eclipse.cdt.core.dom.ast.gnu.cpp.GPPLanguage
import org.eclipse.cdt.core.model.ILanguage
import org.slf4j.{Logger, LoggerFactory}

import java.nio.file.{Path, Paths}
import scala.collection.immutable.ListMap
import scala.collection.mutable
import scala.util.Try

object AstCreationPass {

  // LinkedHash* collections: ForkJoinParallelCpgPassWithAccumulator merges accumulators in
  // part (i.e. sorted file) order, so insertion order — and thus iteration order — is
  // deterministic across runs. mergeWith must stay associative for this to hold.
  case class Accumulator(
    usedTypes: mutable.LinkedHashSet[String] = mutable.LinkedHashSet.empty,
    methodDeclarations: mutable.LinkedHashMap[String, FunctionDeclNodePass.MethodInfo] = mutable.LinkedHashMap.empty,
    methodDefinitions: mutable.LinkedHashSet[String] = mutable.LinkedHashSet.empty,
    headerIncludes: mutable.LinkedHashMap[String, HeaderFileParserLanguage] = mutable.LinkedHashMap.empty
  ) {
    def registerType(typeName: String): Unit = usedTypes.add(typeName)

    def registerMethodDeclaration(fullName: String, methodInfo: FunctionDeclNodePass.MethodInfo): Unit = {
      methodDeclarations.getOrElseUpdate(fullName, methodInfo)
    }

    def registerMethodDefinition(fullName: String): Unit = methodDefinitions.add(fullName)

    // Each node with the name and value of each of its tags, from the files whose AST is in the graph
    private[c2cpg] val nodeTags: mutable.ArrayBuffer[(NewNode, String, String)] = mutable.ArrayBuffer.empty

    private[c2cpg] def registerNodeTags(tags: Iterable[(NewNode, String, String)]): Unit = nodeTags ++= tags

    // Per C++ member function's full name, the full names of the member functions CDT finds it overrides
    private[c2cpg] val overriddenMethods: mutable.LinkedHashMap[String, mutable.LinkedHashSet[String]] =
      mutable.LinkedHashMap.empty

    // The full names of the C++ member functions whose overridden member functions CDT cannot find
    private[c2cpg] val overridesUnknown: mutable.LinkedHashSet[String] = mutable.LinkedHashSet.empty

    private[c2cpg] def registerOverriddenMethods(fullName: String, overridden: Iterable[String]): Unit =
      overriddenMethods.getOrElseUpdate(fullName, mutable.LinkedHashSet.empty) ++= overridden

    private[c2cpg] def registerOverridesUnknown(fullName: String): Unit = overridesUnknown.add(fullName)

    /** Updates the parser language information for a header file.
      *
      * This method tracks which language parser (C, C++, or both) should be used for each header file based on where
      * the header is included from. The logic follows:
      *   - If first time seen: Use C parser for headers included from C files, C++ parser for others
      *   - If previously seen in C files only: Keep C parser or upgrade to both parsers if included from C++
      *   - If previously seen in C++ files only: Keep C++ parser or upgrade to both parsers if included from C
      *   - If already seen in both C and C++ files: Keep using both parsers
      *
      * @param foundPath
      *   The full path to the header file being processed
      * @param language
      *   The language to parse it with
      */
    def updateHeaderFileParserLanguage(foundPath: String, language: HeaderFileParserLanguage): Unit = {
      headerIncludes.updateWith(foundPath) {
        case None                           => Some(language)
        case Some(prev) if prev != language => Some(HeaderFileParserLanguage.Both)
        case some                           => some
      }
    }

    def mergeWith(other: Accumulator): Unit = {
      usedTypes ++= other.usedTypes
      other.methodDeclarations.foreach { case (k, v) => methodDeclarations.getOrElseUpdate(k, v) }
      methodDefinitions ++= other.methodDefinitions
      nodeTags ++= other.nodeTags
      other.overriddenMethods.foreach { case (fullName, overridden) => registerOverriddenMethods(fullName, overridden) }
      overridesUnknown ++= other.overridesUnknown
      other.headerIncludes.foreach { case (path, lang) => updateHeaderFileParserLanguage(path, lang) }
    }
  }

  private[c2cpg] def relativeUnderInput(path: String, inputPath: String): String = {
    val relative = SourceFiles.toRelativePath(path, inputPath)
    if (Paths.get(relative).isAbsolute) SourceFiles.toRelativePathIfBelow(path, inputPath)
    else relative
  }

}

class AstCreationPass(
  cpg: Cpg,
  preprocessedFiles: List[String],
  fileExtensions: Set[String],
  config: Config,
  previousAccumulator: Option[AstCreationPass.Accumulator] = None,
  report: ScanReport = new ScanReport()
) extends ForkJoinParallelCpgPassWithAccumulator[(Path, ILanguage), AstCreationPass.Accumulator](cpg) {

  import AstCreationPass.Accumulator

  private val compilationDatabase: Option[CompilationDatabase] =
    config.compilationDatabaseFilename.flatMap(JSONCompilationDatabaseParser.parse(_, report))

  private val logger: Logger = LoggerFactory.getLogger(classOf[AstCreationPass])

  private val headerFileFinder: HeaderFileFinder = new HeaderFileFinder(config)
  private val cdtParser: CdtParser               = new CdtParser(config, headerFileFinder, compilationDatabase)

  private var _finalAccumulator: Accumulator = Accumulator()

  def accumulatedState(): Accumulator = _finalAccumulator

  def typesSeen(): Set[String] = _finalAccumulator.usedTypes.toSet

  // ListMap preserves the accumulator's deterministic insertion order; `toMap` would
  // re-hash into an unordered immutable.HashMap
  def unhandledMethodDeclarations(): Map[String, FunctionDeclNodePass.MethodInfo] =
    ListMap.from(_finalAccumulator.methodDeclarations.filterNot { case (k, _) =>
      _finalAccumulator.methodDefinitions.contains(k)
    })

  def headerIncludes(): Map[String, HeaderFileParserLanguage] = _finalAccumulator.headerIncludes.toMap

  override def createAccumulator(): Accumulator = Accumulator()

  override def mergeAccumulator(left: Accumulator, right: Accumulator): Unit = left.mergeWith(right)

  override def onAccumulatorComplete(builder: DiffGraphBuilder, accumulator: Accumulator): Unit = {
    tagNodes(builder, accumulator.nodeTags)
    accumulator.nodeTags.clear()
    previousAccumulator.foreach(accumulator.mergeWith)
    _finalAccumulator = accumulator
  }

  /** Tags each class's TYPE_DECL with its virtual bases and each virtual call with the declaration it names and, in a
    * constructor or destructor, its object's dynamic type. All nodes with the same tag name and value, in this pass and
    * in earlier ones, share one tag.
    */
  private def tagNodes(builder: DiffGraphBuilder, nodeTags: Iterable[(NewNode, String, String)]): Unit = {
    val tags = mutable.HashMap.from[(String, String), AbstractNode](
      cpg.tag.nameExact(VirtualBaseTag, CalledDeclarationTag, DynamicTypeTag).map(tag => (tag.name, tag.value) -> tag)
    )
    nodeTags.foreach { case (node, name, value) =>
      val tag = tags.getOrElseUpdate(
        (name, value), {
          val newTag = NewTag().name(name).value(value)
          builder.addNode(newTag)
          newTag
        }
      )
      builder.addEdge(node, tag, EdgeTypes.TAGGED_BY)
    }
  }

  override def generateParts(): Array[(Path, ILanguage)] = {
    val headerLanguages = includedHeaderLanguages()
    val sourceFiles     = if (config.compilationDatabaseFilename.isEmpty) {
      sourceFilesFromDirectory()
    } else if (previousAccumulator.nonEmpty) {
      val configuredHeaders = sourceFilesFromCompilationDatabase(config.compilationDatabaseFilename.get)
      sourceFilesFromHeaders(headerLanguages.keys ++ configuredHeaders)
    } else {
      sourceFilesFromCompilationDatabase(config.compilationDatabaseFilename.get)
    }
    sourceFiles.flatMap { file =>
      val path = Paths.get(file).toAbsolutePath
      CdtParser.languageMappingForSourceFile(path, headerLanguages, config)
    }
  }

  private def includedHeaderLanguages(): Map[String, HeaderFileParserLanguage] = {
    val headers = previousAccumulator.fold(Map.empty[String, HeaderFileParserLanguage])(_.headerIncludes.toMap)
    if (config.compilationDatabaseFilename.isEmpty) headers
    else {
      headers.toVector
        .flatMap { (file, language) => Try(Paths.get(file).toRealPath()).toOption.map(_.toString -> language) }
        .groupMap(_._1)(_._2)
        .map { (file, languages) =>
          val distinct = languages.distinct
          file -> (if (distinct.size == 1) distinct.head else HeaderFileParserLanguage.Both)
        }
    }
  }

  private def isBelowInputPath(path: Path, inputRoot: Path): Boolean = {
    // ponytail: O(1) startsWith when paths share canonicalization; toRelativePath covers Windows 8.3 vs long names.
    path.startsWith(inputRoot) ||
    !Paths.get(SourceFiles.toRelativePath(path.toString, config.inputPath)).isAbsolute
  }

  private def sourceFilesFromHeaders(headers: Iterable[String]): Array[String] = {
    val inputRoot = Paths.get(config.inputPath).toRealPath()
    val files     = headers.iterator
      .flatMap(file => Try(Paths.get(file).toRealPath()).toOption)
      .filter(path =>
        isBelowInputPath(path, inputRoot) && fileExtensions.exists(StringUtils.endsWithIgnoreCase(path.toString, _))
      )
      .map(_.toString)
      .toList
      .distinct
      .sorted
    SourceFiles
      .filterFiles(
        files,
        inputRoot.toString,
        ignoredDefaultRegex = Option(C2Cpg.DefaultIgnoredFolders),
        ignoredFilesRegex = Option(config.ignoredFilesRegex),
        ignoredFilesPath = Option(config.ignoredFiles)
      )
      .toArray
  }

  private def sourceFilesFromDirectory(): Array[String] = {
    val allSourceFiles = SourceFiles
      .determine(
        config.inputPath,
        fileExtensions,
        ignoredDefaultRegex = Option(C2Cpg.DefaultIgnoredFolders),
        ignoredFilesRegex = Option(config.ignoredFilesRegex),
        ignoredFilesPath = Option(config.ignoredFiles)
      )
      .toArray
    if (config.withPreprocessedFiles) {
      allSourceFiles.filter {
        case f if !FileDefaults.hasPreprocessedFileExtension(f) =>
          val fAsPreprocessedFile = s"${f.substring(0, f.lastIndexOf("."))}${FileDefaults.PreprocessedExt}"
          !preprocessedFiles.exists { sourceFile => f != sourceFile && sourceFile == fAsPreprocessedFile }
        case _ => true
      }
    } else {
      allSourceFiles
    }
  }

  private def sourceFilesFromCompilationDatabase(compilationDatabaseFile: String): Array[String] = {
    compilationDatabase match {
      case Some(db) =>
        val files         = db.commands.map(_.compiledFile()).toList
        val filteredFiles = files.filter(f => fileExtensions.exists(StringUtils.endsWithIgnoreCase(f, _)))
        SourceFiles
          .filterFiles(
            filteredFiles,
            config.inputPath,
            ignoredDefaultRegex = Option(C2Cpg.DefaultIgnoredFolders),
            ignoredFilesRegex = Option(config.ignoredFilesRegex),
            ignoredFilesPath = Option(config.ignoredFiles)
          )
          .toArray
      case None =>
        report.warn(
          Category.Other,
          "The compilation database contains no source files. CPG will be empty.",
          Some(compilationDatabaseFile),
          logger = logger
        )
        Array.empty
    }
  }

  private def suffixFromLanguage(relPath: String, language: ILanguage): String = {
    if (FileDefaults.hasCHeaderFileExtension(relPath) && language.isInstanceOf[GPPLanguage]) { "<cpp>" }
    else ""
  }

  override def runOnPart(
    diffGraph: DiffGraphBuilder,
    fileAndLanguage: (Path, ILanguage),
    accumulator: Accumulator
  ): Unit = {
    val (path, language)   = fileAndLanguage
    val relPath            = AstCreationPass.relativeUnderInput(path.toString, config.inputPath)
    val (gotCpg, duration) = TimeUtils.time {
      val parseResult = cdtParser.parse(path, language, accumulator)
      parseResult match {
        case Some(translationUnit) =>
          val fileLOC = translationUnit.getRawSignature.linesIterator.size
          report.addReportInfo(relPath, fileLOC, parsed = true)
          try {
            val languageSuffix = suffixFromLanguage(relPath, language)
            val localDiff      =
              new AstCreator(relPath, accumulator, config, translationUnit, headerFileFinder, languageSuffix)(
                config.schemaValidation
              ).createAst()
            diffGraph.absorb(localDiff)
            logger.debug(s"Processed ‘$relPath’")
            true
          } catch {
            case oom: OutOfMemoryError =>
              report.error(
                Category.FileProcessing,
                "Ran out of memory while processing the file",
                Some(relPath),
                Some(oom),
                logger
              )
              false
            case s: StackOverflowError =>
              /**   - Eclipse CDT’s C/C++ type inference/analysis is heavily recursive. For certain real-world inputs
                *     this can create extremely deep call stacks and trigger a JVM `StackOverflowError`.
                *   - `StackOverflowError` is a `VirtualMachineError`. Without an explicit catch, failing type analysis
                *     in a single problematic file would crash the whole process.
                */
              report.warn(Category.FileProcessing, "Failed to process the file", Some(relPath), Some(s), logger)
              false
            case other: Throwable =>
              report.warn(Category.FileProcessing, "Failed to process the file", Some(relPath), Some(other), logger)
              false
          }
        case None =>
          // CdtParser already logged the reason
          report.record(Problem(Severity.Warning, Category.FileParse, "Failed to parse the file", Some(relPath)))
          false
      }
    }
    report.updateReport(relPath, gotCpg, duration)
  }

}
