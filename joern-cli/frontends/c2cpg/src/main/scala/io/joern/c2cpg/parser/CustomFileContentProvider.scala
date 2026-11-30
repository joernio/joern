package io.joern.c2cpg.parser

import io.joern.c2cpg.parser.CdtParser.HeaderFileParserLanguage
import io.joern.c2cpg.passes.AstCreationPass
import io.shiftleft.utils.IOUtils
import org.eclipse.cdt.core.dom.ast.IFileNomination
import org.eclipse.cdt.core.parser.ISignificantMacros
import org.eclipse.cdt.core.index.IIndexFileLocation
import org.eclipse.cdt.core.parser.FileContent
import org.eclipse.cdt.internal.core.dom.IIncludeFileResolutionHeuristics
import org.eclipse.cdt.internal.core.parser.IMacroDictionary
import org.eclipse.cdt.internal.core.parser.scanner.InternalFileContent
import org.eclipse.cdt.internal.core.parser.scanner.InternalFileContentProvider

import java.nio.file.Paths
import scala.collection.mutable

class CustomFileContentProvider(
  headerFileFinder: HeaderFileFinder,
  sourceFile: String,
  accumulator: AstCreationPass.Accumulator
) extends InternalFileContentProvider {

  // the headers CDT is reading now, each with how often it is open
  private val open = mutable.HashMap.empty[String, Int]

  // the includes each header has asked the lookup by name for
  private val asked = mutable.HashSet.empty[(String, String)]

  // the places CDT has looked at for the include it is resolving, where nothing was, in the order it looked
  private val missing = mutable.ArrayBuffer.empty[String]

  // CDT asks the content provider for each place an include can be in turn: the including file's directory, then each
  // include path. A header that is in none of them is looked up by its name in the code base, once CDT has tried all
  // of them, through CDT's own hook for that. The header found is read under its own path, so the headers it includes
  // are searched from where it is, and `#pragma once` applies to it.
  setIncludeResolutionHeuristics(new IIncludeFileResolutionHeuristics {
    override def findInclusion(include: String, currentFile: String): String = {
      val askedAt = missing.find(path => headerFileFinder.fileName(path) == headerFileFinder.fileName(include))
      missing.clear()
      // a header asking again while it is open again may be inside a loop that its first answer started
      val again = !asked.add((String.valueOf(currentFile), include))
      val found =
        headerFileFinder.find(include, Option(currentFile), askedAt, if (again) open.keySet.toSet else Set.empty)
      found.orNull
    }
  })

  // CDT asks this for each place it looks at for an active include, before it reads the file there
  override def isIncludedWithPragmaOnceSemantics(path: String): IFileNomination = {
    val once = super.isIncludedWithPragmaOnceSemantics(path)
    if (once != null || getInclusionExists(path)) missing.clear() else missing += path
    once
  }

  // CDT reports a header it read, once it has left it, unless the header has `#pragma once` or an include guard
  override def addLoadedVersions(path: String, reduceVersions: Int, sig: ISignificantMacros): Unit = {
    super.addLoadedVersions(path, reduceVersions, sig)
    open.get(path).foreach(count => if (count > 1) open(path) = count - 1 else open.remove(path))
  }

  // a header read once only is skipped when included again, so it cannot include itself
  override def reportPragmaOnceSemantics(file: String, nomination: IFileNomination): Unit = {
    super.reportPragmaOnceSemantics(file, nomination)
    open.remove(file)
  }

  override def getContentForInclusion(path: String, macroDictionary: IMacroDictionary): InternalFileContent = {
    loadContent(path)
  }

  override def getContentForInclusion(ifl: IIndexFileLocation, astPath: String): InternalFileContent = {
    loadContent(astPath)
  }

  private def loadContent(path: String): InternalFileContent = {
    Option
      .when(getInclusionExists(path))(path)
      .map { foundPath =>
        open(foundPath) = open.getOrElse(foundPath, 0) + 1
        updateHeaderFileParserLanguage(foundPath)
        val content = IOUtils.readLinesInFile(Paths.get(foundPath)).mkString("\n").toArray
        FileContent.create(path, false, content).asInstanceOf[InternalFileContent]
      }
      .orNull
  }

  private def updateHeaderFileParserLanguage(foundPath: String): Unit = {
    if (FileDefaults.hasCHeaderFileExtension(foundPath)) {
      val currentLanguage = if (FileDefaults.hasCFileExtension(sourceFile)) { HeaderFileParserLanguage.C }
      else { HeaderFileParserLanguage.Cpp }
      accumulator.updateHeaderFileParserLanguage(foundPath, currentLanguage)
    }
  }

}
