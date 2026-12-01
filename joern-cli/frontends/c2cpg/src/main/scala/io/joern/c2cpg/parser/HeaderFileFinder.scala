package io.joern.c2cpg.parser

import io.joern.c2cpg.C2Cpg.DefaultIgnoredFolders
import io.joern.c2cpg.Config
import io.joern.x2cpg.SourceFiles
import io.shiftleft.semanticcpg.utils.FileUtil.*
import org.jline.utils.Levenshtein

import java.nio.file.{Path, Paths}
import java.util.concurrent.ConcurrentHashMap
import scala.util.Try

class HeaderFileFinder(config: Config) {

  private val nameToPathMap: Map[String, List[String]] = SourceFiles
    .determine(
      config.inputPath,
      FileDefaults.HeaderFileExtensions,
      ignoredDefaultRegex = Option(DefaultIgnoredFolders),
      ignoredFilesRegex = Option(config.ignoredFilesRegex),
      ignoredFilesPath = Option(config.ignoredFiles)
    )
    .map(path => Paths.get(path))
    .groupMap(_.fileName)(_.toString)

  private val includeCache  = new ConcurrentHashMap[(String, String), List[String]]()
  private val realPathCache = new ConcurrentHashMap[String, Option[Path]]()

  /** Finds a header by its file name for an include (`a/types.h`) that CDT's include search did not find.
    *
    *   1. The candidates are the code base's headers with the include's file name, except `includer` itself.
    *   2. They are ranked by edit distance to `askedAt`, the first place CDT looked for the include, or else to the
    *      path the include would have next to `includer`.
    *   3. The best candidate is answered, unless it is in `reading`. The content provider passes the headers its unit
    *      has open as `reading` when an includer asks again for an include it asked for before. A candidate that is
    *      still open then means the include leads back into that header, as two `#include_next` wrappers of one header
    *      do, and nothing is answered.
    */
  def find(
    include: String,
    includer: Option[String],
    askedAt: Option[String] = None,
    reading: Set[String] = Set.empty
  ): Option[String] = {
    val includerReal = includer.flatMap(realPath)
    val directory    = includer.flatMap(file => Option(Paths.get(file).getParent)).fold("")(_.toString)
    val reference    =
      askedAt.getOrElse(if (directory.isEmpty) include else Paths.get(directory).resolve(include).toString)
    val open = reading.flatMap(realPath)
    // the ranking depends on the place asked only, so the files of one directory share it
    includeCache
      .computeIfAbsent((include, reference), _ => ranked(include, reference))
      .find(candidate => includerReal.isEmpty || realPath(candidate) != includerReal)
      .filterNot(best => realPath(best).exists(open.contains))
  }

  /** The file name of an include or a path, as both are written with `/` or the platform's separator. */
  private[parser] def fileName(path: String): String =
    path.substring(path.lastIndexWhere(char => char == '/' || char == '\\') + 1)

  private def ranked(include: String, reference: String): List[String] = {
    nameToPathMap
      .getOrElse(fileName(include), Nil)
      .map(candidate => (candidate, Levenshtein.distance(candidate, reference)))
      .sortBy(_._2)
      .map(_._1)
  }

  // a header is compared by the file it is, whichever link or spelling of its path reaches it
  private def realPath(path: String): Option[Path] =
    realPathCache.computeIfAbsent(path, _ => Try(Paths.get(path).toRealPath()).toOption)

}
