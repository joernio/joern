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

  private val includeCache  = new ConcurrentHashMap[(String, String, String), List[String]]()
  private val realPathCache = new ConcurrentHashMap[String, Option[Path]]()
  private lazy val root     = realPath(config.inputPath)

  /** Finds a header by its name for an include (`a/types.h`) that CDT's include search did not find.
    *
    *   1. The candidates are the code base's headers whose path ends with the include as written, except `includer`
    *      itself. The include is split into its directories and file name at `/` and `\` alike, and compared with each
    *      header's path exactly, in case too, on every host: `A/types.h` does not name `lib/a/types.h`. An absolute
    *      include (`/x.h`, `\x.h`, `\\host\x.h`, `C:x.h`) has no candidates. With no candidate the include stays
    *      unresolved unless `includeBasenameFallback` is enabled, which ranks file-name matches by edit distance to the
    *      attempted include path.
    *   2. A candidate's include directory is its path without the include. Candidates whose include directory holds
    *      `includer` come first, the nearest such directory first. The code base's top directory holds every file, so
    *      it does not count here.
    *   3. The other candidates follow, the one whose include directory shares the deepest directory with `includer`
    *      first, then the one whose include directory is nearest to that shared directory: `lib/include/a/types.h` for
    *      `lib/src/x.c` comes before a top-level `a/types.h`.
    *   4. Among equals, the one closest by edit distance to `askedAt`, the first place CDT looked for the include, or
    *      else to the path the include would have next to `includer`, comes first.
    *   5. The first candidate is answered, unless it is in `reading`. The content provider passes the headers its unit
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
    val realDirectory = includerReal.flatMap(file => Option(file.getParent)).fold("")(_.toString)
    val open          = reading.flatMap(realPath)
    // the ranking depends on the place asked and the includer's directory only, so the files of one directory share it
    includeCache
      .computeIfAbsent((include, reference, realDirectory), _ => ranked(include, reference, realDirectory))
      .find(candidate => includerReal.isEmpty || realPath(candidate) != includerReal)
      .filterNot(best => realPath(best).exists(open.contains))
  }

  /** The file name of an include or a path, as both are written with `/` or the platform's separator. */
  private[parser] def fileName(path: String): String =
    path.substring(path.lastIndexWhere(char => char == '/' || char == '\\') + 1)

  private def ranked(include: String, reference: String, realDirectory: String): List[String] = {
    // an absolute include names one file, which CDT's search has not found
    val absolute = include.startsWith("/") || include.startsWith("\\") || include.matches("[A-Za-z]:.*")
    val written  = components(include)
    written.lastOption.filterNot(_ => absolute).toList.flatMap { name =>
      val includerDirectory                = Option.when(realDirectory.nonEmpty)(Paths.get(realDirectory))
      val named                            = nameToPathMap.getOrElse(name, Nil)
      val ending                           = named.filter(candidate => nameElements(candidate).endsWith(written))
      def distance(candidate: String): Int = Levenshtein.distance(candidate, reference)
      def placement(candidate: String): (Int, Int, Int) = {
        val includeDirectory = realPath(candidate)
          .flatMap(real => Option(real.getParent))
          .flatMap(parent => ancestor(parent, written.size - 1))
        (includeDirectory, includerDirectory) match {
          case (Some(includeDir), Some(includerDir))
              if includerDir.startsWith(includeDir) && !root.contains(includeDir) =>
            (0, -includeDir.getNameCount, 0)
          case (Some(includeDir), Some(includerDir)) =>
            val shared = sharedDepth(includeDir, includerDir)
            (1, -shared, includeDir.getNameCount - shared)
          case _ => (2, 0, 0)
        }
      }
      if (ending.isEmpty && config.includeBasenameFallback) named.sortBy(distance)
      else
        ending
          .map(candidate => (candidate, placement(candidate), distance(candidate)))
          .sortBy { case (_, place, dist) => (place, dist) }
          .map(_._1)
    }
  }

  /** The directories and file name of an include as written, split at `/` and `\` alike, so that every host reads an
    * include the same way, and compared exactly: `.` and empty components are dropped, and `..` drops the component
    * before it.
    */
  private def components(path: String): List[String] =
    path
      .split("[/\\\\]")
      .foldLeft(List.empty[String]) {
        case (kept, "" | ".")                     => kept
        case (last :: kept, "..") if last != ".." => kept
        case (kept, part)                         => part :: kept
      }
      .reverse

  // a header's directories and file name as the file system names them
  private def nameElements(path: String): List[String] = {
    val normalized = Paths.get(path).normalize()
    (0 until normalized.getNameCount).map(index => normalized.getName(index).toString).toList
  }

  private def sharedDepth(one: Path, other: Path): Int =
    if (one.getRoot != other.getRoot) 0
    else
      (0 until math.min(one.getNameCount, other.getNameCount))
        .takeWhile(index => one.getName(index) == other.getName(index))
        .size

  private def ancestor(path: Path, levels: Int): Option[Path] =
    (0 until levels).foldLeft(Option(path))((current, _) => current.flatMap(dir => Option(dir.getParent)))

  // a header is compared by the file it is, whichever link or spelling of its path reaches it
  private def realPath(path: String): Option[Path] =
    realPathCache.computeIfAbsent(path, _ => Try(Paths.get(path).toRealPath()).toOption)

}
