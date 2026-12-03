package io.joern.x2cpg

import io.joern.x2cpg.utils.ExcludeRegex
import io.shiftleft.semanticcpg.utils.FileUtil.*
import org.slf4j.LoggerFactory

import java.io.FileNotFoundException
import java.nio.file.{FileVisitOption, FileVisitResult, FileVisitor, Files, LinkOption, Path, Paths}
import java.nio.file.attribute.BasicFileAttributes
import scala.jdk.CollectionConverters.{IteratorHasAsScala, SetHasAsJava}
import scala.util.matching.Regex
import scala.util.Try

object SourceFiles {

  private val logger = LoggerFactory.getLogger(getClass)

  // Max. size for Array[Byte] in JVM is Integer.MAX_VALUE, but String can hold at most Integer.MAX_VALUE - 2 bytes
  private[x2cpg] val DefaultMaxFileSizeBytes: Long = Integer.MAX_VALUE - 2L

  private def DefaultMaxFileSizeString: String = s"${DefaultMaxFileSizeBytes}B"

  /** A failsafe implementation of a [[FileVisitor]] that continues iterating through files even if an [[IOException]]
    * occurs during traversal.
    *
    * This visitor determines during traversal whether a given file should be excluded based on several criteria, such
    * as matching default ignore patterns, specific file name patterns, or explicit file paths to ignore. It does not
    * descent into folders matching such ignore patterns. Hidden folders, i.e., folders whose name starts with a dot
    * (e.g., `.cache`), are never entered, whatever the ignore patterns are.
    *
    * This class is useful in scenarios where file traversal must be resilient to errors, such as accessing files with
    * restricted permissions or encountering corrupted file entries.
    *
    * @param inputPath
    *   The root path from which the file traversal starts.
    * @param ignoredDefaultRegex
    *   Optional sequence of regular expressions to filter out default ignored file patterns.
    * @param ignoredFilesRegex
    *   Optional regular expression to filter out specific files based on their names.
    * @param ignoredFilesPath
    *   Optional sequence of file paths to exclude from traversal explicitly.
    * @param allowHiddenFolder
    *   Decides for a hidden folder whether to enter it nevertheless, see [[determine]].
    */
  private final class FailsafeFileVisitor(
    inputPath: String,
    sourceFileExtensions: Set[String],
    ignoredDefaultRegex: Option[Seq[Regex]] = None,
    ignoredFilesRegex: Option[Regex] = None,
    ignoredFilesPath: Option[Seq[String]] = None,
    allowHiddenFolder: Path => Boolean = _ => false
  ) extends FileVisitor[Path] {

    private val seenFiles = scala.collection.mutable.ArrayBuffer.empty[Path]

    def files(): Array[Path] = seenFiles.map(_.toAbsolutePath.normalize()).toArray

    private val rootPath = Paths.get(inputPath)

    override def preVisitDirectory(dir: Path, attrs: BasicFileAttributes): FileVisitResult = {
      if (dir != rootPath && isHiddenDirectory(dir) && !allowHiddenFolder(dir)) {
        logger.debug(s"'${toRelativePath(dir.toString, inputPath)}' ignored (hidden folder)")
        FileVisitResult.SKIP_SUBTREE
      } else if (isAccepted(dir.toString, inputPath, ignoredDefaultRegex, ignoredFilesRegex, ignoredFilesPath)) {
        FileVisitResult.CONTINUE
      } else {
        FileVisitResult.SKIP_SUBTREE
      }
    }

    override def visitFile(file: Path, attrs: BasicFileAttributes): FileVisitResult = {
      if (
        hasSourceFileExtension(file, sourceFileExtensions) &&
        isAccepted(file.toString, inputPath, ignoredDefaultRegex, ignoredFilesRegex, ignoredFilesPath)
      ) { seenFiles.addOne(file) }
      FileVisitResult.CONTINUE
    }

    override def visitFileFailed(file: Path, exc: java.io.IOException): FileVisitResult = {
      exc match {
        case _: java.nio.file.FileSystemLoopException => logger.warn(s"Ignoring '$file' (cyclic symlink)")
        case other                                    => logger.warn(s"Ignoring '$file'", other)
      }
      FileVisitResult.CONTINUE
    }

    override def postVisitDirectory(dir: Path, exc: java.io.IOException): FileVisitResult = FileVisitResult.CONTINUE
  }

  private def isIgnoredByFileList(filePath: String, ignoredFiles: Seq[String]): Boolean = {
    val filePathFile = Paths.get(filePath)
    if (!Files.exists(filePathFile) || !Files.isReadable(filePathFile)) {
      logger.debug(s"'$filePath' ignored (not readable or broken symlink)")
      return true
    }
    val isInIgnoredFiles = ignoredFiles.exists { ignorePath =>
      val ignorePathFile         = Paths.get(ignorePath)
      val containsIgnoreFilePath =
        Files.isDirectory(ignorePathFile) && filePathFile.startsWith(ignorePathFile) && ignorePathFile != filePathFile

      Files.exists(ignorePathFile) && (containsIgnoreFilePath || Files.isSameFile(ignorePathFile, filePathFile))
    }
    if (isInIgnoredFiles) {
      logger.debug(s"'$filePath' ignored (--exclude)")
      true
    } else {
      false
    }
  }

  private def isIgnoredByDefaultRegex(filePath: String, inputPath: String, ignoredDefaultRegex: Seq[Regex]): Boolean = {
    val relPath = toRelativePath(filePath, inputPath)
    if (ignoredDefaultRegex.exists(_.matches(relPath))) {
      logger.debug(s"'$relPath' ignored by default")
      true
    } else {
      false
    }
  }

  private def isIgnoredByRegex(filePath: String, inputPath: String, ignoredFilesRegex: Regex): Boolean = {
    if (ExcludeRegex.matchesRelative(ignoredFilesRegex, filePath, inputPath)) {
      logger.debug(s"'${toRelativePath(filePath, inputPath)}' ignored (--exclude-regex)")
      true
    } else {
      false
    }
  }

  /** Returns true if `file` is a regular file whose size exceeds `DefaultMaxFileSizeBytes`.
    *
    * Directories and non-regular files (e.g., devices, sockets) are treated as not too large. If the size cannot be
    * determined (e.g., due to an `IOException`), this function returns `false`.
    *
    * @param file
    *   Path to the file to check.
    */
  private def isTooLarge(file: String): Boolean = {
    val path = Paths.get(file)
    if (Files.isDirectory(path) || !Files.isRegularFile(path)) return false
    Try {
      val size     = Files.size(path)
      val tooLarge = size > DefaultMaxFileSizeBytes
      if (tooLarge) {
        logger.warn(s"'$file' ignored (too large: ${size}B > $DefaultMaxFileSizeString)")
      }
      tooLarge
    }.getOrElse(false)
  }

  private def isHiddenDirectory(dir: Path): Boolean =
    Option(dir.getFileName).exists(name => isHiddenDirectoryName(name.toString))

  /** Whether `file` is located below a hidden folder, i.e., a folder whose name starts with a dot (e.g., `.cache`),
    * between `inputPath` and `file`. The folders of `inputPath` itself and of paths outside of it are not considered:
    * pointing the input to a hidden folder explicitly is the way to scan it.
    *
    * @param allowHiddenFolder
    *   Decides for a hidden folder (as a path below `inputPath`) whether it does not count, see [[determine]].
    */
  def isInHiddenFolder(file: String, inputPath: String, allowHiddenFolder: Path => Boolean = _ => false): Boolean = {
    val relativeOrOutside = Paths.get(toRelativePath(file, inputPath))
    if (relativeOrOutside.isAbsolute) {
      false
    } else {
      val root    = Paths.get(inputPath)
      val folders = Option(relativeOrOutside.getParent).map(_.iterator().asScala.toList).getOrElse(Nil)
      folders.indices.exists { i =>
        isHiddenDirectoryName(folders(i).toString) && !allowHiddenFolder(
          folders.take(i + 1).foldLeft(root)(_.resolve(_))
        )
      }
    }
  }

  /** Applies the ignore rules that can be configured. Hidden folders are not covered, see [[filterFile]]. */
  private def isAccepted(
    file: String,
    inputPath: String,
    ignoredDefaultRegex: Option[Seq[Regex]],
    ignoredFilesRegex: Option[Regex],
    ignoredFilesPath: Option[Seq[String]]
  ): Boolean =
    !isTooLarge(file)
      && !ignoredDefaultRegex.exists(isIgnoredByDefaultRegex(file, inputPath, _))
      && !ignoredFilesRegex.exists(isIgnoredByRegex(file, inputPath, _))
      && !ignoredFilesPath.exists(isIgnoredByFileList(file, _))

  /** Filters a file based on the provided ignore rules.
    *
    * This method determines whether a given file should be excluded from processing based on several criteria, such as
    * matching default ignore patterns, specific file name patterns, or explicit file paths to ignore.
    *
    * A file below a hidden folder, i.e., a folder whose name starts with a dot (e.g., `.cache`), is always excluded.
    * This does not depend on the ignore rules, so it also holds if the default ones are disabled.
    *
    * @param file
    *   The file name or path to evaluate.
    * @param inputPath
    *   The root input path for the file traversal.
    * @param ignoredDefaultRegex
    *   Optional sequence of regular expressions defining default file patterns to ignore.
    * @param ignoredFilesRegex
    *   Optional regular expression defining specific file name patterns to ignore.
    * @param ignoredFilesPath
    *   Optional sequence of file paths to explicitly exclude.
    * @param allowHiddenFolder
    *   Decides for a hidden folder whether to treat it like any other folder, see [[determine]].
    * @return
    *   `true` if the file is accepted, i.e., does not match any of the ignore criteria, `false` otherwise.
    */
  def filterFile(
    file: String,
    inputPath: String,
    ignoredDefaultRegex: Option[Seq[Regex]] = None,
    ignoredFilesRegex: Option[Regex] = None,
    ignoredFilesPath: Option[Seq[String]] = None,
    allowHiddenFolder: Path => Boolean = _ => false
  ): Boolean = {
    if (isInHiddenFolder(file, inputPath, allowHiddenFolder)) {
      logger.debug(s"'${toRelativePath(file, inputPath)}' ignored (hidden folder)")
      false
    } else {
      isAccepted(file, inputPath, ignoredDefaultRegex, ignoredFilesRegex, ignoredFilesPath)
    }
  }

  /** Filters a list of files based on the provided ignore rules.
    *
    * This method applies [[filterFile]] to each file in the input list, returning only those files that do not match
    * any of the ignore criteria.
    *
    * @param files
    *   The list of file names or paths to evaluate.
    * @param inputPath
    *   The root input path for the file traversal.
    * @param ignoredDefaultRegex
    *   Optional sequence of regular expressions defining default file patterns to ignore.
    * @param ignoredFilesRegex
    *   Optional regular expression defining specific file name patterns to ignore.
    * @param ignoredFilesPath
    *   Optional sequence of file paths to explicitly exclude.
    * @return
    *   A filtered list of files that do not match the ignore criteria.
    */
  def filterFiles(
    files: List[String],
    inputPath: String,
    ignoredDefaultRegex: Option[Seq[Regex]] = None,
    ignoredFilesRegex: Option[Regex] = None,
    ignoredFilesPath: Option[Seq[String]] = None,
    allowHiddenFolder: Path => Boolean = _ => false
  ): List[String] =
    files.filter(filterFile(_, inputPath, ignoredDefaultRegex, ignoredFilesRegex, ignoredFilesPath, allowHiddenFolder))

  private def hasSourceFileExtension(file: Path, sourceFileExtensions: Set[String]): Boolean =
    sourceFileExtensions.exists(ext => file.toString.endsWith(ext))

  /** Determines a sorted list of file paths in a directory that match the specified criteria.
    *
    * @param inputPath
    *   The root directory to search for files.
    * @param sourceFileExtensions
    *   A set of file extensions to include in the search.
    * @param ignoredDefaultRegex
    *   An optional sequence of regular expressions for default files to ignore.
    * @param ignoredFilesRegex
    *   An optional regular expression for additional files to ignore.
    * @param ignoredFilesPath
    *   An optional sequence of specific file paths to ignore.
    * @param allowHiddenFolder
    *   Hidden folders are never entered by default. A frontend that knows a hidden folder to hold sources of the
    *   project (e.g., a Python virtual environment the user asked to scan) can return true for it here. It is called
    *   with the path of the hidden folder, which starts with `inputPath`. Only use this for a narrow, deliberate
    *   exception, never to allow all hidden folders.
    * @param visitOptions
    *   Implicit parameter defining the options for visiting the file tree. Defaults to `VisitOptions.follow`, which
    *   follows symbolic links.
    * @return
    *   A sorted `List[String]` of file paths matching the criteria.
    *
    * This function traverses the file tree starting at the given `inputPath` and collects file paths that:
    *   - Have extensions specified in `sourceFileExtensions`.
    *   - Are not ignored based on `ignoredDefaultRegex`, `ignoredFilesRegex`, or `ignoredFilesPath`.
    *
    * It uses a custom `FailsafeFileVisitor` to handle the filtering logic and `Files.walkFileTree` to perform the
    * traversal. Hidden folders, i.e., folders whose name starts with a dot (e.g., `.cache`), below `inputPath` are
    * never entered, whatever the ignore parameters are.
    *
    * Example usage:
    * {{{
    * val files = determine(
    *   inputPath = "/path/to/dir",
    *   sourceFileExtensions = Set(".scala", ".java"),
    *   ignoredDefaultRegex = Some(Seq(".*\\.tmp".r)),
    *   ignoredFilesRegex = Some(".*_backup\\.scala".r),
    *   ignoredFilesPath = Some(Seq("/path/to/dir/ignore_me.scala"))
    * )
    * println(files)
    * }}}
    * @throws java.io.FileNotFoundException
    *   if the `inputPath` does not exist or is not readable.
    * @see
    *   [[FailsafeFileVisitor]] for details on the visitor used to process files.
    */
  def determine(
    inputPath: String,
    sourceFileExtensions: Set[String],
    ignoredDefaultRegex: Option[Seq[Regex]] = None,
    ignoredFilesRegex: Option[Regex] = None,
    ignoredFilesPath: Option[Seq[String]] = None,
    allowHiddenFolder: Path => Boolean = _ => false
  )(implicit visitOptions: Seq[FileVisitOption] = Seq(FileVisitOption.FOLLOW_LINKS)): List[String] = {
    val dir = Paths.get(inputPath)
    assertExists(dir)
    val visitor = new FailsafeFileVisitor(
      dir.toString,
      sourceFileExtensions,
      ignoredDefaultRegex,
      ignoredFilesRegex,
      ignoredFilesPath,
      allowHiddenFolder
    )
    Files.walkFileTree(dir, visitOptions.toSet.asJava, Int.MaxValue, visitor)
    val matchingFiles = visitor.files().map(_.toString)
    matchingFiles.toList.sorted
  }

  /** Asserts that a given file exists and is readable.
    *
    * This method validates the existence and readability of the specified file. If the file does not exist or is not
    * readable, it logs an error and throws a [[FileNotFoundException]].
    *
    * @param file
    *   The file to validate.
    * @throws FileNotFoundException
    *   if the file does not exist or is not readable.
    */
  private def assertExists(file: Path): Unit = {
    if (!Files.exists(file)) {
      logger.error(s"Source input path does not exist: ${file.toString}")
      throw FileNotFoundException("Invalid source path provided!")
    }
    if (!Files.isReadable(file)) {
      logger.error(s"Source input path exists, but is not readable: ${file.toString}")
      throw FileNotFoundException("Invalid source path provided!")
    }
  }

  /** Constructs an absolute path against rootPath. If the given path is already absolute this path is returned
    * unaltered. Otherwise, "rootPath / path" is returned.
    */
  def toAbsolutePath(path: String, rootPath: String): String = {
    val absolutePath = Paths.get(path) match {
      case p if p.isAbsolute            => p
      case _ if rootPath.endsWith(path) => Paths.get(rootPath)
      case p                            => Paths.get(rootPath, p.toString)
    }
    absolutePath.normalize().toString
  }

  /** Constructs a relative path against rootPath. If the given path is not inside rootPath, path is returned unaltered
    * — unless `allowParentTraversal` is true, in which case the path is still relativised and the result may include
    * `..` segments (e.g. `../sibling/foo.kt`). This is necessary for javasrc and kotlin subproject scans which may
    * include sources from the subprojects dependencies.
    */
  def toRelativePath(path: String, rootPath: String, allowParentTraversal: Boolean = false): String = {
    // Helper to resolve path, using toRealPath() on the part that exists (which resolves Windows 8.3 short names),
    // and keeping the remaining names as they are. A file that does not exist, e.g., because an external tool
    // changed its extension, must resolve in the same way as its directory.
    def resolvePath(pathString: String): Path = {
      val normalized = Paths.get(pathString).toAbsolutePath.normalize()
      Iterator
        .iterate[Path](normalized)(_.getParent)
        .takeWhile(_ != null)
        .collectFirst { case existing if Files.exists(existing, LinkOption.NOFOLLOW_LINKS) => existing }
        .flatMap(existing => Try(existing.toRealPath(LinkOption.NOFOLLOW_LINKS)).toOption.map((existing, _)))
        .map { case (existing, real) => real.resolve(existing.relativize(normalized)) }
        .getOrElse(normalized)
    }

    // Convert to absolute, normalized paths for proper comparison
    val absolutePath = resolvePath(path)
    val projectPath  = resolvePath(rootPath)

    // Use Path.startsWith() instead of String.startsWith() to handle:
    // - Case-insensitive filesystems (Windows, macOS)
    // - Proper path component boundaries
    // - OS-specific path handling
    if (absolutePath.startsWith(projectPath) || allowParentTraversal) {
      if (absolutePath.equals(projectPath)) {
        absolutePath.fileName
      } else {
        projectPath.relativize(absolutePath).toString
      }
    } else {
      path
    }
  }

  /** Makes `file` relative to `rootPath` if it is an absolute path below it, and returns it unaltered otherwise.
    *
    * Unlike [[toRelativePath]] this also matches if only one of the two paths contains a symbolic link, e.g., `/var` on
    * macOS. This is the case for the canonical paths printed by external tools.
    */
  def toRelativePathIfBelow(file: String, rootPath: String): String = {
    val path = Paths.get(file).normalize()
    if (!path.isAbsolute) {
      file
    } else {
      val root  = Paths.get(rootPath)
      val roots = Seq(root, Try(root.toRealPath()).getOrElse(root))
      roots
        .collectFirst { case candidate if path.startsWith(candidate) => candidate.relativize(path).toString }
        .getOrElse(file)
    }
  }

}
