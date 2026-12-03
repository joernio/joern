package io.shiftleft.semanticcpg.utils

import java.io.*
import java.nio.charset.Charset
import java.nio.file.attribute.BasicFileAttributes
import java.nio.file.*
import java.util.zip.{ZipEntry, ZipFile}
import scala.annotation.tailrec
import scala.jdk.CollectionConverters.*
import scala.util.Using
import scala.util.control.NonFatal

object FileUtil {
  def currentWorkingDirectory: Path = Paths.get("").toAbsolutePath.normalize()

  /** Whether a directory with this name is hidden, i.e., its name starts with a dot, e.g., `.cache`, `.git` or `.venv`.
    * Such directories hold caches, tool state and environments, never the sources of the project. They can be huge, so
    * no frontend and no AST generator may scan them. `.` and `..` are not hidden directories.
    */
  def isHiddenDirectoryName(name: String): Boolean = name.startsWith(".") && name != "." && name != ".."

  def newTemporaryFile(prefix: String = "", suffix: String = "", parent: Option[Path] = None): Path = {
    parent match {
      case Some(dir) => Files.createTempFile(dir, prefix, suffix)
      case _         => Files.createTempFile(prefix, suffix)
    }
  }

  def usingTemporaryFile[U](prefix: String = "", suffix: String = "", parent: Option[Path] = None)(f: Path => U): U = {
    val file = newTemporaryFile(prefix, suffix, parent)

    try {
      f(file)
    } finally {
      delete(file, swallowIoExceptions = true)
    }
  }

  def usingTemporaryDirectory[T](prefix: String = "")(f: Path => T): T = {
    val file = Files.createTempDirectory(prefix)
    try {
      f(file)
    } finally {
      try {
        delete(file, swallowIoExceptions = true)
      } catch {
        case NonFatal(_) => // Ensure we don't throw from finally
      }
    }
  }

  def copyFiles(from: Path, to: Path): Unit = {
    if (Files.isDirectory(to)) {
      from.copyToDirectory(to)
    } else {
      from.copyTo(to, StandardCopyOption.REPLACE_EXISTING)
    }
  }

  def deleteOnExit(
    file: Path,
    swallowIOExceptions: Boolean = false,
    linkOptions: LinkOption = LinkOption.NOFOLLOW_LINKS
  ): Unit = {
    try {
      if (Files.isDirectory(file, linkOptions)) {
        val children = Using.resource(Files.newDirectoryStream(file)) { dirStream =>
          dirStream.iterator().asScala.toList
        }

        children.foreach { x =>
          deleteOnExit(x, swallowIOExceptions, linkOptions)
        }
      }

      file.toFile.deleteOnExit()
    } catch {
      case _: IOException if swallowIOExceptions => //
    }
  }

  def delete(
    file: Path,
    swallowIoExceptions: Boolean = false,
    linkOptions: LinkOption = LinkOption.NOFOLLOW_LINKS
  ): Unit = {
    try {
      if (Files.isDirectory(file, linkOptions)) {
        val children = Using.resource(Files.newDirectoryStream(file)) { dirStream =>
          dirStream.iterator().asScala.toList
        }

        // Delete all children first
        children.foreach { child =>
          delete(child, swallowIoExceptions, linkOptions)
        }
      }

      Files.deleteIfExists(file)
    } catch {
      case _: IOException if swallowIoExceptions => // do nothing
    }
  }

  def writeBytes(file: Path, content: Iterable[Byte], bufferSize: Int = 8192): Unit = {
    Using.Manager { use =>
      val fos = use(Files.newOutputStream(file))
      val bos = use(new BufferedOutputStream(fos))
      content.grouped(bufferSize).foreach(buffer => bos.write(buffer.toArray))
      bos.flush()
    }
  }

  implicit class PathExt(p: Path) {
    def absolutePathAsString: String = p.toAbsolutePath.toString

    def /(child: String): Path = {
      p.resolve(child)
    }

    def copyToDirectory(destination: Path): Unit = {
      require(Files.isDirectory(destination), s"${destination} must be a directory")
      copyTo(destination / p.fileName)
    }

    def copyTo(destination: Path, copyOption: StandardCopyOption = StandardCopyOption.COPY_ATTRIBUTES): Unit = {
      if (Files.isDirectory(p)) { // TODO: maxDepth?
        Files.walkFileTree(
          p,
          new SimpleFileVisitor[Path] {
            def newPath(subPath: Path): Path = destination.resolve(p.relativize(subPath))

            override def preVisitDirectory(dir: Path, attrs: BasicFileAttributes) = {
              Files.createDirectories(newPath(dir))
              super.preVisitDirectory(dir, attrs)
            }

            override def visitFile(file: Path, attrs: BasicFileAttributes) = {
              Files.copy(file, newPath(file), copyOption)
              super.visitFile(file, attrs)
            }
          }
        )
      } else {
        Files.copy(p, destination, copyOption)
      }
    }

    def createWithParentsIfNotExists(asDirectory: Boolean = false, createParents: Boolean = false): Path = {
      if (!Files.exists(p)) {
        if (asDirectory) {
          try {
            Files.createDirectories(p)
          } catch {
            case _: FileAlreadyExistsException if Files.isDirectory(p) => // do nothing
          }
          p
        } else {
          if (createParents) Files.createDirectories(p.getParent)
          try {
            Files.createFile(p)
          } catch {
            case _: FileAlreadyExistsException if Files.isRegularFile(p) => // do nothing
          }
          p
        }
      } else {
        p
      }
    }

    def mergeDirectory(directory: Path, copyOptions: StandardCopyOption = StandardCopyOption.COPY_ATTRIBUTES): Unit = {
      require(Files.isDirectory(directory), s"$directory must be a directory")

      p.walk().filter(Files.isRegularFile(_)).foreach { x =>
        val relativePath = x.toString.stripPrefix(s"${p.toString}${java.io.File.separator}")
        val target       = directory / relativePath
        target.getParent.createWithParentsIfNotExists(asDirectory = true, createParents = true)
        Files.move(x, target, copyOptions)
      }
    }

    def unzipTo(
      destination: Path,
      zipFilter: ZipEntry => Boolean = _ => true,
      bufferSize: Int = 8192
    ): destination.type = {
      Using.resource(new ZipFile(p.absolutePathAsString, Charset.defaultCharset())) { zipFile =>
        val entries = zipFile.entries().asScala.filter(zipFilter)

        entries.foreach { entry =>
          val entryName = entry.getName.replace("\\", "/")
          val child     = (destination / entryName).createWithParentsIfNotExists(
            asDirectory = entry.isDirectory,
            createParents = true
          )

          if (!entry.isDirectory) {
            Using.resource(zipFile.getInputStream(entry)) { zipStream =>
              Using.resource(Files.newOutputStream(child)) { outputStream =>
                pipeTo(zipStream, outputStream, Array.ofDim[Byte](bufferSize))
              }
            }
          }
        }
      }

      destination
    }

    /** @return
      *   size of the directory or file
      */
    def size: Long = {
      p.walk()
        .map { f =>
          {
            try {
              Files.size(f)
            } catch {
              case (_: FileNotFoundException | _: NoSuchFileException) if Files.isDirectory(f) => 0L
            }
          }
        }
        .sum
    }

    def listFiles(): Iterator[Path] = Files.list(p).iterator().asScala

    def walk(): Iterator[Path] = Files.walk(p).iterator().asScala

    /** Like [[walk]], but never descends into a hidden directory, i.e., one whose name starts with a dot (e.g.,
      * `.cache`, `.git`, `.venv`), see [[isHiddenDirectoryName]]. `p` itself is always visited, whatever its name is.
      *
      * Unlike [[walk]], this continues if an entry cannot be read (e.g., because of missing permissions) instead of
      * failing the whole traversal. The result is in traversal order, which is file system dependent.
      */
    def walkWithoutHiddenDirectories(): Iterator[Path] = {
      val visited = Seq.newBuilder[Path]
      Files.walkFileTree(
        p,
        new SimpleFileVisitor[Path] {
          override def preVisitDirectory(dir: Path, attrs: BasicFileAttributes): FileVisitResult = {
            if (dir != p && isHiddenDirectoryName(dir.fileName)) {
              FileVisitResult.SKIP_SUBTREE
            } else {
              visited += dir
              FileVisitResult.CONTINUE
            }
          }

          override def visitFile(file: Path, attrs: BasicFileAttributes): FileVisitResult = {
            visited += file
            FileVisitResult.CONTINUE
          }

          override def visitFileFailed(file: Path, exc: IOException): FileVisitResult = FileVisitResult.CONTINUE
        }
      )
      visited.result().iterator
    }

    def hasExtension: Boolean = (Files.isRegularFile(p) || Files.notExists(p)) && p.fileName.contains(".")

    def fileName: String = p.getFileName.toString

    def fileContent: String = fileContent()

    def fileContent(charset: Charset = Charset.defaultCharset()): String = new String(Files.readAllBytes(p), charset)

    def nameOption: Option[String] = Option(p.fileName)

    def parentOption: Option[Path] = Option(p.getParent)

    def nameWithoutExtension(includeAll: Boolean = true): String =
      if (hasExtension) p.fileName.substring(0, indexOfExtension(includeAll)) else p.fileName

    def extension(includeDot: Boolean = true): Option[String] = {
      if (hasExtension) {
        val idx    = p.fileName.lastIndexOf(".")
        val dotIdx = if (includeDot) idx else idx + 1
        Some(p.fileName.substring(dotIdx).toLowerCase)
      } else {
        None
      }
    }

    private def indexOfExtension(includeAll: Boolean): Int =
      if (includeAll) p.fileName.indexOf(".") else p.fileName.lastIndexOf(".")

    // Taken from better.files implementation
    @tailrec final def pipeTo(in: InputStream, out: OutputStream, buffer: Array[Byte]): OutputStream = {
      val n = in.read(buffer)
      if (n > 0) {
        out.write(buffer, 0, n)
        pipeTo(in, out, buffer)
      } else {
        out
      }
    }
  }
}
