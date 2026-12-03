package io.shiftleft.semanticcpg.utils

import io.shiftleft.semanticcpg.utils.FileUtil.*
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.util.zip.{ZipEntry, ZipOutputStream}
import scala.jdk.CollectionConverters.*
import scala.util.Using

class FileUtilTests extends AnyWordSpec with Matchers {

  private def writeZip(zip: Path, entries: Seq[(String, String)]): Unit = {
    Using.resource(new ZipOutputStream(Files.newOutputStream(zip))) { zos =>
      entries.foreach { case (name, content) =>
        zos.putNextEntry(new ZipEntry(name))
        zos.write(content.getBytes(StandardCharsets.UTF_8))
        zos.closeEntry()
      }
    }
  }

  "FileUtil.unzipTo" should {

    "extract every entry of an archive with many entries" in {
      FileUtil.usingTemporaryDirectory("unzip-many") { workDir =>
        val n   = 5000
        val zip = workDir.resolve("many.zip")
        writeZip(zip, (0 until n).map(i => s"pkg/cls$i.txt" -> i.toString))

        val dest = Files.createDirectory(workDir.resolve("out"))
        zip.unzipTo(dest)

        val extracted =
          Using.resource(Files.walk(dest))(_.iterator().asScala.count(Files.isRegularFile(_)))
        extracted shouldBe n
      }
    }

    "propagate a mid-extraction failure" in {
      FileUtil.usingTemporaryDirectory("unzip-fail") { workDir =>
        val zip = workDir.resolve("collide.zip")
        writeZip(zip, Seq("a" -> "x", "a/b" -> "y"))

        val dest = Files.createDirectory(workDir.resolve("out"))
        a[Throwable] should be thrownBy zip.unzipTo(dest)
      }
    }
  }

  "FileUtil.isHiddenDirectoryName" should {

    "accept names that start with a dot" in {
      List(".cache", ".git", ".venv", "..cache", ".a").foreach(name =>
        FileUtil.isHiddenDirectoryName(name) shouldBe true
      )
    }

    "not accept other names, `.` and `..`" in {
      List("cache", "src", "a.b", "", ".", "..").foreach(name => FileUtil.isHiddenDirectoryName(name) shouldBe false)
    }
  }

  "FileUtil.walkWithoutHiddenDirectories" should {

    "not descend into hidden directories at any depth" in {
      FileUtil.usingTemporaryDirectory("walk-hidden") { workDir =>
        Seq("a.txt", "src/b.txt", "src/pkg/c.txt", ".cache/d.txt", ".cache/deep/e.txt", "src/.venv/f.txt").foreach {
          file =>
            val path = workDir.resolve(file)
            Files.createDirectories(path.getParent)
            Files.writeString(path, "x")
        }

        val walked = workDir.walkWithoutHiddenDirectories().filter(Files.isRegularFile(_)).map(workDir.relativize(_))
        walked.map(_.toString.replace('\\', '/')).toList.sorted shouldBe List("a.txt", "src/b.txt", "src/pkg/c.txt")
        workDir.walkWithoutHiddenDirectories().map(_.getFileName.toString).exists(_.startsWith(".")) shouldBe false
      }
    }

    "visit hidden files and the start directory, even if it is hidden" in {
      FileUtil.usingTemporaryDirectory("walk-hidden") { workDir =>
        val start = Files.createDirectories(workDir.resolve(".start").resolve("sub"))
        Files.writeString(start.resolve(".hidden-file"), "x")

        val walked = start.getParent.walkWithoutHiddenDirectories().toList
        walked should contain(start.getParent)
        walked should contain(start.resolve(".hidden-file"))
      }
    }
  }
}
