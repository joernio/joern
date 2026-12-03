package io.joern.pysrc2cpg.config

import io.joern.pysrc2cpg.{Py2CpgOnFileSystem, Py2CpgOnFileSystemConfig}
import io.shiftleft.semanticcpg.language.*
import io.shiftleft.semanticcpg.utils.FileUtil
import io.shiftleft.semanticcpg.utils.FileUtil.*
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

import java.nio.file.Files

class HiddenFolderTests extends AnyWordSpec with Matchers {

  private val sources = List(
    "main.py",
    "pkg/a.py",
    ".cache/b.py",
    "pkg/.cache/deep/c.py",
    ".venv/d.py",
    ".venv/pyvenv.cfg",
    ".notvenv/e.py"
  )

  private def scannedFiles(config: Py2CpgOnFileSystemConfig => Py2CpgOnFileSystemConfig): List[String] = {
    FileUtil.usingTemporaryDirectory("pyHiddenIn") { in =>
      FileUtil.usingTemporaryDirectory("pyHiddenOut") { out =>
        sources.foreach { file =>
          val path = in / file
          path.createWithParentsIfNotExists(createParents = true)
          Files.writeString(path, "x = 1\n")
        }
        val cfg = config(Py2CpgOnFileSystemConfig().withInputPath(in.toString).withOutputPath(out.toString))
        val cpg = new Py2CpgOnFileSystem().createCpg(cfg).getOrElse(fail("No CPG was generated!"))
        cpg.file.name.l.map(_.replace(java.io.File.separator, "/")).filterNot(_.startsWith("<")).sorted
      }
    }
  }

  "hidden folders" should {

    "never be scanned, except for a virtual environment the user wants to be scanned" in {
      scannedFiles(identity) shouldBe List("main.py", "pkg/a.py")
      scannedFiles(_.withIgnoreVenvDir(false)) shouldBe List(".venv/d.py", "main.py", "pkg/a.py")
    }

    "never be scanned if the default excludes are disabled" in {
      scannedFiles(_.withDefaultIgnoredFilesRegex(Nil)) shouldBe List("main.py", "pkg/a.py")
      scannedFiles(_.withDefaultIgnoredFilesRegex(Nil).withIgnoreVenvDir(false)) shouldBe
        List(".venv/d.py", "main.py", "pkg/a.py")
    }
  }
}
