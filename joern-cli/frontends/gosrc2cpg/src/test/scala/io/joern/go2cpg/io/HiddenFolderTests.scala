package io.joern.go2cpg.io

import io.joern.gosrc2cpg.Config
import io.joern.gosrc2cpg.utils.GoAstGenRunner
import io.shiftleft.semanticcpg.utils.FileUtil
import io.shiftleft.semanticcpg.utils.FileUtil.*
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

import java.nio.file.{Files, Path}

class HiddenFolderTests extends AnyWordSpec with Matchers {

  private val goFile = "package a\nfunc Foo() int { return 1 }\n"

  /** Runs goastgen on a project with hidden folders and returns the files it wrote, relative to the output. */
  private def generatedFiles(config: Config => Config): List[String] = {
    FileUtil.usingTemporaryDirectory("goHiddenIn") { in =>
      FileUtil.usingTemporaryDirectory("goHiddenOut") { out =>
        Seq("go.mod", "main.go", "pkg/a.go", ".cache/c.go", ".cache/deep/d.go", "pkg/.venv/e.go").foreach { file =>
          val path = in / file
          path.createWithParentsIfNotExists(createParents = true)
          Files.writeString(path, if (file == "go.mod") "module example.com/m\ngo 1.18\n" else goFile)
        }
        val runner = new GoAstGenRunner(config(Config().withInputPath(in.toString)))
        runner.executeForGo(out)
        // look at what goastgen wrote, not at what is reported: it must not even scan the folders
        out.walk().filter(Files.isRegularFile(_)).map(out.relativize(_).toString.replace('\\', '/')).toList.sorted
      }
    }
  }

  "goastgen" should {

    "not scan hidden folders" in {
      generatedFiles(identity) shouldBe List("go.mod.json", "main.go.json", "pkg/a.go.json")
    }

    "not scan hidden folders if the default excludes are disabled" in {
      generatedFiles(_.withDefaultIgnoredFilesRegex(Nil)) shouldBe List("go.mod.json", "main.go.json", "pkg/a.go.json")
    }

    "not scan hidden folders if an exclude regex of the user is given" in {
      generatedFiles(_.withIgnoredFilesRegex("main\\.go")) shouldBe List("go.mod.json", "pkg/a.go.json")
    }

    "not scan hidden folders if the exclude regex of the user cannot be compiled by goastgen" in {
      val files = generatedFiles(_.withIgnoredFilesRegex("(?!pkg/).*main\\.go"))
      files.filter(_.split('/').exists(_.startsWith("."))) shouldBe empty
      files should contain("pkg/a.go.json")
    }
  }
}
