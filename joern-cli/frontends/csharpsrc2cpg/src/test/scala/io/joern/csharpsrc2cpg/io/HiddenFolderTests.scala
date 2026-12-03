package io.joern.csharpsrc2cpg.io

import io.joern.csharpsrc2cpg.Config
import io.joern.csharpsrc2cpg.utils.DotNetAstGenRunner
import io.shiftleft.semanticcpg.utils.FileUtil
import io.shiftleft.semanticcpg.utils.FileUtil.*
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

import java.nio.file.Files

class HiddenFolderTests extends AnyWordSpec with Matchers {

  /** Runs dotnetastgen on a project with hidden folders and returns the files it wrote, relative to the output. */
  private def generatedFiles(config: Config => Config): List[String] = {
    FileUtil.usingTemporaryDirectory("csHiddenIn") { in =>
      FileUtil.usingTemporaryDirectory("csHiddenOut") { out =>
        Seq("a.cs", "sub/b.cs", ".cache/c.cs", ".cache/deep/d.cs", "sub/.venv/e.cs").foreach { file =>
          val path = in / file
          path.createWithParentsIfNotExists(createParents = true)
          Files.writeString(path, "class " + file.replaceAll("\\W", "_") + " { }")
        }
        new DotNetAstGenRunner(config(Config().withInputPath(in.toString).withOutputPath(out.toString))).execute(out)
        // look at what dotnetastgen wrote, not at what is reported: it must not even parse the files
        out
          .walk()
          .filter(file => Files.isRegularFile(file) && file.toString.endsWith(".json"))
          .map(out.relativize(_).toString.replace('\\', '/'))
          .toList
          .sorted
      }
    }
  }

  "dotnetastgen" should {

    "not parse files in hidden folders" in {
      generatedFiles(identity) shouldBe List("a.json", "sub/b.json")
    }

    "not parse files in hidden folders if the default excludes are disabled" in {
      generatedFiles(_.withDefaultIgnoredFilesRegex(Nil)) shouldBe List("a.json", "sub/b.json")
    }

    "not parse files in hidden folders if an exclude regex of the user is given" in {
      generatedFiles(_.withIgnoredFilesRegex("a\\.cs")) shouldBe List("sub/b.json")
    }
  }
}
