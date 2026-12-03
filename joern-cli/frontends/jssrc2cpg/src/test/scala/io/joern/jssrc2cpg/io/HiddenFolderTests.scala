package io.joern.jssrc2cpg.io

import io.joern.jssrc2cpg.Config
import io.joern.jssrc2cpg.utils.AstGenRunner
import io.shiftleft.semanticcpg.utils.FileUtil
import io.shiftleft.semanticcpg.utils.FileUtil.*
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

import java.nio.file.Files

class HiddenFolderTests extends AnyWordSpec with Matchers {

  /** Runs astgen on a project with hidden folders and returns the files it wrote, relative to the output. */
  private def generatedFiles(config: Config => Config): List[String] = {
    FileUtil.usingTemporaryDirectory("jsHiddenIn") { in =>
      FileUtil.usingTemporaryDirectory("jsHiddenOut") { out =>
        Seq(
          "a.js",
          "sub/b.ts",
          "sub/c.ejs",
          ".cache/d.js",
          ".cache/deep/e.ts",
          ".cache/f.ejs",
          "sub/.venv/g.js",
          "sub/.venv/h.ejs"
        ).foreach { file =>
          val path = in / file
          path.createWithParentsIfNotExists(createParents = true)
          Files.writeString(path, "var x = 1;\n")
        }
        new AstGenRunner(config(Config().withInputPath(in.toString))).execute(out)
        out
          .walk()
          .filter(file => Files.isRegularFile(file) && file.toString.endsWith(".json"))
          .map(out.relativize(_).toString.replace('\\', '/'))
          .toList
          .sorted
      }
    }
  }

  "astgen and the processing of .ejs files" should {

    "not scan hidden folders" in {
      generatedFiles(identity) shouldBe List("a.js.json", "sub/b.ts.json", "sub/c.js.json")
    }

    "not scan hidden folders if the default excludes are disabled" in {
      generatedFiles(_.withDefaultIgnoredFilesRegex(Nil)) shouldBe List("a.js.json", "sub/b.ts.json", "sub/c.js.json")
    }
  }
}
