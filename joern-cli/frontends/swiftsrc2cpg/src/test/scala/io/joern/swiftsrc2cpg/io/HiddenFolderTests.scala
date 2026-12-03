package io.joern.swiftsrc2cpg.io

import io.joern.swiftsrc2cpg.Config
import io.joern.swiftsrc2cpg.utils.AstGenRunner
import io.shiftleft.semanticcpg.utils.FileUtil
import io.shiftleft.semanticcpg.utils.FileUtil.*
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

import java.nio.file.Files

class HiddenFolderTests extends AnyWordSpec with Matchers {

  /** Runs SwiftAstGen on a project with hidden folders and returns the files it wrote, relative to the output. */
  private def generatedFiles(config: Config => Config): List[String] = {
    FileUtil.usingTemporaryDirectory("swiftHiddenIn") { in =>
      FileUtil.usingTemporaryDirectory("swiftHiddenOut") { out =>
        Seq("a.swift", "sub/b.swift", ".cache/c.swift", ".cache/deep/d.swift", "sub/.venv/e.swift").foreach { file =>
          val path = in / file
          path.createWithParentsIfNotExists(createParents = true)
          Files.writeString(path, "let x = 1\n")
        }
        new AstGenRunner(config(Config().withInputPath(in.toString))).execute(out)
        out.walk().filter(Files.isRegularFile(_)).map(out.relativize(_).toString.replace('\\', '/')).toList.sorted
      }
    }
  }

  "SwiftAstGen" should {

    "not parse files in hidden folders" in {
      generatedFiles(identity) shouldBe List("a.swift.json", "sub/b.swift.json")
    }

    "not parse files in hidden folders if the default excludes are disabled" in {
      generatedFiles(_.withDefaultIgnoredFilesRegex(Nil)) shouldBe List("a.swift.json", "sub/b.swift.json")
    }

    "not parse files in hidden folders if an exclude regex of the user is given" in {
      generatedFiles(_.withIgnoredFilesRegex("a\\.swift")) shouldBe List("sub/b.swift.json")
    }
  }
}
