package io.joern.abap2cpg.io

import io.joern.abap2cpg.Config
import io.joern.abap2cpg.parser.AbapAstGenRunner
import io.shiftleft.semanticcpg.utils.FileUtil
import io.shiftleft.semanticcpg.utils.FileUtil.*
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

import java.nio.file.Files

class HiddenFolderTests extends AnyWordSpec with Matchers {

  /** Runs abapgen on a project with hidden folders and returns the files it wrote, relative to the output. */
  private def generatedFiles(config: Config => Config): List[String] = {
    FileUtil.usingTemporaryDirectory("abapHiddenIn") { in =>
      FileUtil.usingTemporaryDirectory("abapHiddenOut") { out =>
        Seq(
          "zhello.prog.abap",
          "sub/zsub.prog.abap",
          "generated/zgen.prog.abap",
          ".cache/zcache.prog.abap",
          ".cache/deep/zdeep.prog.abap",
          "sub/.venv/zvenv.prog.abap"
        ).foreach { file =>
          val path = in / file
          path.createWithParentsIfNotExists(createParents = true)
          Files.writeString(path, "REPORT zhello.\nWRITE 'hello'.\n")
        }
        new AbapAstGenRunner(config(Config().withInputPath(in.toString))).execute(out)
        // look at what abapgen wrote, not at what is reported: it must not even parse the files
        out
          .walk()
          .filter(file => Files.isRegularFile(file) && file.toString.endsWith(".json"))
          .map(out.relativize(_).toString.replace('\\', '/'))
          .toList
          .sorted
      }
    }
  }

  "abapgen" should {

    "not parse files in hidden folders" in {
      generatedFiles(identity) shouldBe
        List("generated/zgen.prog.json", "sub/zsub.prog.json", "zhello.prog.json")
    }

    "not parse files in hidden folders if the default excludes are disabled" in {
      generatedFiles(_.withDefaultIgnoredFilesRegex(Nil)) shouldBe
        List("generated/zgen.prog.json", "sub/zsub.prog.json", "zhello.prog.json")
    }

    "not parse files in hidden folders if an exclude regex of the user is given" in {
      generatedFiles(_.withIgnoredFilesRegex("(.*[/\\\\])?generated")) shouldBe
        List("sub/zsub.prog.json", "zhello.prog.json")
    }

    "pass the exclude regex of the user to abapgen" in {
      generatedFiles(_.withIgnoredFilesRegex("sub[/\\\\].*")) shouldBe
        List("generated/zgen.prog.json", "zhello.prog.json")
    }
  }
}
