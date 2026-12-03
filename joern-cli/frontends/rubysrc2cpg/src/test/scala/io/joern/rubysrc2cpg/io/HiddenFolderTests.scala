package io.joern.rubysrc2cpg.io

import io.joern.rubysrc2cpg.{Config, RubySrc2Cpg}
import io.shiftleft.semanticcpg.language.*
import io.shiftleft.semanticcpg.utils.FileUtil
import io.shiftleft.semanticcpg.utils.FileUtil.*
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

import java.nio.file.{Files, Paths}

class HiddenFolderTests extends AnyWordSpec with Matchers {

  private val sources =
    List("main.rb", "pkg/a.rb", ".cache/b.rb", ".cache/deep/c.rb", "pkg/.bundle/d.rb")

  private def parsedFiles(config: Config => Config): List[String] = {
    FileUtil.usingTemporaryDirectory("rubysrc2cpgHidden") { dir =>
      sources.foreach { file =>
        val path = dir / file
        path.createWithParentsIfNotExists(createParents = true)
        Files.writeString(path, "puts 1\n")
      }
      val frontend = new RubySrc2Cpg()
      try {
        val cpg = frontend.createCpg(config(Config().withInputPath(dir.toString))).get
        try {
          cpg.file.name.filter(_.endsWith(".rb")).l.map(_.replace(java.io.File.separator, "/")).sorted
        } finally {
          cpg.close()
        }
      } finally {
        frontend.close()
      }
    }
  }

  private val expected = List("main.rb", "pkg/a.rb")

  "hidden folders" should {

    "never be scanned" in {
      parsedFiles(identity) shouldBe expected
    }

    "never be scanned if the default excludes are disabled" in {
      parsedFiles(_.withDefaultIgnoredFilesRegex(Nil)) shouldBe expected
    }

    "never be scanned if an exclude regex of the user is given" in {
      parsedFiles(_.withIgnoredFilesRegex("main\\.rb")) shouldBe List("pkg/a.rb")
    }
  }
}
