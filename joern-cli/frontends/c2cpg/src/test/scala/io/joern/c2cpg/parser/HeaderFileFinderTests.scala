package io.joern.c2cpg.parser

import io.joern.c2cpg.Config
import io.shiftleft.semanticcpg.utils.FileUtil.*
import io.shiftleft.semanticcpg.utils.FileUtil
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

import java.nio.file.Files

class HeaderFileFinderTests extends AnyWordSpec with Matchers {

  "HeaderFileFinder" should {

    "return None for a basename not present in the scanned tree" in {
      FileUtil.usingTemporaryDirectory("headerFileFinder") { dir =>
        Files.writeString(dir / "foo.h", "#pragma once")
        val finder = new HeaderFileFinder(Config().withInputPath(dir.toString))
        finder.find("bar.h", Some((dir / "src" / "x.c").toString)) shouldBe None
      }
    }

    "return the only candidate for a unique basename" in {
      FileUtil.usingTemporaryDirectory("headerFileFinder") { dir =>
        val header = dir / "foo.h"
        Files.writeString(header, "#pragma once")
        val finder = new HeaderFileFinder(Config().withInputPath(dir.toString))
        finder.find("foo.h", Some((dir / "src" / "x.c").toString)) shouldBe Some(header.toString)
      }
    }

    "select the closest match among multiple same-named headers" in {
      FileUtil.usingTemporaryDirectory("headerFileFinder") { dir =>
        val configDirA = dir / "include" / "platform" / "family_0001" / "config"
        val configDirB = dir / "include" / "platform" / "family_0002" / "config"
        Files.createDirectories(configDirA)
        Files.createDirectories(configDirB)
        val headerA = configDirA / "shared_config.h"
        val headerB = configDirB / "shared_config.h"
        Files.writeString(headerA, "#pragma once")
        Files.writeString(headerB, "#pragma once")

        val finder = new HeaderFileFinder(Config().withInputPath(dir.toString))
        // a header next to its includer is the one the includer means
        finder.find("shared_config.h", Some((configDirA / "a.c").toString)) shouldBe Some(headerA.toString)
        finder.find("shared_config.h", Some((configDirB / "b.c").toString)) shouldBe Some(headerB.toString)
        // otherwise the candidate with the smallest edit distance to the path next to the includer
        val includer = dir / "include" / "platform" / "family_0002" / "x.c"
        finder.find("shared_config.h", Some(includer.toString)) shouldBe Some(headerB.toString)
      }
    }
  }

}
