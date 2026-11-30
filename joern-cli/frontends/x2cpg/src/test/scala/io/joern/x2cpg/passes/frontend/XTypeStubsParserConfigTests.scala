package io.joern.x2cpg.passes.frontend

import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

class XTypeStubsParserConfigTests extends AnyWordSpec with Matchers {

  "XTypeStubsParserConfig.parse" should {

    "return the default config for an empty command line" in {
      XTypeStubsParserConfig.parse(Seq.empty) shouldBe XTypeStubsParserConfig()
    }

    "read the type stubs file" in {
      XTypeStubsParserConfig.parse(Seq("--type-stubs-file", "stubs.txt")) shouldBe
        XTypeStubsParserConfig(typeStubsFilePath = Some("stubs.txt"))
    }

    "ignore frontend options it does not know" in {
      val args = Seq("--exclude-regex", "vendor/.*", "--type-stubs-file", "stubs.txt", "--no-dummyTypes")
      XTypeStubsParserConfig.parse(args) shouldBe XTypeStubsParserConfig(typeStubsFilePath = Some("stubs.txt"))
    }

    "ignore frontend options when no type stubs file is given" in {
      XTypeStubsParserConfig.parse(Seq("--exclude-regex", "vendor/.*")) shouldBe XTypeStubsParserConfig()
    }
  }
}
