package io.joern.c2cpg.passes

import io.joern.c2cpg.testfixtures.C2CpgSuite
import io.shiftleft.semanticcpg.language.*

class OriginalTypeNameTests extends C2CpgSuite {

  "Original type names" should {
    "retain declaration identity when duplicate structs and typedefs receive unique full names" in {
      val cpg = code(
        """
        |typedef int member_t;
        |struct modes { member_t first; int second; };
        |struct modes first;
        |""".stripMargin,
        "first.c"
      )
        .moreCode(
          """
          |typedef short member_t;
          |struct modes { int second; member_t first; };
          |struct modes second;
          |""".stripMargin,
          "second.c"
        )

      List("modes", "member_t").foreach { name =>
        val declarations = cpg.typeDecl.nameExact(name).l
        declarations.size shouldBe 2
        declarations.map(_.fullName).distinct.size shouldBe 2
        declarations.flatMap(_.tag.nameExact("ORIGINAL_FULL_NAME").value).toSet shouldBe Set(name)
        declarations.foreach { declaration =>
          declaration.tag
            .nameExact("ORIGINAL_FULL_NAME")
            .value
            .headOption
            .getOrElse(declaration.fullName) shouldBe name
        }
      }
      cpg.local.nameExact("first").typeFullName.toSet shouldBe Set("modes")
      cpg.local.nameExact("second").typeFullName.toSet shouldBe Set("modes")
    }
  }
}
