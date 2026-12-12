package io.joern.c2cpg.passes.ast

import io.joern.c2cpg.testfixtures.C2CpgSuite
import io.shiftleft.codepropertygraph.generated.ModifierTypes
import io.shiftleft.codepropertygraph.generated.nodes.{Local, Modifier}
import io.shiftleft.semanticcpg.language.*

class AggregateMetadataTests extends C2CpgSuite {

  private def finalLocal(local: Local): Boolean =
    local.astChildren.collect { case modifier: Modifier => modifier.modifierType }.contains(ModifierTypes.FINAL)

  "C aggregate metadata" should {
    "distinguish immutable storage from a const pointee and volatile storage" in {
      val cpg = code("""
        |const int fixed = 1;
        |int *const fixed_pointer = 0;
        |const int *mutable_pointer = 0;
        |const volatile int changing = 0;
        |""".stripMargin)

      finalLocal(cpg.local.nameExact("fixed").head) shouldBe true
      finalLocal(cpg.local.nameExact("fixed_pointer").head) shouldBe true
      finalLocal(cpg.local.nameExact("mutable_pointer").head) shouldBe false
      finalLocal(cpg.local.nameExact("changing").head) shouldBe false
    }

    "distinguish C structs from unions without tagging C++ records" in {
      val cpg = code(
        """
        |struct record { int value; };
        |union choice { int first; int second; };
        |""".stripMargin,
        "records.c"
      )
        .moreCode("struct cpp_record { int value; };", "records.cpp")

      cpg.typeDecl.nameExact("record").tag.nameExact("AGGREGATE_KIND").value.l shouldBe List("struct")
      cpg.typeDecl.nameExact("choice").tag.nameExact("AGGREGATE_KIND").value.l shouldBe List("union")
      cpg.typeDecl.nameExact("cpp_record").tag.nameExact("AGGREGATE_KIND") shouldBe empty
    }

    "distinguish bit fields from ordinary members with the same base type" in {
      val cpg = code("""
        |struct flags { unsigned int bit : 1; unsigned int whole; };
        |const struct flags flags = { .bit = 2 };
        |""".stripMargin)

      cpg.member.nameExact("bit").tag.nameExact("BIT_FIELD").value.toSet shouldBe Set("true")
      cpg.member.nameExact("whole").tag.nameExact("BIT_FIELD") shouldBe empty
    }
  }
}
