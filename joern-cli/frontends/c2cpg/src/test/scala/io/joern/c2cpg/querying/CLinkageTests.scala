package io.joern.c2cpg.querying

import io.joern.c2cpg.testfixtures.C2CpgSuite
import io.shiftleft.codepropertygraph.generated.nodes.Local
import io.shiftleft.semanticcpg.language.*

class CLinkageTests extends C2CpgSuite {
  "C linkage metadata" should {
    "distinguish external definitions and declarations from internal storage" in {
      val cpg = code("""
        |int tentative;
        |int defined = 1;
        |extern int declared;
        |static int hidden;
        |extern int hidden;
        |int use(void) { return tentative + defined + declared + hidden; }
        |""".stripMargin)

      List("tentative", "defined", "declared").foreach { name =>
        cpg.local.nameExact(name).tag.nameExact("C_LINKAGE").value.toSet shouldBe Set("external")
        cpg.method
          .nameExact("use")
          .ast
          .isIdentifier
          .nameExact(name)
          .tag
          .nameExact("C_LINKAGE")
          .value
          .toSet shouldBe Set("external")
      }
      cpg.local.nameExact("hidden").tag.nameExact("C_LINKAGE").value.toSet shouldBe Set("internal")
      cpg.method
        .nameExact("use")
        .ast
        .isIdentifier
        .nameExact("hidden")
        .tag
        .nameExact("C_LINKAGE")
        .value
        .toSet shouldBe Set("internal")
    }

    "preserve native linkage on references whose declaration comes from a header" in {
      val cpg = code(
        """
          |#include "state.h"
          |int first(void) { return ready; }
          |""".stripMargin,
        "first.c"
      ).moreCode(
        """
          |#include "state.h"
          |int second(void) { return ready; }
          |""".stripMargin,
        "second.c"
      ).moreCode("extern int ready;", "state.h")

      List("first", "second").foreach { name =>
        val List(reference) = cpg.method.nameExact(name).ast.isIdentifier.nameExact("ready").l
        reference.tag.nameExact("C_LINKAGE").value.l shouldBe List("external")
        reference.refsTo
          .collect { case local: Local => local }
          .referencingIdentifiers
          .tag
          .nameExact("C_LINKAGE")
          .value
          .toSet shouldBe Set("external")
      }
    }

    "leave automatic and block static variables without global linkage" in {
      val cpg = code("""
        |int use(int parameter) {
        |  int automatic = parameter;
        |  static int cached;
        |  return automatic + cached;
        |}
        |""".stripMargin)

      cpg.tag.nameExact("C_LINKAGE") shouldBe empty
    }

    "leave C++ bindings unchanged" in {
      val cpg = code(
        """
          |int external;
          |static int hidden;
          |const int internal = 1;
          |namespace example { extern int value; }
          |int use() { return external + hidden + internal + example::value; }
          |""".stripMargin,
        "test.cpp"
      )

      cpg.tag.nameExact("C_LINKAGE") shouldBe empty
    }
  }
}
