package io.joern.c2cpg.passes.ast

import io.joern.c2cpg.testfixtures.C2CpgSuite
import io.shiftleft.semanticcpg.language.*

class FunctionPointerMemberTests extends C2CpgSuite {
  "Function pointer fields" should {
    for (filename <- List("members.c", "members.cpp")) {
      s"retain member identity in $filename" in {
        val cpg = code(
          """
          |struct operations {
          |  void (*run)(void);
          |  int (*read)(void *, int);
          |};
          |void (*callback)(void);
          |""".stripMargin,
          filename
        )

        val members = cpg.typeDecl.nameExact("operations").member.toVector
        members.map(_.name).toSet shouldBe Set("run", "read")
        members.find(_.name == "run").get.typeFullName shouldBe "void(*)()"
        cpg.local.name("run|read") shouldBe empty
        cpg.local.nameExact("callback").size shouldBe 1
      }
    }
  }
}
