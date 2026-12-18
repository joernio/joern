package io.joern.c2cpg.passes

import io.joern.c2cpg.testfixtures.C2CpgSuite
import io.shiftleft.semanticcpg.language.*

class StaticMethodReferenceTests extends C2CpgSuite {

  "Static method references" should {
    "retain translation unit identity when duplicate methods receive unique names" in {
      val cpg = code(
        """
          |int ready;
          |static void callback(void) { return; }
          |void first(void) {
          |  void (*fn)(void) = callback;
          |  fn();
          |}
          |""".stripMargin,
        "a.c"
      ).moreCode(
        """
          |extern int ready;
          |static void callback(void) { ready = 0; }
          |void second(void) {
          |  void (*fn)(void) = callback;
          |  fn();
          |}
          |""".stripMargin,
        "b.c"
      )

      val firstMethod     = cpg.method.nameExact("callback").filenameExact("a.c").head
      val secondMethod    = cpg.method.nameExact("callback").filenameExact("b.c").head
      val List(firstRef)  = cpg.method.nameExact("first").ast.isMethodRef.l
      val List(secondRef) = cpg.method.nameExact("second").ast.isMethodRef.l

      firstMethod.fullName shouldBe "callback"
      secondMethod.fullName shouldBe "callback<duplicate>0"
      firstRef.methodFullName shouldBe firstMethod.fullName
      secondRef.methodFullName shouldBe secondMethod.fullName
      firstRef.referencedMethod shouldBe firstMethod
      secondRef.referencedMethod shouldBe secondMethod
      firstRef.code shouldBe "callback"
      secondRef.code shouldBe "callback"
    }
  }
}
