package io.joern.c2cpg.passes.ast

import io.joern.c2cpg.testfixtures.C2CpgSuite
import io.shiftleft.semanticcpg.language.*

class ExpressionTypeTests extends C2CpgSuite {

  "C expression result types" should {
    "retain the pointed object type through address and indirection expressions" in {
      val cpg = code("""
        |struct node { int value; };
        |void inspect(struct node *node) {
        |  struct node local;
        |  struct node *pointer = &local;
        |  struct node copy = *node;
        |}
        |""".stripMargin)

      cpg.call.codeExact("&local").typeFullName.l shouldBe List("node*")
      cpg.call.codeExact("*node").typeFullName.l shouldBe List("node")
    }

    "retain scalar and pointer field types for direct and indirect access" in {
      val cpg = code("""
        |struct node { int value; struct node *next; };
        |void inspect(struct node *node) {
        |  struct node local;
        |  local.value = node->value;
        |  struct node *next = node->next;
        |  int *value = &node->value;
        |}
        |""".stripMargin)

      cpg.call.codeExact("local.value").typeFullName.l shouldBe List("int")
      cpg.call.codeExact("node->value").typeFullName.toSet shouldBe Set("int")
      cpg.call.codeExact("node->next").typeFullName.l shouldBe List("node*")
      cpg.call.codeExact("&node->value").typeFullName.l shouldBe List("int*")
    }
  }
}
