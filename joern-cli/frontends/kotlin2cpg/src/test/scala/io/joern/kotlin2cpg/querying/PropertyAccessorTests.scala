package io.joern.kotlin2cpg.querying

import io.joern.kotlin2cpg.testfixtures.KotlinCode2CpgFixture
import io.shiftleft.codepropertygraph.generated.nodes.Annotation
import io.shiftleft.semanticcpg.language.*

class PropertyAccessorTests extends KotlinCode2CpgFixture(withOssDataflow = false) {

  "CPG for property accessors with bodies" should {
    val cpg = code("""
        |package com.ex
        |
        |annotation class Marker
        |
        |class Props {
        |    val x: Int
        |        get() = hidden() + 1
        |
        |    var y: Int = 0
        |        set(@Marker value) { field = helper(value) }
        |
        |    fun hidden(): Int = 1
        |    fun helper(v: Int): Int = v
        |}
        |""".stripMargin)

    "contain getter and setter METHOD nodes" in {
      val typeDeclMethodNames = cpg.typeDecl.fullNameExact("com.ex.Props").method.name.toSet
      typeDeclMethodNames.contains("getX") shouldBe true
      typeDeclMethodNames.contains("setY") shouldBe true

      val List(getter) = cpg.method.nameExact("getX").l
      getter.fullName shouldBe "com.ex.Props.getX:int()"
      getter.signature shouldBe "int()"
      getter.lineNumber shouldBe Some(8)
      getter.isExternal shouldBe false

      val List(setter) = cpg.method.nameExact("setY").l
      setter.fullName shouldBe "com.ex.Props.setY:void(int)"
      setter.signature shouldBe "void(int)"
      setter.lineNumber shouldBe Some(11)
      setter.isExternal shouldBe false
    }

    "contain calls inside the accessor bodies" in {
      val List(hiddenCall) = cpg.method.nameExact("getX").call.nameExact("hidden").l
      hiddenCall.code shouldBe "hidden()"

      val List(helperCall) = cpg.method.nameExact("setY").call.nameExact("helper").l
      helperCall.code shouldBe "helper(value)"
    }

    "contain the annotated setter parameter" in {
      val List(param) = cpg.method.nameExact("setY").parameter.nameExact("value").l
      param.typeFullName shouldBe "int"

      val List(annotation) = param.astChildren.collect { case node: Annotation => node }.l
      annotation.name shouldBe "Marker"
      annotation.fullName shouldBe "com.ex.Marker"
    }
  }

  "CPG for a package-level property accessor with a body" should {
    val cpg = code("""
        |package com.ex
        |
        |val x: Int
        |    get() = hidden()
        |
        |fun hidden(): Int = 1
        |""".stripMargin)

    "contain a getter METHOD node with the accessor body" in {
      val List(getter) = cpg.method.nameExact("getX").l
      getter.fullName shouldBe "com.ex.getX:int()"
      getter.signature shouldBe "int()"
      getter.lineNumber shouldBe Some(5)

      val List(hiddenCall) = getter.call.nameExact("hidden").l
      hiddenCall.code shouldBe "hidden()"
    }
  }
}
