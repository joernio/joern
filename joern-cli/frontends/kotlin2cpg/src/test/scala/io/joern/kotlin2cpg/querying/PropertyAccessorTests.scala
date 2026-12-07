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

  "CPG for a companion object property accessor with a body" should {
    val cpg = code("""
        |package com.ex
        |
        |class Holder {
        |    companion object {
        |        val x: Int
        |            get() = 1
        |    }
        |}
        |""".stripMargin)

    "contain exactly one getter METHOD node on the companion type" in {
      val List(getter) = cpg.method.nameExact("getX").l
      getter.fullName shouldBe "com.ex.Holder$Companion.getX:int()"
      getter.signature shouldBe "int()"

      val List(typeDecl) = cpg.typeDecl.fullNameExact("com.ex.Holder$Companion").l
      typeDecl.method.nameExact("getX").size shouldBe 1
    }
  }

  "CPG for an interface property getter with a body" should {
    val cpg = code("""
        |package com.ex
        |
        |interface HasValue {
        |    val x: Int
        |        get() = 1
        |}
        |""".stripMargin)

    "contain exactly one getter METHOD node on the interface" in {
      val List(getter) = cpg.method.nameExact("getX").l
      getter.fullName shouldBe "com.ex.HasValue.getX:int()"
      getter.signature shouldBe "int()"

      val List(typeDecl) = cpg.typeDecl.fullNameExact("com.ex.HasValue").l
      typeDecl.method.nameExact("getX").size shouldBe 1
    }
  }

  "CPG for an extension property getter with a body" should {
    val cpg = code("""
        |package com.ex
        |
        |val String.longer: Int
        |    get() = length + 1
        |""".stripMargin)

    "number the extension receiver parameter like an extension method" in {
      val List(getter)    = cpg.method.nameExact("getLonger").l
      val List(thisParam) = getter.parameter.l
      thisParam.name shouldBe "this"
      thisParam.index shouldBe 1
      thisParam.order shouldBe 1
      thisParam.typeFullName shouldBe "java.lang.String"
    }
  }

  "CPG for a package-level property setter with a body" should {
    val cpg = code("""
        |package com.ex
        |
        |var y: Int = 0
        |    set(value) { field = value + 1 }
        |""".stripMargin)

    "contain exactly one setter METHOD node with its value parameter" in {
      val List(setter) = cpg.method.nameExact("setY").l
      setter.fullName shouldBe "com.ex.setY:void(int)"
      setter.signature shouldBe "void(int)"

      val List(param) = setter.parameter.nameExact("value").l
      param.index shouldBe 1
      param.order shouldBe 1
      param.typeFullName shouldBe "int"
    }
  }

  "CPG for properties without accessor bodies" should {
    val cpg = code("""
        |package com.ex
        |
        |class Defaults {
        |    val a: Int = 1
        |    var b: Int = 0
        |        private set
        |}
        |""".stripMargin)

    "not contain generated accessor METHOD nodes" in {
      cpg.method.nameExact("getA").size shouldBe 0
      cpg.method.nameExact("setA").size shouldBe 0
      cpg.method.nameExact("getB").size shouldBe 0
      cpg.method.nameExact("setB").size shouldBe 0
    }
  }
}
