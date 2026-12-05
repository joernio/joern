package io.joern.javasrc2cpg.querying

import io.joern.javasrc2cpg.testfixtures.{JavaSrcCode2CpgFixture, TestJar}
import io.joern.x2cpg.testfixtures.LocalHttpServer
import io.joern.x2cpg.testfixtures.LocalHttpServer.Response
import io.joern.x2cpg.utils.{ArtifactFetcher, HashUtil, HttpArtifact}
import io.shiftleft.semanticcpg.language.*
import io.shiftleft.semanticcpg.utils.FileUtil

class ModuleTests extends JavaSrcCode2CpgFixture {

  "module imports" when {
    "a type is imported from a JDK module" should {
      val cpg = code("""
          |import module java.base;
          |
          |public class Test {
          |  void test() {
          |    ArrayList<String> list = new ArrayList<>();
          |  }
          |}
          |""".stripMargin)

      "represent the module import correctly" in {
        inside(cpg.imports.l) { case List(javaBaseImport) =>
          javaBaseImport.importedEntity shouldBe Some("java.base")
          javaBaseImport.isModuleImport shouldBe Some(true)
        }
      }

      "have a resolved type in the CPG" in {
        inside(cpg.local.name("list").l) { case List(listLocal) =>
          listLocal.typeFullName shouldBe "java.util.ArrayList"
        }
      }
    }
  }

  "a type is imported from source" should {
    val cpg = code(
      """
        |module com.testmodule {
        |    exports com.testpackage;
        |}
        |""".stripMargin,
      fileName = "module-info.java"
    ).moreCode("""
        |package com.testpackage;
        |
        |class Foo {}
        |""".stripMargin)
      .moreCode("""
        |import module com.testmodule;
        |
        |public class Test {
        |  void test() {
        |  Foo f = new Foo();
        |  }
        |}
        |""".stripMargin)

    "have a resolved type in the CPG" in {
      inside(cpg.local.name("f").l) { case List(fLocal) =>
        fLocal.typeFullName shouldBe "com.testpackage.Foo"
      }
    }
  }

  "a type is imported from an inference jar" should {
    "have a resolved type in the CPG" in {
      val jarPath  = "/maven2/com/example/util/1.0.0/util-1.0.0.jar"
      val jarBytes = TestJar.build(
        Map(
          "module-info.java" ->
            """module com.example.util {
              |    exports com.example.util;
              |    exports com.example.util.cache;
              |}
              |""".stripMargin,
          "com/example/util/Util.java" ->
            """package com.example.util;
              |
              |public class Util {}
              |""".stripMargin,
          "com/example/util/cache/LruCacheStrategy.java" ->
            """package com.example.util.cache;
              |
              |public class LruCacheStrategy {
              |    public LruCacheStrategy(int capacity) {}
              |}
              |""".stripMargin
        )
      )

      LocalHttpServer.using { server =>
        FileUtil.usingTemporaryDirectory("module-test-") { cacheDir =>
          server.serve(jarPath, Response.Ok(jarBytes))
          val artifact = HttpArtifact(server.urlFor(jarPath), HashUtil.sha256(jarBytes))

          val cpg = code("""
              |import module com.example.util;
              |
              |class Foo {
              |  public void foo() {
              |    LruCacheStrategy strategy = new LruCacheStrategy(2);
              |  }
              |}
              |""".stripMargin)
            .withRemoteInferenceJars(ArtifactFetcher(cacheDir))(artifact)

          inside(cpg.local.name("strategy").l) { case List(strategyLocal) =>
            strategyLocal.typeFullName shouldBe "com.example.util.cache.LruCacheStrategy"
          }
        }
      }
    }
  }
}
