package io.joern.javasrc2cpg.querying

import io.joern.javasrc2cpg.testfixtures.{JavaSrcCode2CpgFixture, TestJar}
import io.joern.x2cpg.testfixtures.LocalHttpServer
import io.joern.x2cpg.testfixtures.LocalHttpServer.Response
import io.joern.x2cpg.utils.{ArtifactFetcher, HashUtil, HttpArtifact}
import io.shiftleft.semanticcpg.language.*
import io.shiftleft.semanticcpg.utils.FileUtil

class RemoteDependencyTests extends JavaSrcCode2CpgFixture {

  private val jarPath = "/maven2/com/example/bags/1.0.0/bags-1.0.0.jar"

  private val jarBytes = TestJar.build(
    Map(
      "com/example/bags/HashBag.java" ->
        """package com.example.bags;
          |
          |public class HashBag {}
          |""".stripMargin
    )
  )

  "code that relies on a downloaded dependency" should {
    "resolve the type from the dependency" in {
      LocalHttpServer.using { server =>
        FileUtil.usingTemporaryDirectory("remote-dependency-test-") { cacheDir =>
          server.serve(jarPath, Response.Ok(jarBytes))
          val artifact = HttpArtifact(server.urlFor(jarPath), HashUtil.sha256(jarBytes))

          val cpg = code("""
            |import java.util.*;
            |import com.example.bags.*;
            |
            |public class Test {
            |  void foo() {
            |    HashBag b = new HashBag();
            |  }
            |}
            |""".stripMargin).withRemoteInferenceJars(ArtifactFetcher(cacheDir))(artifact)

          cpg.method.name("foo").ast.isLocal.name("b").typeFullName.l shouldBe List("com.example.bags.HashBag")
          server.requestCount(jarPath) shouldBe 1
        }
      }
    }
  }
}
