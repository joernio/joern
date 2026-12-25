package io.joern.scanners.java

import io.joern.console.scan.*
import io.joern.suites.JavaQueryTestSuite
import io.shiftleft.codepropertygraph.generated.nodes.CfgNode
import io.shiftleft.semanticcpg.language.*

class CertificateChecksTests extends JavaQueryTestSuite(CertificateChecks) {

  private def findMatchingClasses(source: String): List[String] = {
    val cpg = code(s"""
        |import java.net.Socket;
        |import java.security.cert.X509Certificate;
        |import javax.net.ssl.SSLEngine;
        |import javax.net.ssl.SSLSession;
        |$source
        |""".stripMargin)
    val query = queryBundle.certChecks()
    query(cpg)
      .flatMap(_.evidence)
      .collect { case node: CfgNode => node.method.typeDecl.name.head }
      .toList
  }

  "the `certChecks` query" when {
    "find void checks that only return, for all overloads" in {
      findMatchingClasses("""
          |class EngineTrust {
          |  public void checkClientTrusted(X509Certificate[] chain, String authType, SSLEngine engine) { return; }
          |  public void checkServerTrusted(X509Certificate[] chain, String authType, SSLEngine engine) { return; }
          |}
          |class SocketTrust {
          |  public void checkClientTrusted(X509Certificate[] chain, String authType, Socket socket) { return; }
          |  public void checkServerTrusted(X509Certificate[] chain, String authType, Socket socket) { return; }
          |}
          |""".stripMargin) shouldBe List("EngineTrust", "EngineTrust", "SocketTrust", "SocketTrust")
    }

    "find a hostname verifier that always returns true" in {
      findMatchingClasses("""
          |class TrueVerifier {
          |  public boolean verify(String hostname, SSLSession session) { return true; }
          |}
          |""".stripMargin) shouldBe List("TrueVerifier")
    }

    "ignore a hostname verifier that always returns false" in {
      findMatchingClasses("""
          |class FalseVerifier {
          |  public boolean verify(String hostname, SSLSession session) { return false; }
          |}
          |""".stripMargin) shouldBe List()
    }

    "ignore checks that return conditionally" in {
      findMatchingClasses("""
          |class ConditionalTrust {
          |  public void checkServerTrusted(X509Certificate[] chain, String authType, SSLEngine engine) {
          |    if (engine != null) { return; }
          |    throw new IllegalArgumentException();
          |  }
          |}
          |""".stripMargin) shouldBe List()
    }
  }
}
