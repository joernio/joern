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

    "find void checks with an empty body" in {
      findMatchingClasses("""
          |class EmptyTrust {
          |  public void checkClientTrusted(X509Certificate[] chain, String authType, Socket socket) {}
          |  public void checkServerTrusted(X509Certificate[] chain, String authType, SSLEngine engine) {
          |    // accept everything
          |  }
          |}
          |""".stripMargin) shouldBe List("EmptyTrust", "EmptyTrust")
    }

    "ignore void checks without a body" in {
      findMatchingClasses("""
          |interface InterfaceTrust {
          |  void checkClientTrusted(X509Certificate[] chain, String authType, Socket socket);
          |}
          |abstract class AbstractTrust {
          |  public abstract void checkServerTrusted(X509Certificate[] chain, String authType, SSLEngine engine);
          |}
          |class NativeTrust {
          |  public native void checkServerTrusted(X509Certificate[] chain, String authType, Socket socket);
          |}
          |""".stripMargin) shouldBe List()
    }

    "ignore void checks that are only called" in {
      findMatchingClasses("""
          |import javax.net.ssl.X509ExtendedTrustManager;
          |class Caller {
          |  void check(X509ExtendedTrustManager manager, X509Certificate[] chain, Socket socket) throws Exception {
          |    manager.checkClientTrusted(chain, "RSA", socket);
          |  }
          |}
          |""".stripMargin) shouldBe List()
    }

    "ignore void checks that delegate or throw" in {
      findMatchingClasses("""
          |class DelegatingTrust {
          |  public void checkClientTrusted(X509Certificate[] chain, String authType, Socket socket) { validate(chain); }
          |  public void checkServerTrusted(X509Certificate[] chain, String authType, Socket socket) {
          |    throw new IllegalArgumentException();
          |  }
          |  private void validate(X509Certificate[] chain) {}
          |}
          |""".stripMargin) shouldBe List()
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
