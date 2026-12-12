package io.joern.console

import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import replpp.server.{RequestInfo, ServerSecurity}

import java.nio.file.Files

class ServerConfigTests extends AnyWordSpec with Matchers {

  private object TestBridge extends BridgeBase {
    override def applicationName: String              = "joern-test"
    override protected def runBeforeCode: Seq[String] = Seq.empty
    override protected def greeting: String           = ""
    override protected def promptStr: String          = ""

    def parse(args: String*)(env: Map[String, String] = Map.empty): Config = parseConfig(args.toArray, env)
  }

  private def serverConfig(config: Config): replpp.server.Config =
    ServerHandling.serverConfig(config, replpp.Config())

  "joern --server" should {
    "require authentication by default" in {
      val config = serverConfig(TestBridge.parse("--server")())
      config.serverAuthToken shouldBe None
      config.serverNoAuth shouldBe false
      config.requiresGeneratedToken shouldBe true
      config.serverAuthTokenEnvVar shouldBe ServerHandling.AuthTokenEnvVar
    }

    "read the auth token from the environment" in {
      val config = TestBridge.parse("--server")(Map(ServerHandling.AuthTokenEnvVar -> " secret\n"))
      serverConfig(config).serverAuthToken shouldBe Some("secret")
    }

    "read the auth token from a file, which takes precedence over the environment" in {
      val tokenFile = Files.createTempFile("joern-server-token", ".txt")
      try {
        Files.writeString(tokenFile, "secret-from-file\n")
        val config = TestBridge.parse("--server", "--server-auth-token-file", tokenFile.toString)(
          Map(ServerHandling.AuthTokenEnvVar -> "secret-from-env")
        )
        serverConfig(config).serverAuthToken shouldBe Some("secret-from-file")
      } finally {
        Files.delete(tokenFile)
      }
    }

    "pass all server options on to the REPL server" in {
      val config = serverConfig(
        TestBridge.parse(
          "--server",
          "--server-host",
          "0.0.0.0",
          "--server-port",
          "9000",
          "--server-auth-username",
          "user",
          "--server-auth-password",
          "pass",
          "--server-allowed-host",
          "joern.internal",
          "--server-allowed-origin",
          "http://localhost:3000"
        )()
      )
      config.serverHost shouldBe "0.0.0.0"
      config.serverPort shouldBe 9000
      config.serverAuthUsername shouldBe Some("user")
      config.serverAuthPassword shouldBe Some("pass")
      config.serverAllowedHosts shouldBe Seq("joern.internal")
      config.serverAllowedOrigins shouldBe Seq("http://localhost:3000")
      config.requiresGeneratedToken shouldBe false
      TestBridge.parse("--server", "--server-no-auth")().serverNoAuth shouldBe true
    }

    "refuse contradicting server options" in {
      assertThrows[NoSuchElementException] {
        TestBridge.parse("--server", "--server-no-auth")(Map(ServerHandling.AuthTokenEnvVar -> "secret"))
      }
      assertThrows[NoSuchElementException] {
        TestBridge.parse("--server", "--server-auth-username", "user")()
      }
    }

    "not validate server options outside of server mode" in {
      TestBridge.parse("--server-auth-username", "user")().serverAuthUsername shouldBe Some("user")
    }

    "refuse cross-origin requests to the server it configures" in {
      val security = ServerSecurity.fromConfig(serverConfig(TestBridge.parse("--server")()).copy(serverNoAuth = true))
      val crossOriginRequest =
        Map("host" -> "localhost:8080", "origin" -> "http://attacker.example", "content-type" -> "text/plain")
      security
        .check(RequestInfo("POST", isWebSocketUpgrade = false, name => crossOriginRequest.get(name.toLowerCase)))
        .map(_.statusCode) shouldBe Some(403)
    }
  }
}
