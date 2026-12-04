package io.joern.x2cpg.utils

import io.joern.x2cpg.testfixtures.LocalHttpServer
import io.joern.x2cpg.testfixtures.LocalHttpServer.Response
import io.shiftleft.semanticcpg.utils.FileUtil
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

import java.io.IOException
import java.nio.file.{Files, Path}

class ArtifactFetcherTests extends AnyWordSpec with Matchers {

  private val ArtifactPath = "/maven2/javax/inject/javax.inject/1/javax.inject-1.jar"
  private val content      = "not really a jar, but the fetcher does not care".getBytes("UTF-8")
  private val contentHash  = HashUtil.sha256(content)

  /** Runs `test` against a fresh cache directory and a local server that is shut down afterwards. */
  private def withServerAndCache(test: (LocalHttpServer, ArtifactFetcher) => Unit): Unit = {
    LocalHttpServer.using { server =>
      FileUtil.usingTemporaryDirectory("artifact-fetcher-test-") { tmpDir =>
        test(server, ArtifactFetcher(tmpDir))
      }
    }
  }

  "ArtifactFetcher" should {

    "download and cache an artifact" in {
      withServerAndCache { (server, fetcher) =>
        server.serve(ArtifactPath, Response.Ok(content))
        val result = fetcher.fetch(HttpArtifact(server.urlFor(ArtifactPath), contentHash))
        result shouldBe defined
        val path = result.get
        Files.exists(path) shouldBe true
        path.getFileName.toString shouldBe "javax.inject-1.jar"
        HashUtil.sha256(path) shouldBe contentHash
      }
    }

    "return the cached path on second fetch without downloading again" in {
      withServerAndCache { (server, fetcher) =>
        server.serve(ArtifactPath, Response.Ok(content))
        val artifact = HttpArtifact(server.urlFor(ArtifactPath), contentHash)
        val path1    = fetcher.fetch(artifact)
        val path2    = fetcher.fetch(artifact)
        path1 shouldBe defined
        path1 shouldBe path2
        server.requestCount(ArtifactPath) shouldBe 1
      }
    }

    "return None on incorrect hash" in {
      withServerAndCache { (server, fetcher) =>
        server.serve(ArtifactPath, Response.Ok(content))
        val badArtifact = HttpArtifact(server.urlFor(ArtifactPath), "0" * 64)
        fetcher.fetch(badArtifact) shouldBe None
      }
    }

    "return None for a non-retryable error status" in {
      withServerAndCache { (server, fetcher) =>
        server.serve(ArtifactPath, Response.Status(404))
        fetcher.fetch(HttpArtifact(server.urlFor(ArtifactPath), contentHash)) shouldBe None
      }
    }

    "signal retryable error statuses with an IOException" in {
      for (status <- Seq(408, 429, 500, 502, 503, 504)) withClue(s"status $status: ") {
        withServerAndCache { (server, fetcher) =>
          server.serve(ArtifactPath, Response.Status(status))
          an[IOException] should be thrownBy fetcher.fetch(HttpArtifact(server.urlFor(ArtifactPath), contentHash))
        }
      }
    }

    "succeed when retried after a transient error" in {
      withServerAndCache { (server, fetcher) =>
        server.serve(ArtifactPath, Response.Status(429), Response.Ok(content))
        val artifact = HttpArtifact(server.urlFor(ArtifactPath), contentHash)
        an[IOException] should be thrownBy fetcher.fetch(artifact)
        fetcher.fetch(artifact) shouldBe defined
        server.requestCount(ArtifactPath) shouldBe 2
      }
    }
  }

  "Credentials" should {

    "parse a credentials file" in {
      FileUtil.usingTemporaryFile("test-credentials", ".properties") { tmpFile =>
        Files.writeString(
          tmpFile,
          """realm=Example Realm
            |host=repo.example.com
            |user=admin
            |password=secret123
            |""".stripMargin
        )
        val creds = Credentials.load(tmpFile)
        creds should have size 1
        creds.head.user shouldBe "admin"
        creds.head.password shouldBe "secret123"
      }
    }

    "return empty for nonexistent file" in {
      val creds = Credentials.load(Path.of("/nonexistent/path/.credentials"))
      creds shouldBe empty
    }

    "return None from env when env vars are not set" in {
      // JOERN_SBT_CREDENTIALS_HOSTNAME etc. are not expected to be set during unit tests
      Credentials.fromEnv() shouldBe None
    }
  }
}
