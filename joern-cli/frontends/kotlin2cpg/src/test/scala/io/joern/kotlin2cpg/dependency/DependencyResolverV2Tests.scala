package io.joern.kotlin2cpg.dependency

import io.joern.kotlin2cpg.{Config, Kotlin2Cpg, Main}
import io.joern.x2cpg.testfixtures.GradleResolutionRetry.retryOnGradleFailure
import io.joern.x2cpg.testfixtures.RetryableAssertion.{NetworkRetryConfig, RetryConfig}
import io.joern.x2cpg.utils.JoernRunfilesLocator
import io.shiftleft.codepropertygraph.generated.Cpg
import io.shiftleft.semanticcpg.language.*
import io.shiftleft.utils.ProjectRoot
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

import java.nio.file.{Path, Paths}
import scala.util.{Failure, Success, Try}

class DependencyResolverV2Tests extends AnyWordSpec with Matchers {

  private implicit val retryConfig: RetryConfig = NetworkRetryConfig

  /** Resolving the dependencies downloads from the network, which can fail transiently. The resolver does not throw in
    * that case but reports a problem and carries on without sources, so we retry based on the problems.
    */
  private def createCpgWithRetries(config: Config): Try[Cpg] =
    retryOnGradleFailure(report => Kotlin2Cpg().createCpg(config, report))

  "kotlin2cpg when using the dependency fetcher V2" when {

    "handling a project with a nested structure" should {
      val projectDir: Path =
        Paths
          .get(
            JoernRunfilesLocator
              .resolve("joern/joern-cli/frontends/x2cpg/src/test/resources/code/gradle-nested-module-test")
              .getOrElse(
                ProjectRoot.relativise("joern-cli/frontends/x2cpg/src/test/resources/code/gradle-nested-module-test")
              )
          )
          .toAbsolutePath
          .normalize()

      "handle a nested subproject correctly" in {
        val subprojectPath = projectDir.resolve("core/lib").toString
        val config         =
          Config().withDownloadDependencies(true).withEnableDependencyResolverV2(true).withInputPath(subprojectPath)

        createCpgWithRetries(config) match {
          case Success(cpg) =>
            cpg.file.name.map(Path.of(_)).toSet shouldBe Set(
              "src/main/kotlin/com/example/core/lib/CoreLib.kt",
              "../src/main/kotlin/com/example/core/CoreService.kt"
            ).map(Path.of(_))

          case Failure(ex) =>
            fail(ex)
        }
      }

      "handle the core project correctly" in {
        val subprojectPath = projectDir.resolve("core").toString
        val config         =
          Config().withDownloadDependencies(true).withEnableDependencyResolverV2(true).withInputPath(subprojectPath)

        createCpgWithRetries(config) match {
          case Success(cpg) =>
            cpg.file.name.map(Path.of(_)).toSet shouldBe Set(
              "lib/src/main/kotlin/com/example/core/lib/CoreLib.kt",
              "src/main/kotlin/com/example/core/CoreService.kt"
            ).map(Path.of(_))

          case Failure(ex) =>
            fail(ex)
        }
      }
    }

    "handling a project with a flat structure" should {
      val projectDir: Path =
        Paths
          .get(ProjectRoot.relativise("joern-cli/frontends/x2cpg/src/test/resources/code/gradle-test-project"))
          .toAbsolutePath
          .normalize()

      "handle a subproject correctly" in {
        val subprojectPath = projectDir.resolve("client").toString
        val config         =
          Config().withDownloadDependencies(true).withEnableDependencyResolverV2(true).withInputPath(subprojectPath)

        createCpgWithRetries(config) match {
          case Success(cpg) =>
            cpg.file.name.map(Path.of(_)).toSet shouldBe Set(
              "src/main/kotlin/com/example/client/Client.kt",
              "../clientCore/src/main/kotlin/com/example/clientcore/ClientCore.kt",
              "../core/src/main/kotlin/com/example/core/CoreConstants.kt",
              "../core/src/main/kotlin/com/example/core/CoreService.kt",
              "../sharedUtils/src/main/kotlin/com/example/sharedutils/SharedUtils.kt"
            ).map(Path.of(_))

            cpg.typeDecl.name("Client").member.name("clientCore").typeFullName.l shouldBe List(
              "com.example.clientcore.ClientCore"
            )

          case Failure(ex) =>
            fail(ex)
        }
      }
    }
  }
}
