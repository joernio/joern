package io.joern.x2cpg.testfixtures

import io.joern.x2cpg.report.{Category, Problem, ScanReport}
import io.joern.x2cpg.testfixtures.RetryableAssertion.{eventually, RetryConfig}

/** Retries tests that resolve dependencies with Gradle.
  *
  * The dependency resolvers do not throw if Gradle fails, e.g., because a plugin or artifact could not be downloaded.
  * They record a [[Problem]] and carry on with an empty result. A retry that only looks at exceptions never notices
  * that, and the test fails on an assertion about the empty result instead. This looks at the recorded problems.
  */
object GradleResolutionRetry {

  /** Thrown if Gradle failed while resolving dependencies. */
  final class GradleResolutionFailedException(message: String) extends RuntimeException(message)

  /** The problems that mean that Gradle itself failed, as opposed to, e.g., a project that is unsupported. */
  def gradleFailures(problems: Seq[Problem]): Seq[Problem] =
    problems.filter { problem =>
      problem.category == Category.DependencyResolution &&
      problem.exception.exists(_.className.startsWith("org.gradle."))
    }

  /** Runs `body` with a fresh [[ScanReport]] until no Gradle failure was reported, or the retries are used up.
    *
    * @param body
    *   must use the given report for everything that resolves dependencies, as this is where failures are detected.
    */
  def retryOnGradleFailure[T](body: ScanReport => T)(implicit config: RetryConfig): T =
    eventually[T, GradleResolutionFailedException] {
      val report   = new ScanReport
      val result   = body(report)
      val failures = gradleFailures(report.allProblems)
      if (failures.nonEmpty) {
        throw new GradleResolutionFailedException(failures.map(_.message).distinct.mkString("; "))
      }
      result
    }
}
