package io.joern.x2cpg.utils.dependency

import io.joern.x2cpg.report.ProblemSink
import io.shiftleft.semanticcpg.utils.FileUtil
import io.shiftleft.semanticcpg.utils.FileUtil.*
import io.shiftleft.utils.ProjectRoot

import java.io.IOException
import java.nio.file.{Files, Path}
import java.util.jar.{JarOutputStream, Manifest}
import scala.jdk.CollectionConverters.*
import scala.util.Using

/** Replays previously recorded Gradle dependency info so that the V2 resolver can be tested without running Gradle.
  *
  * Running Gradle on the fixtures under `src/test/resources/code` needs a Gradle distribution, the Kotlin Gradle plugin
  * and `kotlin-stdlib` from remote repositories. Those downloads are rate limited and fail regularly on CI. What the
  * resolver tests care about is what happens with the JSONs the init script produced, so we record them once (see
  * [[RecordGradleBuilds]]) and replay them from `src/test/resources/gradle-recordings`.
  *
  * {{{
  *   RecordedGradleBuilds.using {
  *     DependencyResolverV2.getDependencyGraph(projectDir)
  *   }
  * }}}
  *
  * Recordings are keyed by the directory Gradle is invoked in, as the reported projects depend on it (e.g. a directory
  * that is not part of the surrounding build is reported as a build of its own).
  */
object RecordedGradleBuilds {

  private[dependency] val RecordingsDir = "gradle-recordings"
  private[dependency] val CodeRoot      = "${CODE_ROOT}"
  private[dependency] val ArtifactRoot  = "${ARTIFACT_ROOT}"
  private val FixturesParentName        = "resources"
  private val FixturesDirName           = "code"

  /** Runs `body` with Gradle invocations of the V2 resolver replaced by replays of the recorded dependency info. */
  def using[T](body: => T): T =
    GradleDependenciesV2.dependencyInfoProducerOverride.withValue(Some(replay))(body)

  /** The fixtures directory (`.../resources/code`) containing `path`, and `path` relative to it. */
  private[dependency] def fixtureLocation(path: Path): (Path, Path) = {
    val absolute = path.toAbsolutePath.normalize()
    val names    = absolute.iterator().asScala.map(_.toString).toVector
    val codeIdx  =
      names.indices.findLast(i => i > 0 && names(i) == FixturesDirName && names(i - 1) == FixturesParentName)
    codeIdx match {
      case Some(idx) =>
        val codeRoot = Option(absolute.getRoot).getOrElse(Path.of("")).resolve(names.take(idx + 1).mkString("/"))
        (codeRoot, codeRoot.relativize(absolute))
      case None =>
        throw new IllegalArgumentException(
          s"$path is not located below a `$FixturesParentName/$FixturesDirName` directory"
        )
    }
  }

  private def recordingResource(key: Path): String =
    s"$RecordingsDir/${key.iterator().asScala.map(_.toString).mkString("/")}/dependency-info.json"

  private def replay(projectDir: Path, dependencyInfoDir: Path): Unit = {
    val (codeRoot, key) = fixtureLocation(projectDir)
    val resource        = recordingResource(key)
    val recorded        = Option(getClass.getClassLoader.getResourceAsStream(resource)) match {
      case Some(stream) => Using.resource(stream)(ujson.read(_).arr)
      case None         =>
        throw new IOException(
          s"No recorded Gradle build at $resource. Run `x2cpg/Test/runMain ${RecordGradleBuilds.getClass.getName.stripSuffix("$")}`"
        )
    }

    val artifactRoot = Files.createTempDirectory("recorded-gradle-artifacts")
    FileUtil.deleteOnExit(artifactRoot)
    Files.createDirectories(dependencyInfoDir)

    recorded.foreach { project =>
      val instantiated =
        mapStrings(project)(_.replace(CodeRoot, codeRoot.toString).replace(ArtifactRoot, artifactRoot.toString))
      instantiated.obj("artifactDependencies").arr.foreach { artifact =>
        val artifactPath = Path.of(artifact.obj("path").str)
        if (artifactPath.startsWith(artifactRoot)) writeEmptyJar(artifactPath)
      }
      Files.writeString(dependencyInfoDir.resolve(s"${fileNameFor(instantiated)}.json"), ujson.write(instantiated))
    }
  }

  /** Mirrors the init script, which names the JSON of a project after it, and the root project `_root_`. */
  private def fileNameFor(project: ujson.Value): String = {
    val name = project.obj("projectName").str
    if (name.isEmpty || name == ":") "_root_" else name.replace(":", "__")
  }

  private def writeEmptyJar(path: Path): Unit = {
    Using.resource(new JarOutputStream(Files.newOutputStream(path), new Manifest()))(_ => ())
  }

  private[dependency] def mapStrings(value: ujson.Value)(f: String => String): ujson.Value = value match {
    case ujson.Str(str)   => ujson.Str(f(str))
    case ujson.Arr(items) => ujson.Arr.from(items.map(mapStrings(_)(f)))
    case obj: ujson.Obj   => ujson.Obj.from(obj.value.map { case (key, child) => key -> mapStrings(child)(f) })
    case other            => other
  }

  private[dependency] def recordingFile(recordingsRoot: Path, key: Path): Path =
    recordingsRoot.resolve(recordingResource(key).stripPrefix(RecordingsDir + "/"))
}

/** Records the dependency info of every Gradle fixture build by running the real Gradle (needs network access). Run it
  * after changing a fixture build or the init script, then commit the updated recordings:
  * {{{
  *   sbt "x2cpg/Test/runMain io.joern.x2cpg.utils.dependency.RecordGradleBuilds"
  * }}}
  * The Android fixture is skipped as it needs an Android SDK. Its tests are ignored anyway.
  */
object RecordGradleBuilds {
  import RecordedGradleBuilds.*

  private val Skipped = Set("gradle-android-test")

  /** Directories that are not part of the build around them, so Gradle refuses to run there. This is the behaviour the
    * tests rely on: no dependency info is produced.
    */
  private val ExpectedFailures = Set("gradle-test-project/ghostModule")
  private val BuildFileNames   = Set("build.gradle", "build.gradle.kts")
  private val IgnoredDirs      = Set("build", ".gradle")

  def main(args: Array[String]): Unit = {
    val codeRoot = Path
      .of(args.headOption.getOrElse(ProjectRoot.relativise("joern-cli/frontends/x2cpg/src/test/resources/code")))
      .toAbsolutePath
      .normalize()
    val recordingsRoot = codeRoot.getParent.resolve(RecordingsDir)

    invocationDirs(codeRoot).foreach { invocationDir =>
      val key     = codeRoot.relativize(invocationDir)
      val outFile = recordingFile(recordingsRoot, key)
      println(s"Recording $key -> $outFile")
      val projects = FileUtil.usingTemporaryDirectory("record-gradle-") { destinationDir =>
        val ok = GradleDependenciesV2.get(invocationDir, destinationDir, None, None, ProblemSink.LogOnly)
        if (!ok && !ExpectedFailures.contains(key.toString.replace('\\', '/'))) {
          throw new IllegalStateException(s"Gradle failed for $invocationDir")
        }
        GradleDependenciesV2
          .listDependencyInfoFiles(destinationDir.resolve(GradleDependenciesV2.dependencyInfoSubdir))
          .map(file => templatize(ujson.read(file), codeRoot))
          .sortBy(_.obj("projectName").str)
          .toSeq
      }
      Files.createDirectories(outFile.getParent)
      Files.writeString(outFile, ujson.write(ujson.Arr.from(projects), indent = 2) + System.lineSeparator())
    }
  }

  /** Every directory with a build file, as the resolver may be invoked in any of them. */
  private def invocationDirs(codeRoot: Path): List[Path] = {
    Using.resource(Files.walk(codeRoot)) { stream =>
      stream
        .iterator()
        .asScala
        .filter(file => BuildFileNames.contains(file.getFileName.toString))
        .filterNot(file =>
          codeRoot.relativize(file).iterator().asScala.exists(part => IgnoredDirs.contains(part.toString))
        )
        .map(_.getParent)
        .filterNot(dir => Skipped.contains(codeRoot.relativize(dir).getName(0).toString))
        .toList
        .sorted
    }
  }

  /** Replaces machine specific absolute paths by placeholders, see [[RecordedGradleBuilds.using]]. */
  private def templatize(project: ujson.Value, codeRoot: Path): ujson.Value = {
    val codeRootString = codeRoot.toString
    project.obj("artifactDependencies").arr.foreach { artifact =>
      val path = Path.of(artifact.obj("path").str)
      if (!path.startsWith(codeRoot)) artifact.obj("path") = s"$ArtifactRoot/${path.getFileName}"
    }
    mapStrings(project)(_.replace(codeRootString, CodeRoot))
  }
}
