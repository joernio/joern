package io.joern.csharpsrc2cpg.utils

import io.joern.csharpsrc2cpg.Config
import io.joern.csharpsrc2cpg.datastructures.CSharpProgramSummary
import io.joern.x2cpg.report.{Category, ScanReport}
import io.shiftleft.semanticcpg.utils.FileUtil.*
import io.shiftleft.codepropertygraph.generated.Cpg
import io.shiftleft.codepropertygraph.generated.nodes.Dependency
import io.shiftleft.semanticcpg.language.*
import io.shiftleft.semanticcpg.utils.FileUtil
import org.slf4j.LoggerFactory
import upickle.default.*

import java.io.FileOutputStream
import java.net.{HttpURLConnection, URI, URL, URLConnection}
import java.nio.file.{Files, Paths, Path}
import java.util.zip.{GZIPInputStream, InflaterInputStream, ZipEntry}
import scala.util.{DynamicVariable, Failure, Success, Try, Using}

object DependencyDownloader {

  /** The NuGet endpoints that are queried.
    *
    * @param flatContainer
    *   base of the V3 flat container API, used to look up the latest version of a package.
    * @param packageApi
    *   base of the V2 API, used to download the `nupkg` and `snupkg` of a package version.
    */
  private[joern] case class NuGetEndpoints(flatContainer: String, packageApi: String)

  private val DefaultEndpoints =
    NuGetEndpoints("https://api.nuget.org/v3-flatcontainer", "https://www.nuget.org/api/v2")

  /** Replaces the NuGet endpoints for the duration of a body. This lets tests serve packages from a local server
    * instead of depending on the (rate limited) public service.
    */
  private[joern] val endpointsOverride: DynamicVariable[Option[NuGetEndpoints]] = new DynamicVariable(None)

  private def endpoints: NuGetEndpoints = endpointsOverride.value.getOrElse(DefaultEndpoints)
}

/** Queries NuGet for the artifacts of a programs' dependencies, according to the V2 API.
  *
  * TODO: Note that NuGet has API throttling, so beware of that if this is to be processed concurrently.
  *
  * @see
  *   <a href="https://learn.microsoft.com/en-us/nuget/api/overview">NuGet API</a>
  */
class DependencyDownloader(
  cpg: Cpg,
  config: Config,
  internalProgramSummary: CSharpProgramSummary,
  internalPackages: Set[String] = Set.empty,
  report: ScanReport = new ScanReport()
) {

  import DependencyDownloader.endpoints

  private val logger = LoggerFactory.getLogger(getClass)

  /** Downloads dependencies and summarises their symbol information.
    * @return
    *   the dependencies' summary combined with the given internal program summary.
    */
  def download(): CSharpProgramSummary = {
    FileUtil.usingTemporaryDirectory("joern-csharpsrc2cpg") { dir =>
      cpg.dependency.filterNot(isAlreadySummarized).foreach(downloadDependency(dir, _))
      unzipDependencies(dir)
      summarizeDependencies(dir) ++= internalProgramSummary
    }
  }

  /** Using the internal program summary (which may contain pre-defined type stubs), determines if the dependency is
    * already summarized and does not need to be downloaded.
    * @param dependency
    *   the dependency to download.
    * @return
    *   true if the dependency is already in the given summary, false if otherwise.
    */
  private def isAlreadySummarized(dependency: Dependency): Boolean = {
    // TODO: `namespace` != `packageId`, so we may want to have summaries store the `packageId` in future
    internalProgramSummary.namespaceToType.keySet.exists(_.startsWith(dependency.name)) || internalPackages.contains(
      dependency.name
    )
  }

  private case class NuGetPackageVersions(versions: List[String]) derives ReadWriter

  /** Downloads the dependency to a temporary directory. This will be a `nupkg` and `snupkg` file for each dependency
    * respectively, which are compressed using the ZIP format.
    *
    * @param targetDir
    *   the directory to download to.
    * @param dependency
    *   the dependency to download.
    * @return
    *   a disposable version of the directory where the dependencies live.
    */
  private def downloadDependency(targetDir: Path, dependency: Dependency): Unit = {

    val dependencyName                                  = dependency.name.strip()
    def getVersion(packageName: String): Option[String] = Try {
      Using.resource(
        URI(s"${endpoints.flatContainer.stripSuffix("/")}/${packageName.toLowerCase}/index.json").toURL.openStream()
      ) { is =>
        Try(read[NuGetPackageVersions](ujson.Readable.fromByteArray(is.readAllBytes()))).toOption
          .flatMap(_.versions.lastOption)
      }
    } match {
      case Failure(_) =>
        logger.error(s"Unable to resolve `index.json` for `$packageName`, skipping...`")
        None
      case Success(x) => x
    }

    def createUrl(packageType: String, version: String): Option[URL] = {
      Try(new URI(s"${endpoints.packageApi.stripSuffix("/")}/$packageType/${dependencyName}/$version").toURL) match {
        case Success(url) => Some(url)
        case Failure(e)   =>
          logger.debug(s"Failed to create URL for packageType: $packageType, version: $version. Error: ${e.getMessage}")
          None
      }
    }

    // If dependency version is not specified, latest is returned
    val versionOpt =
      if (dependency.version.isBlank) getVersion(dependencyName) else Option(dependency.version)

    versionOpt match {
      case Some(version) =>
        downloadPackage(targetDir, dependency, createUrl("package", version))
        downloadPackage(targetDir, dependency, createUrl("symbolpackage", version))
      case None =>
        report.error(
          Category.DependencyResolution,
          s"Unable to determine package version for ${dependencyName}, skipping",
          logger = logger
        )
    }
  }

  /** Downloads the package and unpacks the contents to the target directory.
    * @param targetDir
    *   the directory to download and unpack to.
    * @param dependency
    *   the dependency information.
    * @param url
    *   the download URL.
    * @return
    *   the package version.
    */
  private def downloadPackage(targetDir: Path, dependency: Dependency, url: Option[URL]): Unit = {
    var connection: Option[HttpURLConnection] = None
    url.foreach { validUrl =>
      {
        try {
          connection = Option(validUrl.openConnection()).collect { case x: HttpURLConnection => x }
          // allow both GZip and Deflate (ZLib) encodings
          connection.foreach(_.setRequestProperty("Accept-Encoding", "gzip, deflate"))
          connection match {
            case Some(conn: HttpURLConnection) if conn.getResponseCode == HttpURLConnection.HTTP_OK =>
              val ext      = if (url.toString.contains("/package/")) "nupkg" else "snupkg"
              val fileName = targetDir / s"${dependency.name}.$ext"

              val inputStream = Option(conn.getContentEncoding) match {
                case Some(encoding) if encoding.equalsIgnoreCase("gzip")    => GZIPInputStream(conn.getInputStream)
                case Some(encoding) if encoding.equalsIgnoreCase("deflate") => InflaterInputStream(conn.getInputStream)
                case _                                                      => conn.getInputStream
              }

              Try {
                Using.resources(inputStream, new FileOutputStream(fileName.toString)) { (is, fos) =>
                  val buffer = new Array[Byte](4096)
                  Iterator
                    .continually(is.read(buffer))
                    .takeWhile(_ != -1)
                    .foreach(bytesRead => fos.write(buffer, 0, bytesRead))
                }
              } match {
                case Failure(exception) =>
                  report.error(
                    Category.DependencyResolution,
                    s"Exception occurred while downloading $fileName (${dependency.name}:${dependency.version})",
                    cause = Some(exception),
                    logger = logger
                  )
                case Success(_) =>
                  logger.info(s"Successfully downloaded dependency ${dependency.name}:${dependency.version}")
              }
            case Some(conn: HttpURLConnection) =>
              report.error(
                Category.DependencyResolution,
                s"Connection to $url responded with non-200 code ${conn.getResponseCode}",
                logger = logger
              )
            case _ =>
              report.error(Category.DependencyResolution, "Unknown URL connection made, aborting", logger = logger)
          }
        } catch {
          case exception: Throwable =>
            report.error(
              Category.DependencyResolution,
              s"Unable to download dependency ${dependency.name}:${dependency.version}",
              cause = Some(exception),
              logger = logger
            )
        } finally {
          connection.foreach(_.disconnect())
        }
      }
    }
  }

  /** Unzips all the `pkg` files and extracts the `DLL`, `XML`, and `PDB` files.
    *
    * @param targetDir
    *   the temporary directory containing all of the successfully downloaded dependencies.
    */
  private def unzipDependencies(targetDir: Path): Unit = {

    def zipFilter(zipEntry: ZipEntry): Boolean = {
      val isZipSlip = zipEntry.getName.contains("..")
      !isZipSlip && (zipEntry.isDirectory || zipEntry.getName.matches(".*lib.*\\.(dll|xml|pdb)$"))
    }

    targetDir.listFiles().foreach { pkg =>
      // Will unzip to `targetDir/lib` and clean-up
      pkg.unzipTo(targetDir, zipFilter)
      FileUtil.delete(pkg, swallowIoExceptions = true)
    }

    // Move and merge files
    val libDir = targetDir / "lib"
    if (Files.isDirectory(libDir)) {
      // Sometimes these dependencies will include DLLs for multiple version of dotnet, we only want one
      libDir.walk().filterNot(_ == libDir).filterNot(Files.isDirectory(_)).distinctBy(_.fileName).foreach { f =>
        f.copyTo(targetDir / f.fileName)
      }
      // Clean-up lib dir
      FileUtil.delete(libDir, swallowIoExceptions = true)
    }
  }

  /** Given a directory of all the summaries, will produce a summary thereof.
    * @param targetDir
    *   the directory with all the dependencies.
    * @return
    *   a summary of all the dependencies.
    */
  private def summarizeDependencies(targetDir: Path): CSharpProgramSummary = {
    val astGenRunner = new DotNetAstGenRunner(config.withInputPath(targetDir.toString))
    // Summaries of third-party dependencies are best-effort: a failing astgen must not fail the analysis of the project.
    val parsedFiles = Try(astGenRunner.execute(targetDir)) match {
      case Success(astGenRunnerResult) => astGenRunnerResult.parsedFiles
      case Failure(exception)          =>
        report.warn(
          Category.DependencyResolution,
          s"Unable to summarize dependencies in '$targetDir', skipping",
          cause = Some(exception),
          logger = logger
        )
        List.empty
    }
    val summaries = parsedFiles
      .map(path => Paths.get(path))
      .flatMap { file =>
        Using.resource(Files.newInputStream(file)) { fis =>
          CSharpProgramSummary.jsonToInitialMapping(fis) match {
            case Failure(exception) =>
              report.error(
                Category.DependencyResolution,
                s"Unable to parse JSON program summary at $file",
                cause = Some(exception),
                logger = logger
              )
              None
            case Success(parsedJson) =>
              Option(parsedJson)
          }
        }
      }
      .map(CSharpProgramSummary(_))
    CSharpProgramSummary(summaries)
  }
}
