package io.joern.php2cpg.passes

import com.github.sh4869.semver_parser.SemVer
import io.joern.php2cpg.Config
import io.joern.php2cpg.testfixtures.PhpCode2CpgFixture
import io.joern.php2cpg.utils.*
import io.joern.x2cpg.testfixtures.LocalHttpServer.Response
import io.joern.x2cpg.testfixtures.{LocalHttpServer, NetworkTest, ReachableUrl, TestZip}
import io.shiftleft.codepropertygraph.generated.Cpg
import io.shiftleft.semanticcpg.language.*

import java.nio.charset.StandardCharsets

/** The download of dependencies is exercised against a local server that plays Packagist and the hosts of the package
  * archives, so that the tests neither depend on public services nor on their rate limits.
  */
class PhpDownloadDependenciesTest extends PhpCode2CpgFixture(withPostProcessing = true) {

  /** A package as served by Packagist, together with the archive that its `dist` points to.
    *
    * @param psr
    *   the autoload kind (`psr-0` or `psr-4`) and the namespace to source directory mapping.
    * @param sources
    *   PHP files by their path relative to the package root.
    */
  private case class TestPackage(
    name: String,
    version: String,
    psr: String,
    namespaceToDir: (String, String),
    sources: Map[String, String]
  ) {
    def metadataPath: String = s"/p2/$name.json"
    def archivePath: String  = s"/dist/${name.replace('/', '-')}-$version.zip"

    def composerJson: String = {
      val (namespace, dir) = namespaceToDir
      val escaped          = namespace.replace("\\", "\\\\")
      s"""{"name": "$name", "autoload": {"$psr": {"$escaped": "$dir"}}}"""
    }

    /** Like on GitHub, the archive wraps everything in a folder that starts with the vendor name. */
    def archive: Array[Byte] = {
      val root = s"${name.replace('/', '-')}-abc123"
      TestZip.buildText(
        (s"$root/composer.json" -> composerJson) +:
          sources.toList.map { case (path, content) => s"$root/$path" -> content }*
      )
    }
  }

  private def metadata(server: LocalHttpServer, pack: TestPackage, versions: String*): Response = {
    val releases = versions.map { version =>
      s"""{"version": "$version", "version_normalized": "$version.0",
         | "dist": {"url": "${server.urlFor(
          pack.archivePath
        )}", "type": "zip", "reference": "abc123", "shasum": ""}}""".stripMargin
    }
    Response.Ok(s"""{"packages": {"${pack.name}": [${releases.mkString(",")}]}}""".getBytes(StandardCharsets.UTF_8))
  }

  /** Serves the given packages (every version that is requested at the metadata endpoint). */
  private def servePackages(server: LocalHttpServer, packages: TestPackage*): Unit = {
    packages.foreach { pack =>
      server.serve(pack.metadataPath, metadata(server, pack, pack.version))
      server.serve(pack.archivePath, Response.Ok(pack.archive))
    }
  }

  private def withPackagist[T](server: LocalHttpServer)(body: => T): T =
    DependencyDownloader.packagistApiOverride.withValue(Some(server.urlFor("/p2")))(body)

  private def phpClass(namespace: String, name: String, members: String = ""): String =
    s"""<?php
       |namespace $namespace;
       |
       |class $name {
       |$members
       |}
       |""".stripMargin

  "semantic versions from Packagist" should {

    "parse successfully" in {
      "3.0.0.0-beta1".asSemver shouldBe SemVer(3, 0, 0, None, None)
      "3.304.4".asSemver shouldBe SemVer(3, 304, 4, None, None)
      "v2.7.3".asSemver shouldBe SemVer(2, 7, 3, None, None)
    }

  }

  private def composerJson(requirements: (String, String)*): String = {
    val required = requirements.map { case (name, version) => s"""    "$name": "$version"""" }.mkString(",\n")
    s"""{
       |  "require": {
       |$required
       |  }
       |}""".stripMargin
  }

  private def projectCpg(composer: String, php: Option[String] = None): Cpg = {
    val withComposer = code(composer, "composer.json")
    php.fold(withComposer)(withComposer.moreCode(_)).withConfig(Config().withDownloadDependencies(true))
  }

  private val StorageSdk = TestPackage(
    "acme/storage-sdk",
    "3.304.4",
    "psr-4",
    "Acme\\Storage\\" -> "src/",
    Map(
      "src/StorageClient.php" -> phpClass(
        "Acme\\Storage",
        "StorageClient",
        "  public function __construct(array $args) {}"
      ),
      "src/Result.php" -> phpClass("Acme\\Storage", "Result")
    )
  )

  private val Orm = TestPackage(
    "acme/orm",
    "2.7.3",
    "psr-4",
    "Acme\\Orm\\" -> "src/",
    Map("src/EntityManager.php" -> phpClass("Acme\\Orm", "EntityManager"))
  )

  "a PHP project downloading a package" should {

    val composer = composerJson("acme/storage-sdk" -> "3.304.4", "acme/orm" -> "v2.7.3", "ext-json" -> "*")
    val php      = """<?php
        |require 'vendor/autoload.php';
        |
        |$s3 = new StorageClient([
        |    'version' => 'latest',
        |    'region'  => 'us-east-1',
        |]);
        |
        |""".stripMargin

    "download the library and populate the CPG with external high-level nodes" in LocalHttpServer.using { server =>
      servePackages(server, StorageSdk, Orm)
      withPackagist(server) {
        val cpg = projectCpg(composer, Some(php))
        inside(cpg.typeDecl.fullNameExact("Acme\\Storage\\StorageClient").headOption) { case Some(storageClient) =>
          storageClient.isExternal shouldBe true
          storageClient.method.size should be > 0
        }
        cpg.typeDecl.fullNameExact("Acme\\Orm\\EntityManager").isExternal.l shouldBe List(true)
      }

      server.requestCount(StorageSdk.metadataPath) shouldBe 1
      server.requestCount(StorageSdk.archivePath) shouldBe 1
      server.requestCount(Orm.archivePath) shouldBe 1
    }

    "download the library and infer the full name of `StorageClient` correctly" in LocalHttpServer.using { server =>
      servePackages(server, StorageSdk, Orm)
      withPackagist(server) {
        val cpg = projectCpg(composer, Some(php))
        cpg.call.nameExact("__construct").methodFullName.toSet shouldBe Set("Acme\\Storage\\StorageClient.__construct")
        cpg.identifier.nameExact("s3").typeFullName.toSet shouldBe Set("Acme\\Storage\\StorageClient")
      }
    }

  }

  "a PHP project with dependencies referencing the same base namespace & psr0 specifications" should {

    val shared = Seq(
      TestPackage(
        "shared/cache",
        "2.2.0",
        "psr-4",
        "Shared\\Common\\Cache\\" -> "lib/Shared/Common/Cache",
        Map("lib/Shared/Common/Cache/ArrayCache.php" -> phpClass("Shared\\Common\\Cache", "ArrayCache"))
      ),
      TestPackage(
        "shared/dbal",
        "3.6.6",
        "psr-4",
        "Shared\\DBAL\\" -> "src/",
        Map("src/Connection.php" -> phpClass("Shared\\DBAL", "Connection"))
      ),
      TestPackage(
        "shared/migrations",
        "3.6.0",
        "psr-4",
        "Shared\\Migrations\\" -> "lib/Shared/Migrations",
        Map("lib/Shared/Migrations/Migrator.php" -> phpClass("Shared\\Migrations", "Migrator"))
      ),
      TestPackage(
        "shared/orm",
        "2.16.1",
        "psr-0",
        "Shared\\ORM\\" -> "lib/Shared/ORM",
        Map("lib/Shared/ORM/EntityManager.php" -> phpClass("Shared\\ORM", "EntityManager"))
      ),
      TestPackage(
        "shared/persistence",
        "3.2.0",
        "psr-4",
        "Shared\\Persistence\\" -> "src/",
        Map("src/ObjectManager.php" -> phpClass("Shared\\Persistence", "ObjectManager"))
      )
    )

    "parse all namespaces and move the files to the correct locations" in LocalHttpServer.using { server =>
      servePackages(server, shared*)
      withPackagist(server) {
        val cpg = projectCpg(
          composerJson(
            "shared/cache"       -> "^2.2.0",
            "shared/dbal"        -> "^3.6.6",
            "shared/migrations"  -> "^3.6.0",
            "shared/orm"         -> "^2.16.1",
            "shared/persistence" -> "^3.2"
          )
        )
        cpg.typ.fullName.count(_.startsWith("Shared\\Common\\Cache\\")) should be > 0
        cpg.typ.fullName.count(_.startsWith("Shared\\DBAL\\")) should be > 0
        cpg.typ.fullName.count(_.startsWith("Shared\\Migrations\\")) should be > 0
        cpg.typ.fullName.count(_.startsWith("Shared\\ORM\\")) should be > 0
        cpg.typ.fullName.count(_.startsWith("Shared\\Persistence\\")) should be > 0
      }
    }

  }

  "a PHP project with dependencies with a non-semver like version" should {

    "resolve and still get all namespaces" in LocalHttpServer.using { server =>
      val cache = TestPackage(
        "shared/cache",
        "2.2.0",
        "psr-4",
        "Shared\\Common\\Cache\\" -> "src/",
        Map("src/ArrayCache.php" -> phpClass("Shared\\Common\\Cache", "ArrayCache"))
      )
      val orm = TestPackage(
        "shared/orm",
        "2.16.1",
        "psr-4",
        "Shared\\ORM\\" -> "src/",
        Map("src/EntityManager.php" -> phpClass("Shared\\ORM", "EntityManager"))
      )
      servePackages(server, cache, orm)
      withPackagist(server) {
        val cpg = projectCpg(composerJson("shared/cache" -> "abc/XY-1234/def", "shared/orm" -> "dev-main#8adb"))
        cpg.typ.fullName.count(_.startsWith("Shared\\Common\\Cache\\")) should be > 0
        cpg.typ.fullName.count(_.startsWith("Shared\\ORM\\")) should be > 0
      }
    }

  }

  "a PHP project depending on packages that cannot be downloaded" should {

    val php = "<?php\nfunction localFunction() {}\n"

    "skip packages that Packagist does not know and still resolve the others" in LocalHttpServer.using { server =>
      servePackages(server, StorageSdk)
      withPackagist(server) {
        val cpg = projectCpg(composerJson("acme/storage-sdk" -> "3.304.4", "acme/ghost" -> "1.0.0"), Some(php))
        cpg.typeDecl.fullNameExact("Acme\\Storage\\StorageClient").isExternal.l shouldBe List(true)
        cpg.method.nameExact("localFunction").size shouldBe 1
      }

      server.requestCount("/p2/acme/ghost.json") shouldBe 1
    }

    "skip packages whose archive is unavailable and still resolve the others" in LocalHttpServer.using { server =>
      servePackages(server, Orm)
      server.serve(StorageSdk.metadataPath, metadata(server, StorageSdk, StorageSdk.version))
      server.serve(StorageSdk.archivePath, Response.Status(503))
      withPackagist(server) {
        val cpg = projectCpg(composerJson("acme/storage-sdk" -> "3.304.4", "acme/orm" -> "v2.7.3"), Some(php))
        cpg.typeDecl.fullNameExact("Acme\\Storage\\StorageClient").size shouldBe 0
        cpg.typeDecl.fullNameExact("Acme\\Orm\\EntityManager").isExternal.l shouldBe List(true)
        cpg.method.nameExact("localFunction").size shouldBe 1
      }

      server.requestCount(StorageSdk.archivePath) shouldBe 1
    }

  }

  "a PHP project downloading a package from the real Packagist" should {

    "populate the CPG with the types of the package" taggedAs NetworkTest in {
      if (!ReachableUrl.isReachable("https://repo.packagist.org/p2/doctrine/cache.json")) {
        cancel("Packagist is not reachable")
      }
      val cpg = projectCpg(composerJson("doctrine/cache" -> "^2.2.0"))
      cpg.typ.fullName.count(_.startsWith("Doctrine\\Common\\Cache\\")) should be > 0
    }

  }

}
