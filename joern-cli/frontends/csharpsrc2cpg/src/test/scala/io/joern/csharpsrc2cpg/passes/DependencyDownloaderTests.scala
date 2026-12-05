package io.joern.csharpsrc2cpg.passes

import io.joern.csharpsrc2cpg.Config
import io.joern.csharpsrc2cpg.testfixtures.{CSharpCode2CpgFixture, OfflineNuGet}
import io.joern.x2cpg.testfixtures.LocalHttpServer.Response
import io.joern.x2cpg.testfixtures.{LocalHttpServer, TestZip}
import io.shiftleft.codepropertygraph.generated.Cpg
import io.shiftleft.semanticcpg.language.*

import java.nio.charset.StandardCharsets

/** Exercises the NuGet download logic against a local server, so that the tests neither depend on nuget.org nor on its
  * rate limits.
  */
class DependencyDownloaderTests extends CSharpCode2CpgFixture {

  private val Source =
    """
      |using Acme.Widgets;
      |
      |public class Foo {
      |  static void bar(Gadget gadget) {
      |    gadget.Spin();
      |  }
      |}
      |""".stripMargin

  private def csproj(packageReference: String): String =
    s"""
       |<Project Sdk="Microsoft.NET.Sdk">
       |    <ItemGroup>
       |      $packageReference
       |    </ItemGroup>
       |</Project>
       |""".stripMargin

  /** A package whose `lib` folder holds a file that is not a valid assembly. Summarizing it must not break the analysis
    * of the project.
    */
  private def nupkg: Array[Byte] =
    TestZip.build(
      "Acme.Widgets.nuspec"         -> "<package/>".getBytes(StandardCharsets.UTF_8),
      "lib/net8.0/Acme.Widgets.dll" -> Array[Byte](1, 2, 3)
    )

  private def cpgWithDownloads(packageReference: String): Cpg = {
    code(Source)
      .moreCode(csproj(packageReference), "Foo.csproj")
      .withConfig(Config().withUseBuiltinSummaries(false).withDownloadDependencies(true))
  }

  "a dependency with a version" should {

    "download the package and its symbol package" in LocalHttpServer.using { server =>
      server.serve("/api/v2/package/Acme.Widgets/1.2.3", Response.Ok(nupkg))
      server.serve("/api/v2/symbolpackage/Acme.Widgets/1.2.3", Response.Ok(nupkg))

      OfflineNuGet.using(server) {
        val cpg = cpgWithDownloads("""<PackageReference Include="Acme.Widgets" Version="1.2.3" />""")
        cpg.dependency.name.l shouldBe List("Acme.Widgets")
        cpg.call("Spin").size shouldBe 1
      }

      server.requestCount("/api/v2/package/Acme.Widgets/1.2.3") shouldBe 1
      server.requestCount("/api/v2/symbolpackage/Acme.Widgets/1.2.3") shouldBe 1
      server.requestCount("/v3-flatcontainer/acme.widgets/index.json") shouldBe 0
    }

    "still analyze the project if the package is unknown" in LocalHttpServer.using { server =>
      OfflineNuGet.using(server) {
        val cpg = cpgWithDownloads("""<PackageReference Include="Acme.Widgets" Version="1.2.3" />""")
        cpg.dependency.name.l shouldBe List("Acme.Widgets")
        cpg.call("Spin").size shouldBe 1
      }

      server.requestCount("/api/v2/package/Acme.Widgets/1.2.3") shouldBe 1
    }

    "still analyze the project if NuGet reports an error" in LocalHttpServer.using { server =>
      server.serve("/api/v2/package/Acme.Widgets/1.2.3", Response.Status(429))
      server.serve("/api/v2/symbolpackage/Acme.Widgets/1.2.3", Response.Status(503))

      OfflineNuGet.using(server) {
        cpgWithDownloads("""<PackageReference Include="Acme.Widgets" Version="1.2.3" />""").call("Spin").size shouldBe 1
      }
    }

  }

  "a dependency without a version" should {

    "be downloaded in the latest version that NuGet lists" in LocalHttpServer.using { server =>
      server.serve(
        "/v3-flatcontainer/acme.widgets/index.json",
        Response.Ok("""{"versions": ["1.0.0", "1.1.0", "2.0.0"]}""".getBytes(StandardCharsets.UTF_8))
      )
      server.serve("/api/v2/package/Acme.Widgets/2.0.0", Response.Ok(nupkg))
      server.serve("/api/v2/symbolpackage/Acme.Widgets/2.0.0", Response.Ok(nupkg))

      OfflineNuGet.using(server) {
        cpgWithDownloads("""<PackageReference Include="Acme.Widgets" />""").call("Spin").size shouldBe 1
      }

      server.requestCount("/v3-flatcontainer/acme.widgets/index.json") shouldBe 1
      server.requestCount("/api/v2/package/Acme.Widgets/2.0.0") shouldBe 1
      server.requestCount("/api/v2/symbolpackage/Acme.Widgets/2.0.0") shouldBe 1
    }

    "be skipped if NuGet does not know the package" in LocalHttpServer.using { server =>
      OfflineNuGet.using(server) {
        cpgWithDownloads("""<PackageReference Include="Acme.Widgets" />""").call("Spin").size shouldBe 1
      }

      server.requestCount("/v3-flatcontainer/acme.widgets/index.json") shouldBe 1
    }

  }

  "dependencies already covered by the built-in summaries" should {

    "not be downloaded" in LocalHttpServer.using { server =>
      OfflineNuGet.using(server) {
        val cpg = code("""
            |using Microsoft.EntityFrameworkCore;
            |
            |public class Foo {
            |  static void bar(ModelBuilder modelBuilder) {
            |    modelBuilder.Entity("test");
            |  }
            |}
            |""".stripMargin)
          .moreCode(
            csproj("""<PackageReference Include="Microsoft.EntityFrameworkCore" Version="6.0.36" />"""),
            "Foo.csproj"
          )
          .withConfig(Config().withDownloadDependencies(true))
        cpg.call("Entity").methodFullName.l shouldBe List(
          "Microsoft.EntityFrameworkCore.ModelBuilder.Entity:Microsoft.EntityFrameworkCore.Metadata.Builders.EntityTypeBuilder(System.String)"
        )
      }

      server.requestCount("/api/v2/package/Microsoft.EntityFrameworkCore/6.0.36") shouldBe 0
    }

  }

}
