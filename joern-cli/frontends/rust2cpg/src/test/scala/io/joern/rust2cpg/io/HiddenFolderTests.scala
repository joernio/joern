package io.joern.rust2cpg.io

import io.joern.rust2cpg.Config
import io.joern.rust2cpg.astgen.RustAstGenRunner
import io.shiftleft.semanticcpg.utils.FileUtil
import io.shiftleft.semanticcpg.utils.FileUtil.*
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

import java.nio.file.{Files, Path}

class HiddenFolderTests extends AnyWordSpec with Matchers {

  private def writeFile(file: Path, content: String): Unit = {
    file.createWithParentsIfNotExists(createParents = true)
    Files.writeString(file, content)
  }

  /** The crate in `.cache/vendored` is part of the project as a path dependency, but still must not be scanned. */
  private def writeProject(inputDir: Path): Unit = {
    writeFile(
      inputDir / "Cargo.toml",
      """[package]
        |name = "hidden_folders"
        |version = "0.1.0"
        |edition = "2021"
        |
        |[dependencies]
        |vendored = { path = ".cache/vendored" }
        |""".stripMargin
    )
    writeFile(inputDir / "src" / "lib.rs", "pub mod a;\npub mod generated;\npub use vendored::vendored;\n")
    writeFile(inputDir / "src" / "a.rs", "pub fn a() {}\n")
    writeFile(inputDir / "src" / "generated" / "mod.rs", "pub fn generated() {}\n")
    writeFile(inputDir / "src" / ".cache" / "stray.rs", "pub fn stray() {}\n")
    writeFile(inputDir / ".cache" / "stray.rs", "pub fn stray() {}\n")
    writeFile(
      inputDir / ".cache" / "vendored" / "Cargo.toml",
      """[package]
        |name = "vendored"
        |version = "0.1.0"
        |edition = "2021"
        |""".stripMargin
    )
    writeFile(inputDir / ".cache" / "vendored" / "src" / "lib.rs", "pub fn vendored() {}\n")
  }

  /** Runs rust_ast_gen on a project with hidden folders. Returns the files it wrote, relative to the output, and the
    * files the runner reports as parsed.
    */
  private def run(config: Config => Config, inputFolder: String = ""): (List[String], List[String]) = {
    FileUtil.usingTemporaryDirectory("rustHiddenIn") { root =>
      FileUtil.usingTemporaryDirectory("rustHiddenOut") { out =>
        val inputDir = if (inputFolder.isEmpty) root else root / inputFolder
        writeProject(inputDir)
        val result = new RustAstGenRunner(
          config(Config().withInputPath(inputDir.toString).withOutputPath(out.toString).withNoSysRoot(true))
        ).execute(out)
        def relative(file: Path): String = out.relativize(file).toString.replace('\\', '/')
        val written = out.walk().filter(file => Files.isRegularFile(file) && file.toString.endsWith(".json"))
        (written.map(relative).toList.sorted, result.parsedFiles.map(file => relative(Path.of(file))).sorted)
      }
    }
  }

  /** The files rust_ast_gen wrote: it must not even process the files in hidden folders. */
  private def generatedFiles(config: Config => Config, inputFolder: String = ""): List[String] =
    run(config, inputFolder)._1

  private val all = List("src/a.rs.json", "src/generated/mod.rs.json", "src/lib.rs.json")

  "rust_ast_gen" should {

    "not process files in hidden folders" in {
      generatedFiles(identity) shouldBe all
    }

    "not process files in hidden folders if the default excludes are disabled" in {
      generatedFiles(_.withDefaultIgnoredFilesRegex(Nil)) shouldBe all
    }

    "not process files in hidden folders if an exclude regex of the user is given" in {
      generatedFiles(_.withIgnoredFilesRegex("(.*[/\\\\])?generated")) shouldBe List("src/a.rs.json", "src/lib.rs.json")
    }

    "pass the exclude regex of the user to rust_ast_gen" in {
      generatedFiles(_.withIgnoredFilesRegex("src[/\\\\]a\\.rs")) shouldBe
        List("src/generated/mod.rs.json", "src/lib.rs.json")
    }

    "not fail on an exclude regex that rust_ast_gen cannot compile" in {
      val (written, parsed) = run(_.withIgnoredFilesRegex("(?!src[/\\\\]a\\.rs).*generated.*"))
      written shouldBe all
      parsed shouldBe List("src/a.rs.json", "src/lib.rs.json")
    }

    "process the input directory itself if it is hidden" in {
      generatedFiles(identity, ".project") shouldBe all
    }
  }
}
