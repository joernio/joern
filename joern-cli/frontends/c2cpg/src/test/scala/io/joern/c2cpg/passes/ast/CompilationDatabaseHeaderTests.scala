package io.joern.c2cpg.passes.ast

import io.joern.c2cpg.{C2Cpg, Config}
import io.shiftleft.codepropertygraph.generated.DispatchTypes
import io.shiftleft.semanticcpg.language.*
import io.shiftleft.semanticcpg.language.types.structure.FileTraversal
import io.shiftleft.semanticcpg.utils.FileUtil
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

import java.nio.file.{Files, Path}

class CompilationDatabaseHeaderTests extends AnyWordSpec with Matchers {
  private def projectConfig(directory: Path, sources: String*): Config = {
    val database = directory.resolve("compile_commands.json")
    val commands = sources.map { source =>
      ujson.Obj("directory" -> directory.toString, "arguments" -> ujson.Arr("cc", "-c", source), "file" -> source)
    }
    Files.writeString(database, ujson.Arr.from(commands).render())
    Config()
      .withInputPath(directory.toString)
      .withOutputPath(directory.resolve("cpg.bin").toString)
      .withCompilationDatabase(database.toString)
  }

  "Compilation database header parsing" should {
    "include recorded headers without scanning unused or external headers" in {
      FileUtil.usingTemporaryDirectory("compilation-database-headers") { directory =>
        val project = Files.createDirectory(directory.resolve("project"))
        Files.writeString(
          project.resolve("main.c"),
          "#include \"included.h\"\n#include \"../external.h\"\nint main(void) { return 0; }"
        )
        Files.writeString(project.resolve("included.h"), "struct included { int value; };")
        Files.writeString(project.resolve("unused.h"), "struct unused { int unused_value; };")
        Files.writeString(directory.resolve("external.h"), "struct external { int external_value; };")

        val cpg = new C2Cpg().createCpg(projectConfig(project, "main.c")).get
        try {
          cpg.file.nameNot(FileTraversal.UNKNOWN, "<includes>").name.toSet shouldBe Set("main.c", "included.h")
          cpg.typeDecl.nameExact("included").member.name.l shouldBe List("value")
          cpg.member.nameExact("unused_value", "external_value") shouldBe empty
        } finally cpg.close()
      }
    }

    "respect header exclusions" in {
      FileUtil.usingTemporaryDirectory("compilation-database-headers") { directory =>
        Files.writeString(directory.resolve("main.c"), "#include \"ignored.h\"\nint main(void) { return 0; }")
        Files.writeString(directory.resolve("ignored.h"), "struct ignored { int value; };")

        val config = projectConfig(directory, "main.c").withIgnoredFilesRegex("ignored\\.h")
        val cpg    = new C2Cpg().createCpg(config).get
        try {
          cpg.file.nameNot(FileTraversal.UNKNOWN, "<includes>").name.l shouldBe List("main.c")
          cpg.member.nameExact("value") shouldBe empty
        } finally cpg.close()
      }
    }

    "retain explicitly configured headers that are not included by a source file" in {
      FileUtil.usingTemporaryDirectory("compilation-database-headers") { directory =>
        Files.writeString(directory.resolve("main.c"), "int main(void) { return 0; }")
        Files.writeString(directory.resolve("standalone.h"), "struct standalone { int value; };")

        val cpg = new C2Cpg().createCpg(projectConfig(directory, "main.c", "standalone.h")).get
        try {
          cpg.file.nameNot(FileTraversal.UNKNOWN, "<includes>").name.toSet shouldBe Set("main.c", "standalone.h")
          cpg.typeDecl.nameExact("standalone").member.name.l shouldBe List("value")
        } finally cpg.close()
      }
    }

    "retain the parser language through an external symlink to an input header" in {
      assume(!scala.util.Properties.isWin)
      FileUtil.usingTemporaryDirectory("compilation-database-headers") { directory =>
        val project = Files.createDirectory(directory.resolve("project"))
        val include = Files.createDirectory(project.resolve("include"))
        val build   = Files.createDirectory(directory.resolve("build"))
        Files.createSymbolicLink(build.resolve("machine"), include)
        Files.writeString(project.resolve("main.cpp"), "#include <machine/mode.h>\nint main() { return 0; }")
        Files.writeString(include.resolve("mode.h"), "namespace settings { struct mode { int flags; }; }")

        val config = projectConfig(project, "main.cpp").withIncludePaths(Seq(build.toString))
        val cpg    = new C2Cpg().createCpg(config).get
        try {
          cpg.typeDecl.fullNameExact("settings.mode").member.name.l shouldBe List("flags")
          cpg.file.nameNot(FileTraversal.UNKNOWN, "<includes>").name.toSet shouldBe Set("main.cpp", "include/mode.h")
        } finally cpg.close()
      }
    }

    "follow the configured machine header chain before falling back to a competing basename" in {
      assume(!scala.util.Properties.isWin)
      FileUtil.usingTemporaryDirectory("compilation-database-headers") { directory =>
        val project = Files.createDirectory(directory.resolve("project"))
        val system  = Files.createDirectory(project.resolve("sys"))
        val machine = Files.createDirectories(project.resolve("arch").resolve("arm64").resolve("include"))
        val build   = Files.createDirectory(directory.resolve("build"))
        Files.createSymbolicLink(build.resolve("machine"), machine)
        Files.writeString(
          project.resolve("main.c"),
          "#include <sys/param.h>\nvoid record_ipl(int);\nvoid entry(void) { CHECK_IPL(1); }"
        )
        Files.writeString(
          system.resolve("param.h"),
          "#ifndef _SYS_PARAM_H_\n#define _SYS_PARAM_H_\n#include <machine/param.h>\n#endif"
        )
        Files.writeString(
          machine.resolve("param.h"),
          "#ifndef _MACHINE_PARAM_H_\n#define _MACHINE_PARAM_H_\n#ifdef _KERNEL\n#include <machine/cpu.h>\n#endif\n#endif"
        )
        Files.writeString(
          machine.resolve("cpu.h"),
          "#ifndef _MACHINE_CPU_H_\n#define _MACHINE_CPU_H_\n#include <machine/intr.h>\n#endif"
        )
        Files.writeString(
          machine.resolve("intr.h"),
          """
            |#ifndef _MACHINE_INTR_H_
            |#define _MACHINE_INTR_H_
            |struct interrupt_state { int level; };
            |extern struct interrupt_state interrupt_state;
            |#ifdef DIAGNOSTIC
            |#define CHECK_IPL(x) do { if (interrupt_state.level < (x)) record_ipl(x); } while (0)
            |#else
            |#define CHECK_IPL(x) do {} while (0)
            |#endif
            |#endif
            |""".stripMargin
        )

        val config = projectConfig(project, "main.c")
          .withIncludePaths(Seq(project.toString, build.toString))
          .withDefines(Set("_KERNEL=1", "DIAGNOSTIC=1"))
        val command = ujson.Obj(
          "directory" -> project.toString,
          "arguments" -> ujson.Arr("cc", "-I" + project, "-I" + build, "-D_KERNEL=1", "-DDIAGNOSTIC=1", "-c", "main.c"),
          "file"      -> "main.c"
        )
        Files.writeString(project.resolve("compile_commands.json"), ujson.Arr(command).render())

        val cpg = new C2Cpg().createCpg(config).get
        try {
          val List(call) = cpg.method.nameExact("entry").ast.isCall.nameExact("CHECK_IPL").l
          call.dispatchType shouldBe DispatchTypes.INLINED
          call.macroExpansion.ast.isCall.nameExact("record_ipl").size shouldBe 1
          cpg.typeDecl.nameExact("interrupt_state").member.name.l shouldBe List("level")
        } finally cpg.close()
      }
    }

    "retain contextual basename fallback when configured paths cannot resolve an include" in {
      FileUtil.usingTemporaryDirectory("compilation-database-headers") { directory =>
        val near = Files.createDirectories(directory.resolve("near").resolve("include"))
        val far  = Files.createDirectories(directory.resolve("elsewhere").resolve("far"))
        Files.writeString(
          directory.resolve("near").resolve("main.c"),
          "#include <options.h>\nint entry(void) { return READ_OPTION(7); }"
        )
        Files.writeString(
          near.resolve("options.h"),
          "#define READ_OPTION(x) ((x) + 1)\nstruct selected { int nearby; };"
        )
        Files.writeString(
          far.resolve("options.h"),
          "#define READ_OPTION(x) ((x) + 2)\nstruct selected { int distant; };"
        )

        val cpg = new C2Cpg().createCpg(projectConfig(directory, "near/main.c")).get
        try {
          val List(call) = cpg.method.nameExact("entry").ast.isCall.nameExact("READ_OPTION").l
          call.dispatchType shouldBe DispatchTypes.INLINED
          call.macroExpansion.ast.isLiteral.code.l should contain("1")
          cpg.typeDecl.nameExact("selected").member.name.l shouldBe List("nearby")
          cpg.member.nameExact("distant") shouldBe empty
        } finally cpg.close()
      }
    }
  }
}
