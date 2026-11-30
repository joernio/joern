package io.joern.c2cpg.parser

import io.joern.c2cpg.{Config, Main}
import io.joern.c2cpg.passes.AstCreationPass
import io.shiftleft.semanticcpg.utils.FileUtil
import io.joern.x2cpg.X2Cpg
import io.shiftleft.semanticcpg.utils.FileUtil.*
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

import java.nio.file.Files

class HeaderSearchTests extends AnyWordSpec with Matchers {

  "An include written relative to an include path" should {
    "be read from the include path, not from a path next to the includer" in {
      FileUtil.usingTemporaryDirectory("headerSearch") { dir =>
        Files.createDirectories(dir / "lib")
        Files.createDirectories(dir / "common")
        val source = dir / "lib" / "a.cpp"
        val code   = "#include \"common/utils.hpp\"\nvoid use(Thing t) { take(t); }\n"
        Files.writeString(source, code)
        Files.writeString(
          dir / "common" / "utils.hpp",
          "#pragma once\n#include \"lib/oem.hpp\"\nvoid take(Thing t) {}\n"
        )
        Files.writeString(
          dir / "lib" / "oem.hpp",
          "#pragma once\n#include \"common/utils.hpp\"\nstruct Thing { int v; };\n"
        )

        val config     = Config(includePaths = Seq(dir.toString)).withInputPath(dir.toString)
        val parser     = new CdtParser(config, new HeaderFileFinder(config), None)
        val List(unit) = parser.parse(code, source, AstCreationPass.Accumulator()).toList
        val includes   = unit.getIncludeDirectives.toList.map(include => include.getName.toString -> include.getPath)
        includes shouldBe List(
          "common/utils.hpp" -> (dir / "common" / "utils.hpp").toString,
          "lib/oem.hpp"      -> (dir / "lib" / "oem.hpp").toString,
          "common/utils.hpp" -> (dir / "common" / "utils.hpp").toString
        )
        unit.getPreprocessorProblems shouldBe empty
      }
    }
  }

  "An include that a given include path holds" should {
    "be read from the include path, not from a header of the same name elsewhere in the code base" in {
      FileUtil.usingTemporaryDirectory("headerSearch") { dir =>
        Files.createDirectories(dir / "include" / "x")
        Files.createDirectories(dir / "lib" / "old" / "x")
        val source = dir / "lib" / "a.c"
        val code   = "#include \"x/cfg.h\"\nint value = CFG;\n"
        Files.writeString(source, code)
        Files.writeString(dir / "include" / "x" / "cfg.h", "#define CFG 1\n")
        Files.writeString(dir / "lib" / "old" / "x" / "cfg.h", "#define CFG 2\n")

        val config     = Config(includePaths = Seq((dir / "include").toString)).withInputPath(dir.toString)
        val parser     = new CdtParser(config, new HeaderFileFinder(config), None)
        val List(unit) = parser.parse(code, source, AstCreationPass.Accumulator()).toList
        unit.getIncludeDirectives.toList.map(_.getPath) shouldBe List((dir / "include" / "x" / "cfg.h").toString)
      }
    }
  }

  "An include_next of a header that two wrappers of the code base hold" should {
    "not be answered with the other wrapper, which includes it back" in {
      FileUtil.usingTemporaryDirectory("headerSearch") { dir =>
        // a wrapper of a system header, as gnulib writes them
        val wrapper =
          """#if defined ALREADY_INCLUDING_LIMITS_H
            |#include_next <limits.h>
            |#else
            |#define ALREADY_INCLUDING_LIMITS_H
            |#include_next <limits.h>
            |#undef ALREADY_INCLUDING_LIMITS_H
            |#endif
            |""".stripMargin
        Files.createDirectories(dir / "a")
        Files.createDirectories(dir / "b")
        Files.writeString(dir / "a" / "limits.h", wrapper)
        Files.writeString(dir / "b" / "limits.h", wrapper)
        val source = dir / "x.c"
        val code   = "#include <limits.h>\n"
        Files.writeString(source, code)

        val config     = Config(includePaths = Seq((dir / "a").toString)).withInputPath(dir.toString)
        val parser     = new CdtParser(config, new HeaderFileFinder(config), None)
        val List(unit) = parser.parse(code, source, AstCreationPass.Accumulator()).toList
        // CDT itself searches the include path again for b's `#include_next`, as b is on none of them
        unit.getIncludeDirectives.toList
          .filter(_.isActive)
          .map(include => Option(include.getPath).filter(_.nonEmpty)) shouldBe List(
          Some((dir / "a" / "limits.h").toString),
          Some((dir / "b" / "limits.h").toString),
          Some((dir / "a" / "limits.h").toString),
          None
        )
      }
    }

    "not loop when the include_next names the header through a macro or on a continued line" in {
      Seq("#define NEXT_LIMITS_H <limits.h>\n#include_next NEXT_LIMITS_H\n", "#include_next \\\n  <limits.h>\n")
        .foreach { next =>
          FileUtil.usingTemporaryDirectory("headerSearch") { dir =>
            val wrapper =
              s"#if defined ALREADY_INCLUDING_LIMITS_H\n$next#else\n#define ALREADY_INCLUDING_LIMITS_H\n$next#undef ALREADY_INCLUDING_LIMITS_H\n#endif\n"
            Files.createDirectories(dir / "a")
            Files.createDirectories(dir / "b")
            Files.writeString(dir / "a" / "limits.h", wrapper)
            Files.writeString(dir / "b" / "limits.h", wrapper)
            val source = dir / "x.c"
            val code   = "#include <limits.h>\n"
            Files.writeString(source, code)

            val config     = Config(includePaths = Seq((dir / "a").toString)).withInputPath(dir.toString)
            val parser     = new CdtParser(config, new HeaderFileFinder(config), None)
            val List(unit) = parser.parse(code, source, AstCreationPass.Accumulator()).toList
            unit.getIncludeDirectives.count(_.isActive) shouldBe 4
          }
        }
    }

    "be answered with the header the wrapper wraps" in {
      FileUtil.usingTemporaryDirectory("headerSearch") { dir =>
        Files.createDirectories(dir / "app")
        Files.createDirectories(dir / "wrap")
        Files.createDirectories(dir / "libc" / "include")
        Files.writeString(dir / "wrap" / "stdio.h", "#pragma once\n#include_next <stdio.h>\n#define WRAP 1\n")
        Files.writeString(dir / "libc" / "include" / "stdio.h", "#pragma once\n#define LIBC_STDIO 1\n")
        val source = dir / "app" / "x.c"
        val code   = "#include <stdio.h>\n"
        Files.writeString(source, code)

        val config     = Config().withInputPath(dir.toString)
        val parser     = new CdtParser(config, new HeaderFileFinder(config), None)
        val List(unit) = parser.parse(code, source, AstCreationPass.Accumulator()).toList
        unit.getMacroDefinitions.toList.map(_.getName.toString).sorted shouldBe List("LIBC_STDIO", "WRAP")
      }
    }
  }

  "Headers that include another header of their own file name" should {
    "each be answered with that header" in {
      FileUtil.usingTemporaryDirectory("headerSearch") { dir =>
        Seq("a", "b", "c", "old/b").foreach(sub => Files.createDirectories(dir / sub))
        Files.writeString(dir / "a" / "types.h", "#include \"b/types.h\"\n")
        Files.writeString(dir / "c" / "types.h", "#include \"b/types.h\"\n")
        Files.writeString(dir / "b" / "types.h", "#pragma once\n")
        Files.writeString(dir / "old" / "b" / "types.h", "#pragma once\n")
        val source = dir / "x.c"
        val code   = "#include \"a/types.h\"\n#include \"c/types.h\"\n"
        Files.writeString(source, code)

        val config     = Config().withInputPath(dir.toString)
        val parser     = new CdtParser(config, new HeaderFileFinder(config), None)
        val List(unit) = parser.parse(code, source, AstCreationPass.Accumulator()).toList
        unit.getIncludeDirectives.toList.map(_.getPath) shouldBe List(
          (dir / "a" / "types.h").toString,
          (dir / "b" / "types.h").toString,
          (dir / "c" / "types.h").toString,
          (dir / "b" / "types.h").toString
        )
      }
    }
  }

  "An unguarded header that includes another header of its own file name, included twice" should {
    "read that header both times" in {
      FileUtil.usingTemporaryDirectory("headerSearch") { dir =>
        Seq("src", "a", "b", "c").foreach(sub => Files.createDirectories(dir / sub))
        Files.writeString(dir / "a" / "types.h", "#include \"b/types.h\"\n")
        Files.writeString(dir / "b" / "types.h", "#define B_TYPES 1\n")
        Files.writeString(dir / "c" / "types.h", "#define C_TYPES 1\n")
        val source = dir / "src" / "x.c"
        val code   = "#include \"a/types.h\"\n#include \"a/types.h\"\n"
        Files.writeString(source, code)

        val config     = Config().withInputPath(dir.toString)
        val parser     = new CdtParser(config, new HeaderFileFinder(config), None)
        val List(unit) = parser.parse(code, source, AstCreationPass.Accumulator()).toList
        unit.getMacroDefinitions.toList.map(_.getName.toString) shouldBe List("B_TYPES", "B_TYPES")
      }
    }
  }

  "An unguarded wrapper included twice" should {
    "reach the header it wraps both times" in {
      FileUtil.usingTemporaryDirectory("headerSearch") { dir =>
        Files.createDirectories(dir / "compat")
        Files.createDirectories(dir / "libc" / "include")
        Files.writeString(dir / "compat" / "assert.h", "#include_next <assert.h>\n")
        Files.writeString(
          dir / "libc" / "include" / "assert.h",
          "#undef assert\n#ifdef NDEBUG\n#define assert(e) ((void)0)\n#else\n#define assert(e) check(e)\n#endif\n"
        )
        val source = dir / "x.c"
        val code   = "#define NDEBUG\n#include <assert.h>\n#undef NDEBUG\n#include <assert.h>\n"
        Files.writeString(source, code)

        val config     = Config().withInputPath(dir.toString)
        val parser     = new CdtParser(config, new HeaderFileFinder(config), None)
        val List(unit) = parser.parse(code, source, AstCreationPass.Accumulator()).toList
        unit.getMacroDefinitions.toList.map(_.getName.toString).count(_ == "assert") shouldBe 2
      }
    }

    "reach the header it wraps both times when that header mentions an include_next in a comment" in {
      FileUtil.usingTemporaryDirectory("headerSearch") { dir =>
        Files.createDirectories(dir / "compat")
        Files.createDirectories(dir / "libc" / "include")
        Files.writeString(dir / "compat" / "assert.h", "#include_next <assert.h>\n")
        Files.writeString(
          dir / "libc" / "include" / "assert.h",
          "/* a port may wrap this file:\n#include_next <assert.h>\n*/\n#undef assert\n#ifdef NDEBUG\n#define assert(e) ((void)0)\n#else\n#define assert(e) check(e)\n#endif\n"
        )
        val source = dir / "x.c"
        val code   = "#define NDEBUG\n#include <assert.h>\n#undef NDEBUG\n#include <assert.h>\n"
        Files.writeString(source, code)

        val config     = Config().withInputPath(dir.toString)
        val parser     = new CdtParser(config, new HeaderFileFinder(config), None)
        val List(unit) = parser.parse(code, source, AstCreationPass.Accumulator()).toList
        unit.getMacroDefinitions.toList.map(_.getName.toString).count(_ == "assert") shouldBe 2
      }
    }
  }

  "A header that asked for another header of its file name" should {
    "still be answered when another header asks for it" in {
      FileUtil.usingTemporaryDirectory("headerSearch") { dir =>
        Seq("src", "a", "b", "c", "deep/deeper/z/a").foreach(sub => Files.createDirectories(dir / sub))
        Files.writeString(dir / "a" / "types.h", "#pragma once\n#define A_TYPES 1\n#include \"b/types.h\"\n")
        Files.writeString(dir / "b" / "types.h", "#pragma once\n#define B_TYPES 1\n")
        Files.writeString(dir / "deep" / "deeper" / "z" / "a" / "types.h", "#define Z_TYPES 1\n")
        Files.writeString(dir / "c" / "user.h", "#include \"a/types.h\"\n")
        val source = dir / "src" / "x.c"
        val code   = "#include \"a/types.h\"\n#include \"c/user.h\"\n"
        Files.writeString(source, code)

        val config     = Config().withInputPath(dir.toString)
        val parser     = new CdtParser(config, new HeaderFileFinder(config), None)
        val List(unit) = parser.parse(code, source, AstCreationPass.Accumulator()).toList
        unit.getMacroDefinitions.toList.map(_.getName.toString) shouldBe List("A_TYPES", "B_TYPES")
      }
    }
  }

  "An unguarded header found by name that its own include re-enters" should {
    "be read again" in {
      FileUtil.usingTemporaryDirectory("headerSearch") { dir =>
        Seq("src", "lib/a", "lib/b", "lib/c").foreach(sub => Files.createDirectories(dir.resolve(sub)))
        Files.writeString(
          dir / "lib" / "a" / "t.h",
          "#ifndef A_SECOND\n#define A_FIRST 1\n#include \"b/t.h\"\n#else\n#define A_AGAIN 1\n#endif\n"
        )
        Files.writeString(dir / "lib" / "b" / "t.h", "#define A_SECOND 1\n#include \"a/t.h\"\n")
        Files.writeString(dir / "lib" / "c" / "t.h", "#define C_T 1\n")
        val source = dir / "src" / "x.c"
        val code   = "#include \"a/t.h\"\n"
        Files.writeString(source, code)

        val config     = Config().withInputPath(dir.toString)
        val parser     = new CdtParser(config, new HeaderFileFinder(config), None)
        val List(unit) = parser.parse(code, source, AstCreationPass.Accumulator()).toList
        unit.getMacroDefinitions.toList.map(_.getName.toString) shouldBe List("A_FIRST", "A_SECOND", "A_AGAIN")
      }
    }
  }

  "Unguarded headers found by name that are re-entered while still open" should {
    // a counter: each pass through the header raises LEVEL by one and defines SEEN<level>
    val counter =
      "#if !defined(LEVEL)\n#define LEVEL 1\n#define SEEN1 1\n#elif LEVEL == 1\n#undef LEVEL\n#define LEVEL 2\n" +
        "#define SEEN2 1\n#elif LEVEL == 2\n#undef LEVEL\n#define LEVEL 3\n#define SEEN3 1\n#endif\n"

    // Known limit: on its second request for "b/t.h", a/t.h is answered nothing, as b/t.h is still open; an include
    // path that finds the headers gives three passes
    "make two passes where two of them include each other" in {
      FileUtil.usingTemporaryDirectory("headerSearch") { dir =>
        Seq("src", "lib/a", "lib/b").foreach(sub => Files.createDirectories(dir.resolve(sub)))
        Files.writeString(dir / "lib" / "a" / "t.h", counter + "#if LEVEL < 3\n#include \"b/t.h\"\n#endif\n")
        Files.writeString(dir / "lib" / "b" / "t.h", "#include \"a/t.h\"\n")
        val source = dir / "src" / "x.c"
        val code   = "#include \"a/t.h\"\n"
        Files.writeString(source, code)

        val config     = Config().withInputPath(dir.toString)
        val parser     = new CdtParser(config, new HeaderFileFinder(config), None)
        val List(unit) = parser.parse(code, source, AstCreationPass.Accumulator()).toList
        unit.getMacroDefinitions.toList.map(_.getName.toString).filter(_.startsWith("SEEN")) shouldBe
          List("SEEN1", "SEEN2")
      }
    }

    // Known limit: a header is never its own answer, so an include of itself is not read; an include path that finds
    // it gives three passes
    "make one pass where one includes itself" in {
      FileUtil.usingTemporaryDirectory("headerSearch") { dir =>
        Seq("src", "lib/a").foreach(sub => Files.createDirectories(dir.resolve(sub)))
        Files.writeString(dir / "lib" / "a" / "t.h", counter + "#if LEVEL < 3\n#include \"a/t.h\"\n#endif\n")
        val source = dir / "src" / "x.c"
        val code   = "#include \"a/t.h\"\n"
        Files.writeString(source, code)

        val config     = Config().withInputPath(dir.toString)
        val parser     = new CdtParser(config, new HeaderFileFinder(config), None)
        val List(unit) = parser.parse(code, source, AstCreationPass.Accumulator()).toList
        unit.getMacroDefinitions.toList.map(_.getName.toString).filter(_.startsWith("SEEN")) shouldBe List("SEEN1")
      }
    }
  }

  "An include beside an include_next of the same header in a branch not taken" should {
    "be answered by name" in {
      FileUtil.usingTemporaryDirectory("headerSearch") { dir =>
        Files.createDirectories(dir / "src" / "sub")
        Files.createDirectories(dir / "include")
        Files.writeString(dir / "include" / "cfg.h", "#define CFG 1\n")
        Files.writeString(
          dir / "src" / "sub" / "wrap.h",
          "#ifdef USE_NEXT\n#include_next <cfg.h>\n#else\n#include <cfg.h>\n#endif\n"
        )
        val source = dir / "src" / "x.c"
        val code   = "#include \"sub/wrap.h\"\n"
        Files.writeString(source, code)

        val config     = Config().withInputPath(dir.toString)
        val parser     = new CdtParser(config, new HeaderFileFinder(config), None)
        val List(unit) = parser.parse(code, source, AstCreationPass.Accumulator()).toList
        unit.getMacroDefinitions.toList.map(_.getName.toString) shouldBe List("CFG")
      }
    }
  }

  "Include paths given on the command line" should {
    "be searched in the order given, each once" in {
      FileUtil.usingTemporaryDirectory("headerSearch") { dir =>
        val includeDirs = (0 until 8).map(i => dir / s"inc$i")
        includeDirs.zipWithIndex.foreach { case (includeDir, i) =>
          Files.createDirectories(includeDir)
          Files.writeString(includeDir / "config.h", s"#define CONFIG_FROM $i\n")
        }
        val source = dir / "x.c"
        val code   = "#include <config.h>\nint from = CONFIG_FROM;\n"
        Files.writeString(source, code)

        val includeArgs = (includeDirs :+ includeDirs(3)).flatMap(includeDir => Seq("--include", includeDir.toString))
        val args        = Array(dir.toString, "--output", (dir / "cpg.bin").toString) ++ includeArgs
        val config      = X2Cpg.parseCommandLine(args, Main.cmdLineParser, Main.frontend.defaultConfig) match {
          case Some(parsed: Config) => parsed
          case _                    => fail("arguments not parsed")
        }
        ParserConfig.fromConfig(config, None).userIncludePaths.toList shouldBe includeDirs.toList

        val parser     = new CdtParser(config, new HeaderFileFinder(config), None)
        val List(unit) = parser.parse(code, source, AstCreationPass.Accumulator()).toList
        unit.getIncludeDirectives.toList.map(_.getPath) shouldBe List((includeDirs.head / "config.h").toString)
      }
    }
  }

}
