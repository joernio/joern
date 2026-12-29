package io.joern.kotlin2cpg.compiler

import io.joern.kotlin2cpg.{Config, Kotlin2Cpg}
import io.shiftleft.semanticcpg.language.*
import io.shiftleft.semanticcpg.utils.FileUtil
import io.shiftleft.semanticcpg.utils.FileUtil.*
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

import java.nio.file.{Files, Path}
import java.util.jar.{JarEntry, JarOutputStream}
import scala.util.Using

class AnalysisFallbackTests extends AnyWordSpec with Matchers {

  private def writeJarWithTruncatedClass(jar: Path): Unit = {
    val truncatedClass = Array(0xca, 0xfe, 0xba, 0xbe, 0x00, 0x00, 0x00, 0x34, 0x00, 0x10, 0x0a).map(_.toByte)
    Using.resource(new JarOutputStream(Files.newOutputStream(jar))) { jarStream =>
      jarStream.putNextEntry(new JarEntry("com/x/Foo.class"))
      jarStream.write(truncatedClass)
      jarStream.closeEntry()
    }
  }

  "kotlin2cpg" should {

    "keep the source declarations when falling back to an analysis without dependencies" in {
      FileUtil.usingTemporaryDirectory("kotlin2cpgAnalysisFallback") { dir =>
        val src = Files.createDirectories(dir / "src")
        Files.writeString(
          src / "A.kt",
          """package p
            |
            |import com.x.Foo
            |
            |fun f(a: Foo): Int = a.hashCode()
            |
            |class K { fun g(): String = "x" }
            |""".stripMargin
        )
        val libs = Files.createDirectories(dir / "libs")
        writeJarWithTruncatedClass(libs / "broken.jar")

        val config = Config()
          .withInputPath(src.toString)
          .withOutputPath((dir / "cpg.bin").toString)
          .withClasspath(Set(libs.toString))

        Using.resource(new Kotlin2Cpg().createCpg(config).get) { cpg =>
          cpg.method.isExternal(false).name.l.sorted shouldBe List("<global>", "<init>", "f", "g")
        }
      }
    }
  }
}
