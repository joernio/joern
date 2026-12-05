package io.joern.javasrc2cpg.testfixtures

import io.shiftleft.semanticcpg.utils.FileUtil

import java.io.{ByteArrayOutputStream, IOException}
import java.nio.file.{Files, Path}
import java.util.jar.{JarEntry, JarOutputStream}
import javax.tools.ToolProvider
import scala.jdk.CollectionConverters.*

/** Builds small jars from Java sources at test time, so tests that need a library on the inference classpath do not
  * have to download one.
  */
object TestJar {

  /** Compiles `sources` (relative file path, e.g. `com/example/Foo.java` or `module-info.java` -> source code) and
    * returns the resulting jar as bytes.
    */
  def build(sources: Map[String, String]): Array[Byte] = {
    val compiler = Option(ToolProvider.getSystemJavaCompiler).getOrElse(
      throw new IllegalStateException("Building test jars requires a JDK, but only a JRE is available")
    )
    FileUtil.usingTemporaryDirectory("test-jar-") { tmpDir =>
      val srcDir = Files.createDirectories(tmpDir.resolve("src"))
      val outDir = Files.createDirectories(tmpDir.resolve("out"))
      val files  = sources.toList.sortBy(_._1).map { case (relativePath, content) =>
        val file = srcDir.resolve(relativePath)
        Files.createDirectories(file.getParent)
        Files.writeString(file, content)
        file.toString
      }

      val diagnostics = new ByteArrayOutputStream()
      val exitCode    = compiler.run(null, diagnostics, diagnostics, ("-d" :: outDir.toString :: files)*)
      if (exitCode != 0) throw new IOException(s"Could not compile test jar sources:\n$diagnostics")

      val jarBytes = new ByteArrayOutputStream()
      val jar      = new JarOutputStream(jarBytes)
      try {
        val classFiles = Files.walk(outDir)
        try classFiles.iterator().asScala.filter(Files.isRegularFile(_)).toList.sorted.foreach(addEntry(jar, outDir, _))
        finally classFiles.close()
      } finally jar.close()
      jarBytes.toByteArray
    }
  }

  private def addEntry(jar: JarOutputStream, root: Path, file: Path): Unit = {
    val entryName = root.relativize(file).toString.replace('\\', '/')
    jar.putNextEntry(new JarEntry(entryName))
    jar.write(Files.readAllBytes(file))
    jar.closeEntry()
  }
}
