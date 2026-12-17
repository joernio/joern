package io.joern.c2cpg.passes

import io.joern.c2cpg.Config
import io.joern.c2cpg.parser.FileDefaults
import io.joern.x2cpg.X2Cpg.newEmptyCpg
import io.joern.x2cpg.report.{Category, ScanReport, Severity}
import io.shiftleft.codepropertygraph.generated.{DiffGraphBuilder, GraphSchema}
import io.shiftleft.semanticcpg.utils.FileUtil
import org.eclipse.cdt.core.dom.ast.gnu.c.GCCLanguage
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

import java.nio.file.Files
import scala.util.Using

class AstCreationPassFailureTests extends AnyWordSpec with Matchers {

  /** Runs the pass on two files with one builder; adding the first file's AST throws `failure`. */
  private def processFiles(failure: Throwable): ScanReport = {
    val dir = Files.createTempDirectory("c2cpgFailure")
    try {
      val failed = Files.writeString(dir.resolve("failed.c"), "int dropped(void) { return 1; }")
      val ok     = Files.writeString(dir.resolve("ok.c"), "int kept(void) { return 2; }")
      val config = Config().withInputPath(dir.toString)
      val report = new ScanReport()
      Using.resource(newEmptyCpg()) { cpg =>
        val pass    = new AstCreationPass(cpg, Nil, FileDefaults.SourceFileExtensions, config, report = report)
        val builder = new DiffGraphBuilder(GraphSchema) {
          private var failNext                               = true
          override def absorb(right: DiffGraphBuilder): Unit = {
            if (failNext) {
              failNext = false
              throw failure
            }
            super.absorb(right)
          }
        }
        val accumulator = pass.createAccumulator()
        List(failed, ok).foreach(file => pass.runOnPart(builder, (file, GCCLanguage.getDefault), accumulator))
      }
      report
    } finally {
      FileUtil.delete(dir, swallowIoExceptions = true)
    }
  }

  private def generated(report: ScanReport): Seq[(String, Boolean)] =
    report.fileEntries.map(entry => (entry.path, entry.cpgGenerated))

  "AstCreationPass.runOnPart" should {
    "report an out-of-memory error while adding a file's AST as an error and continue" in {
      val report   = processFiles(new OutOfMemoryError("test"))
      val problems = report.allProblems
      problems.map(problem => (problem.severity, problem.category, problem.message, problem.file)) shouldBe List(
        (Severity.Error, Category.FileProcessing, "Ran out of memory while processing the file", Some("failed.c"))
      )
      problems.flatMap(_.exception.map(_.className)) shouldBe List(classOf[OutOfMemoryError].getName)
      generated(report) shouldBe List(("failed.c", false), ("ok.c", true))
    }

    "report a stack overflow or an ordinary file error as a warning and continue" in {
      for (failure <- List(new StackOverflowError("test"), new IllegalStateException("test"))) {
        val report   = processFiles(failure)
        val problems = report.allProblems
        problems.map(problem => (problem.severity, problem.category)) shouldBe List(
          (Severity.Warning, Category.FileProcessing)
        )
        problems.flatMap(_.exception.map(_.className)) shouldBe List(failure.getClass.getName)
        generated(report) shouldBe List(("failed.c", false), ("ok.c", true))
      }
    }
  }
}
