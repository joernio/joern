package io.joern.c2cpg.parser

import org.eclipse.cdt.core.dom.ast.{IASTCompoundStatement, IASTExpression, IASTStatement}
import org.eclipse.cdt.core.dom.ast.gnu.c.GCCLanguage
import org.eclipse.cdt.core.dom.ast.gnu.cpp.GPPLanguage
import org.eclipse.cdt.core.dom.parser.ISourceCodeParser
import org.eclipse.cdt.core.index.IIndex
import org.eclipse.cdt.core.parser.*
import org.eclipse.cdt.internal.core.dom.parser.{AbstractGNUSourceCodeParser, BacktrackException}
import org.eclipse.cdt.internal.core.dom.parser.c.GNUCSourceParser
import org.eclipse.cdt.internal.core.dom.parser.cpp.GNUCPPSourceParser

/** Adds [[SehTryStatement]] to a CDT parser, whose scanner delivers `__try`, `__except` and `__finally` as identifiers.
  */
private[parser] trait SehParser extends AbstractGNUSourceCodeParser {

  abstract override protected def statement(): IASTStatement = {
    if (isWord(SehStatement.Try) && super.LTcatchEOF(2) == IToken.tLBRACE) sehTryStatement() else super.statement()
  }

  private def isWord(word: String): Boolean = super.LTcatchEOF(1) == IToken.tIDENTIFIER && super.LA(1).getImage == word

  private def sehTryStatement(): IASTStatement = {
    val startOffset = super.consume().getOffset
    val body        = super.compoundStatement()
    val handler     = sehHandler()
    super.setRange(SehTryStatement(body, handler), startOffset, super.calculateEndOffset(handler.getOrElse(body)))
  }

  /** A handler that cannot be parsed is left to the statements that follow, so that the body before it is kept. */
  private def sehHandler(): Option[SehHandler] = {
    Option.when(isWord(SehStatement.Except) || isWord(SehStatement.Finally))(super.mark()).flatMap { start =>
      try {
        val hasFilter   = isWord(SehStatement.Except)
        val startOffset = super.consume().getOffset
        val filter      = Option.when(hasFilter)(sehFilter())
        val body        = sehHandlerBody()
        Option(super.setRange(SehHandler(filter, body), startOffset, super.calculateEndOffset(body)))
      } catch {
        case _: (BacktrackException | EndOfFileException) =>
          if (super.LTcatchEOF(1) != 0) super.backup(start)
          None
      }
    }
  }

  /** A body that is still open at the end of the file is kept as far as it goes. */
  private def sehHandlerBody(): IASTCompoundStatement = {
    try {
      super.compoundStatement()
    } catch {
      case problem: BacktrackException =>
        problem.getNodeBeforeProblem match {
          case unclosedBody: IASTCompoundStatement => unclosedBody
          case _                                   => throw problem
        }
    }
  }

  private def sehFilter(): IASTExpression = {
    super.consume(IToken.tLPAREN)
    val filter = super.condition(true)
    super.consume(IToken.tRPAREN)
    filter
  }
}

private[c2cpg] object CLanguage extends GCCLanguage {
  override protected def createParser(
    scanner: IScanner,
    mode: ParserMode,
    log: IParserLogService,
    index: IIndex,
    options: Int,
    settings: IParserSettings
  ): ISourceCodeParser =
    new GNUCSourceParser(scanner, mode, log, getParserExtensionConfiguration, index) with SehParser
}

private[c2cpg] object CppLanguage extends GPPLanguage {
  override protected def createParser(
    scanner: IScanner,
    mode: ParserMode,
    log: IParserLogService,
    index: IIndex,
    options: Int,
    settings: IParserSettings
  ): ISourceCodeParser =
    new GNUCPPSourceParser(scanner, mode, log, getParserExtensionConfiguration, index) with SehParser
}
