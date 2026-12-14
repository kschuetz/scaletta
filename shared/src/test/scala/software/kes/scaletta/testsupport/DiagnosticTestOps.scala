package software.kes.scaletta.testsupport

import org.scalactic.source.Position
import org.scalatest.Assertions.fail
import software.kes.scaletta.internal.reporting.Pos

object DiagnosticTestOps extends DiagnosticTestOps

trait DiagnosticTestOps {

  implicit final class DiagnosticResultOps[R](private val result: R) {

    def shouldSucceed(implicit diag: DiagnosticResult[R], pos: Position): diag.PayloadType = {
      val errs = diag.errors(result)
      if (errs.nonEmpty) {
        val formatted = DiagnosticMatchers.formatPosList(errs)
        fail(s"Expected success but encountered ${errs.size} error(s):\n$formatted")
      }
      if (diag.hasErrors(result)) {
        fail(s"Diagnostic container indicated hasErrors == true despite empty error list: $result")
      }
      diag.payload(result) match {
        case Some(p) => p
        case None => fail(s"Diagnostic container had no errors but produced no payload: $result")
      }
    }

    def shouldFail(implicit diag: DiagnosticResult[R], pos: Position): Vector[Pos[diag.ErrorType]] = {
      val errs = diag.errors(result)
      if (errs.isEmpty) {
        val payloadStr = diag.payload(result).fold("None")(_.toString)
        fail(s"Expected failure with errors, but operation succeeded with payload: $payloadStr")
      }
      if (!diag.hasErrors(result)) {
        fail(s"Diagnostic container contained errors but hasErrors was false: $result")
      }
      errs
    }

  }

}
