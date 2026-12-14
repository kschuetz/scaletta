package software.kes.scaletta.testsupport

import org.scalatest.matchers.dsl.MatcherFactory1
import org.scalatest.matchers.{MatchResult, Matcher}
import software.kes.scaletta.internal.reporting.Pos

import scala.reflect.ClassTag

object DiagnosticMatchers extends DiagnosticMatchers {

  private[testsupport] def formatPosList(items: Vector[Pos[_]]): String =
    if (items.isEmpty) {
      "  (none)"
    } else {
      val (_, lines) = items.foldLeft((1, Vector.empty[String])) {
        case ((idx, acc), e) =>
          (idx + 1, acc :+ s"  [$idx] ${e.value} at position (${e.begin.value}, ${e.end.value})")
      }
      lines.mkString("\n")
    }

}

trait DiagnosticMatchers {

  val haveNoErrors: MatcherFactory1[Any, DiagnosticResult] =
    new MatcherFactory1[Any, DiagnosticResult] {
      def matcher[T <: Any](implicit diag: DiagnosticResult[T]): Matcher[T] =
        new Matcher[T] {
          def apply(left: T): MatchResult = {
            val errors = diag.errors(left)
            val hasErrorsFlag = diag.hasErrors(left)
            val matches = errors.isEmpty && !hasErrorsFlag
            val failureMsg = if (errors.nonEmpty) {
              s"Expected no errors, but encountered ${errors.size} error(s):\n${DiagnosticMatchers.formatPosList(errors)}"
            } else {
              s"Expected no errors, but diagnostic container indicated hasErrors == true: $left"
            }
            MatchResult(
              matches,
              failureMsg,
              s"Expected errors, but diagnostic container had no errors: $left"
            )
          }
        }
    }

  val haveNoWarnings: MatcherFactory1[Any, DiagnosticResult] =
    new MatcherFactory1[Any, DiagnosticResult] {
      def matcher[T <: Any](implicit diag: DiagnosticResult[T]): Matcher[T] =
        new Matcher[T] {
          def apply(left: T): MatchResult = {
            val warnings = diag.warnings(left)
            val matches = warnings.isEmpty
            val failureMsg =
              s"Expected no warnings, but encountered ${warnings.size} warning(s):\n${DiagnosticMatchers.formatPosList(warnings)}"
            MatchResult(
              matches,
              failureMsg,
              s"Expected warnings, but diagnostic container had no warnings: $left"
            )
          }
        }
    }

  def haveErrors(expected: Pos[_]*): MatcherFactory1[Any, DiagnosticResult] =
    new MatcherFactory1[Any, DiagnosticResult] {
      def matcher[T <: Any](implicit diag: DiagnosticResult[T]): Matcher[T] =
        new Matcher[T] {
          def apply(left: T): MatchResult = {
            val actual = diag.errors(left)
            val expectedVec = expected.toVector
            val matches = actual == expectedVec
            val failureMsg =
              s"""Diagnostic errors did not match expected.
                 |Expected (${expectedVec.size} error(s)):
                 |${DiagnosticMatchers.formatPosList(expectedVec)}
                 |Actual (${actual.size} error(s)):
                 |${DiagnosticMatchers.formatPosList(actual)}""".stripMargin
            MatchResult(
              matches,
              failureMsg,
              s"Diagnostic errors matched expected:\n${DiagnosticMatchers.formatPosList(actual)}"
            )
          }
        }
    }

  def haveErrorOfType[E: ClassTag]: MatcherFactory1[Any, DiagnosticResult] =
    new MatcherFactory1[Any, DiagnosticResult] {
      def matcher[T <: Any](implicit diag: DiagnosticResult[T]): Matcher[T] =
        new Matcher[T] {
          def apply(left: T): MatchResult = {
            val expectedClass = implicitly[ClassTag[E]].runtimeClass
            val actual = diag.errors(left)
            val found = actual.exists(e => expectedClass.isInstance(e.value))
            val failureMsg = if (actual.isEmpty) {
              s"Expected error of type ${expectedClass.getSimpleName}, but encountered no errors in: $left"
            } else {
              s"Expected error of type ${expectedClass.getSimpleName}, but none matched among ${actual.size} error(s):\n${DiagnosticMatchers.formatPosList(actual)}"
            }
            MatchResult(
              found,
              failureMsg,
              s"Diagnostic container contained error of type ${expectedClass.getSimpleName}"
            )
          }
        }
    }

  def haveErrorCount(expectedCount: Int): MatcherFactory1[Any, DiagnosticResult] =
    new MatcherFactory1[Any, DiagnosticResult] {
      def matcher[T <: Any](implicit diag: DiagnosticResult[T]): Matcher[T] =
        new Matcher[T] {
          def apply(left: T): MatchResult = {
            val actual = diag.errors(left)
            val matches = actual.size == expectedCount
            val failureMsg =
              s"Expected $expectedCount error(s), but encountered ${actual.size} error(s):\n${DiagnosticMatchers.formatPosList(actual)}"
            MatchResult(
              matches,
              failureMsg,
              s"Diagnostic container had $expectedCount error(s)"
            )
          }
        }
    }

}
