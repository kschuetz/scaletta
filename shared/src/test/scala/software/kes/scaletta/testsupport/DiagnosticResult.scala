package software.kes.scaletta.testsupport

import software.kes.scaletta.api.{CompileResult, CompiledExpression, DiagnosticMessage}
import software.kes.scaletta.internal.ast.{Attributed, TypedPhase}
import software.kes.scaletta.internal.parser.{ParseError, ParseResult, ParseWarning}
import software.kes.scaletta.internal.reporting.{CharIndex, Pos}
import software.kes.scaletta.internal.semantics.{SemanticError, TypeCheckingResult}

object DiagnosticResult {
  type Aux[R, E, W, P] = DiagnosticResult[R] {
    type ErrorType = E
    type WarningType = W
    type PayloadType = P
  }

  implicit val typeCheckingResultDiagnosticResult: Aux[
    TypeCheckingResult,
    SemanticError,
    Nothing,
    Attributed[TypedPhase.Expression[Attributed]]
  ] = new DiagnosticResult[TypeCheckingResult] {
    type ErrorType = SemanticError
    type WarningType = Nothing
    type PayloadType = Attributed[TypedPhase.Expression[Attributed]]

    def errors(result: TypeCheckingResult): Vector[Pos[SemanticError]] =
      result.errors

    def warnings(result: TypeCheckingResult): Vector[Pos[Nothing]] =
      Vector.empty

    override def hasErrors(result: TypeCheckingResult): Boolean =
      result.hasErrors

    def payload(result: TypeCheckingResult): Option[Attributed[TypedPhase.Expression[Attributed]]] =
      if (result.hasErrors) None else Some(result.attributed)
  }

  implicit val compileResultDiagnosticResult: Aux[
    CompileResult,
    DiagnosticMessage,
    DiagnosticMessage,
    CompiledExpression
  ] = new DiagnosticResult[CompileResult] {
    type ErrorType = DiagnosticMessage
    type WarningType = DiagnosticMessage
    type PayloadType = CompiledExpression

    def errors(result: CompileResult): Vector[Pos[DiagnosticMessage]] =
      result.errors.foldLeft(Vector.empty[Pos[DiagnosticMessage]]) { (acc, dm) =>
        acc :+ Pos(dm, CharIndex(0), CharIndex(0))
      }

    def warnings(result: CompileResult): Vector[Pos[DiagnosticMessage]] =
      result.warnings.foldLeft(Vector.empty[Pos[DiagnosticMessage]]) { (acc, dm) =>
        acc :+ Pos(dm, CharIndex(0), CharIndex(0))
      }

    override def hasErrors(result: CompileResult): Boolean =
      result.isFailure

    def payload(result: CompileResult): Option[CompiledExpression] =
      result.value.toOption
  }

  implicit def parseResultDiagnosticResult[F[_], A]: Aux[
    ParseResult[F, A],
    ParseError,
    ParseWarning,
    A
  ] = new DiagnosticResult[ParseResult[F, A]] {
    type ErrorType = ParseError
    type WarningType = ParseWarning
    type PayloadType = A

    def errors(result: ParseResult[F, A]): Vector[Pos[ParseError]] =
      result.errors

    def warnings(result: ParseResult[F, A]): Vector[Pos[ParseWarning]] =
      result.warnings

    override def hasErrors(result: ParseResult[F, A]): Boolean =
      result.hasErrors

    def payload(result: ParseResult[F, A]): Option[A] =
      if (result.hasErrors) None else result.value
  }
}

trait DiagnosticResult[R] {
  type ErrorType
  type WarningType
  type PayloadType

  def errors(result: R): Vector[Pos[ErrorType]]

  def warnings(result: R): Vector[Pos[WarningType]]

  def hasErrors(result: R): Boolean =
    errors(result).nonEmpty

  def payload(result: R): Option[PayloadType]
}
