package software.kes.scaletta.testsupport

import org.scalatest.exceptions.TestFailedException
import org.scalatest.funspec.AnyFunSpec
import org.scalatest.matchers.should.Matchers
import software.kes.scaletta.api._
import software.kes.scaletta.internal.reporting.{CharIndex, Pos}
import software.kes.scaletta.internal.semantics.{SemanticError, SemanticsTestFixture}
import software.kes.scaletta.testsupport.DiagnosticMatchers._
import software.kes.scaletta.testsupport.DiagnosticTestOps._
import software.kes.scaletta.util.NonEmptyVector

class DiagnosticSupportSpec extends AnyFunSpec with Matchers {

  sealed trait TestError

  case class CustomError(message: String, code: Int) extends TestError

  case class OtherError(details: String) extends TestError

  case class MockResult(errors: Vector[Pos[TestError]] = Vector.empty,
                        warnings: Vector[Pos[String]] = Vector.empty,
                        hasErrorsFlag: Option[Boolean] = None,
                        payload: Option[Int] = None)

  implicit val mockResultDiagnostic: DiagnosticResult.Aux[MockResult, TestError, String, Int] =
    new DiagnosticResult[MockResult] {
      type ErrorType = TestError
      type WarningType = String
      type PayloadType = Int

      def errors(result: MockResult): Vector[Pos[TestError]] = result.errors

      def warnings(result: MockResult): Vector[Pos[String]] = result.warnings

      override def hasErrors(result: MockResult): Boolean =
        result.hasErrorsFlag.getOrElse(result.errors.nonEmpty)

      def payload(result: MockResult): Option[Int] = result.payload
    }

  describe("DiagnosticMatchers") {
    it("should match haveNoErrors when no errors are present") {
      val res = MockResult(payload = Some(41))
      res should haveNoErrors
    }

    it("should fail haveNoErrors when errors are present") {
      val res = MockResult(errors = Vector(Pos(CustomError("bad", 41), CharIndex(1), CharIndex(5))))
      val matchResult = haveNoErrors.matcher[MockResult].apply(res)
      matchResult.matches shouldBe false
      matchResult.failureMessage should include("CustomError(bad,41)")
    }

    it("should fail haveNoErrors when error list is empty but hasErrors flag is true") {
      val res = MockResult(hasErrorsFlag = Some(true))
      val matchResult = haveNoErrors.matcher[MockResult].apply(res)
      matchResult.matches shouldBe false
      matchResult.failureMessage should include("hasErrors == true")
    }

    it("should match haveNoWarnings when no warnings are present") {
      val res = MockResult()
      res should haveNoWarnings
    }

    it("should fail haveNoWarnings when warnings are present") {
      val res = MockResult(warnings = Vector(Pos("deprecated syntax", CharIndex(3), CharIndex(7))))
      val matchResult = haveNoWarnings.matcher[MockResult].apply(res)
      matchResult.matches shouldBe false
      matchResult.failureMessage should include("deprecated syntax")
    }

    it("should match haveErrors with exact error list") {
      val err1 = Pos[TestError](CustomError("first", 41), CharIndex(0), CharIndex(2))
      val err2 = Pos[TestError](OtherError("second"), CharIndex(5), CharIndex(11))
      val res = MockResult(errors = Vector(err1, err2))
      res should haveErrors(err1, err2)
    }

    it("should match haveErrorOfType when error of specified type is present") {
      val res = MockResult(errors = Vector(
        Pos(CustomError("type issue", 43), CharIndex(0), CharIndex(4)),
        Pos(OtherError("other issue"), CharIndex(5), CharIndex(9))
      ))
      res should haveErrorOfType[CustomError]
      res should haveErrorOfType[OtherError]
    }

    it("should fail haveErrorOfType when error of specified type is absent") {
      val res = MockResult(errors = Vector(Pos(OtherError("only other"), CharIndex(0), CharIndex(4))))
      val matchResult = haveErrorOfType[CustomError].matcher[MockResult].apply(res)
      matchResult.matches shouldBe false
      matchResult.failureMessage should include("CustomError")
    }

    it("should match haveErrorCount with exact count") {
      val res = MockResult(errors = Vector(
        Pos(CustomError("err1", 41), CharIndex(0), CharIndex(1)),
        Pos(CustomError("err2", 43), CharIndex(2), CharIndex(3))
      ))
      res should haveErrorCount(2)
    }
  }

  describe("DiagnosticTestOps") {
    it("shouldSucceed should return payload on successful result") {
      val res = MockResult(payload = Some(43))
      val payload = res.shouldSucceed
      payload shouldBe 43
    }

    it("shouldSucceed should fail with detailed error message when errors are present") {
      val res = MockResult(errors = Vector(Pos(CustomError("fatal error", 41), CharIndex(2), CharIndex(8))))
      val ex = intercept[TestFailedException] {
        res.shouldSucceed
      }
      ex.getMessage should include("Expected success but encountered 1 error(s)")
      ex.getMessage should include("CustomError(fatal error,41)")
    }

    it("shouldFail should return errors on failed result") {
      val err = Pos[TestError](CustomError("failed", 41), CharIndex(0), CharIndex(5))
      val res = MockResult(errors = Vector(err))
      val errors = res.shouldFail
      errors shouldBe Vector(err)
    }

    it("shouldFail should fail assertion when result has no errors") {
      val res = MockResult(payload = Some(41))
      val ex = intercept[TestFailedException] {
        res.shouldFail
      }
      ex.getMessage should include("Expected failure with errors, but operation succeeded with payload")
    }
  }

  describe("CompileResult DiagnosticResult instance") {
    it("should report success and payload for successful CompileResult") {
      val dummyCompiled = new CompiledExpression {}
      val res = CompileResult(Right(dummyCompiled), Vector.empty, Vector.empty)
      res should haveNoErrors
      res should haveNoWarnings
      res.shouldSucceed shouldBe dummyCompiled
    }

    it("should report errors for failed CompileResult") {
      val msg = DiagnosticMessage("Compilation error", Position.of(1, 1), Position.of(1, 5))
      val res = CompileResult(Left(CompileErrors(NonEmptyVector(msg))), Vector.empty, Vector.empty)
      val errs = res.shouldFail
      errs.size shouldBe 1
      errs.head.value shouldBe msg
    }
  }

  describe("SemanticsTestFixture integration") {
    val fixture = new SemanticsTestFixture {}

    it("should support fluent .shouldSucceed on typeCheck result") {
      val attributed = fixture.typeCheck("41").shouldSucceed
      attributed.properType shouldBe software.kes.scaletta.internal.runtime.CoreTypes.IntT
    }

    it("should support haveNoErrors matcher on typeCheck result") {
      val res = fixture.typeCheck("43")
      res should haveNoErrors
    }

    it("should support haveErrorOfType matcher on typeCheck failure") {
      val res = fixture.typeCheck("41: String")
      res should haveErrorOfType[SemanticError.TypeMismatch]
    }
  }
}
