package software.kes.scaletta.internal.interpreter

import org.scalatest.funspec.AnyFunSpec
import org.scalatest.matchers.should.Matchers
import software.kes.scaletta.api.{RuntimeFormattingException, Scaletta, ValueFormatterErrorHandler}
import software.kes.scaletta.common.BasicTypes
import software.kes.scaletta.internal.ScalettaFacade
import software.kes.scaletta.internal.format.FormatSpecifier
import software.kes.scaletta.internal.format.FormatSpecifier._
import software.kes.scaletta.internal.interpreter.testsupport.TestInterpreterFactory
import software.kes.scaletta.internal.runtime._
import software.kes.scaletta.testsupport.emptyContextReader

final class FormatSpec extends AnyFunSpec with Matchers {
  private val baseInterpreterFactory = TestInterpreterFactory.create()
  private val scaletta = Scaletta.create().asInstanceOf[ScalettaFacade]
  private val nativeFunctions = scaletta.universe.methodUniverse.dispatchTable

  describe("Interpreter Format opcode") {
    it("should correctly format decimal integers") {
      val spec = DecimalIntegral(alignment = Alignment.ZeroPad(5))
      val result = runFormat(spec, 43)
      result shouldBe "00043"
    }

    it("should correctly format floating point numbers") {
      val spec = FloatingPoint(
        conversion = FloatConversion.DecimalFloat,
        precision = Some(2)
      )
      val result = runFormat(spec, 3.14159)
      result shouldBe "3.14"
    }

    it("should correctly format strings with uppercase conversion") {
      val spec = General(GeneralConversion.StringConversion(isUpperCase = true))
      val result = runFormat(spec, "scaletta")
      result shouldBe "SCALETTA"
    }

    it("should correctly format booleans") {
      val spec = General(GeneralConversion.BooleanConversion(isUpperCase = false))
      val result = runFormat(spec, true)
      result shouldBe "true"
    }

    it("should correctly format null values with general conversion") {
      val spec = General(GeneralConversion.StringConversion(isUpperCase = false))
      val result = runFormat(spec, null)
      result shouldBe "null"
    }

    it("should throw RuntimeFormattingException on incompatible types when using ThrowException handler") {
      val spec = DecimalIntegral()
      an[RuntimeFormattingException] should be thrownBy {
        runFormat(spec, "not a number", ValueFormatterErrorHandler.throwException)
      }
    }

    it("should return empty string on formatting failure when using Ignore handler") {
      val spec = DecimalIntegral()
      val result = runFormat(spec, "not a number", ValueFormatterErrorHandler.ignore)
      result shouldBe ""
    }

    it("should return unformatted toString on formatting failure when using InsertUnformatted handler") {
      val spec = DecimalIntegral()
      val result = runFormat(spec, "not a number", ValueFormatterErrorHandler.insertUnformatted)
      result shouldBe "not a number"
    }

    it("should return custom error string on formatting failure when using InsertCustomString handler") {
      val spec = DecimalIntegral()
      val result = runFormat(spec, "not a number", ValueFormatterErrorHandler.insertCustomString("[FORMAT_ERROR]"))
      result shouldBe "[FORMAT_ERROR]"
    }

    it("should correctly disassemble the Format opcode") {
      val builder = ProgramBuilder.create(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Object, 0))
      val assembler = builder.mainAssembler()
      assembler.format()
      assembler.emitReturn()

      val program = builder.build()
      val disassembly = Disassembler.disassemble(program.mainFunction)
      disassembly should include("FORMAT")
    }
  }

  private def runFormat(formatSpecifier: FormatSpecifier,
                        value: Any,
                        errorHandler: ValueFormatterErrorHandler = ValueFormatterErrorHandler.default): String = {
    val builder = ProgramBuilder.create(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Object, 0))
    val assembler = builder.mainAssembler()

    assembler.pushImmediateObject(formatSpecifier)
    assembler.pushImmediate(value)
    assembler.format()
    assembler.emitReturn()

    val program = builder.build()
    val factory = baseInterpreterFactory.withValueFormatterErrorHandler(errorHandler)
    val interpreter = factory.create(program, nativeFunctions, scaletta.universe)
    val result = interpreter.run(emptyContextReader)

    result.value[String]()
  }

}
