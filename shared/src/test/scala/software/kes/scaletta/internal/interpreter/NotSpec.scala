package software.kes.scaletta.internal.interpreter

import org.scalatest.funspec.AnyFunSpec
import org.scalatest.matchers.should.Matchers
import software.kes.scaletta.api._
import software.kes.scaletta.common.BasicTypes
import software.kes.scaletta.internal.ScalettaFacade
import software.kes.scaletta.internal.interpreter.testsupport.TestInterpreterFactory
import software.kes.scaletta.internal.runtime._
import software.kes.scaletta.testsupport.emptyContextReader

class NotSpec extends AnyFunSpec with Matchers {
  private val interpreterFactory = TestInterpreterFactory.create()
  private val scaletta = Scaletta.create().asInstanceOf[ScalettaFacade]
  private val nativeFunctions = scaletta.universe.methodUniverse.dispatchTable

  private def runProgram(assemble: Assembler => Unit): EvalResult = {
    val builder = ProgramBuilder.create(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Boolean, 0))
    val assembler = builder.mainAssembler()
    assemble(assembler)
    assembler.emitReturn()
    val program = builder.build()
    val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)
    interpreter.run(emptyContextReader)
  }

  describe("Interpreter Not opcode") {
    describe("when popping falsy values") {
      it("should push true for null object") {
        val result = runProgram { asm =>
          asm.pushImmediateObject(null)
          asm.not()
        }
        result.booleanValue() shouldBe true
      }

      it("should push true for false boolean") {
        val result = runProgram { asm =>
          asm.pushImmediateBoolean(false)
          asm.not()
        }
        result.booleanValue() shouldBe true
      }

      it("should push true for 0 int") {
        val result = runProgram { asm =>
          asm.pushImmediateInt(0)
          asm.not()
        }
        result.booleanValue() shouldBe true
      }

      it("should push true for 0L long") {
        val result = runProgram { asm =>
          asm.pushImmediateLong(0L)
          asm.not()
        }
        result.booleanValue() shouldBe true
      }

      it("should push true for 0 short") {
        val result = runProgram { asm =>
          asm.pushImmediateShort(0.toShort)
          asm.not()
        }
        result.booleanValue() shouldBe true
      }

      it("should push true for 0 byte") {
        val result = runProgram { asm =>
          asm.pushImmediateByte(0.toByte)
          asm.not()
        }
        result.booleanValue() shouldBe true
      }

      it("should push true for '\\0' char") {
        val result = runProgram { asm =>
          asm.pushImmediateChar(0.toChar)
          asm.not()
        }
        result.booleanValue() shouldBe true
      }

      it("should push true for 0.0 double") {
        val result = runProgram { asm =>
          asm.pushImmediateDouble(0.0)
          asm.not()
        }
        result.booleanValue() shouldBe true
      }

      it("should push true for 0.0f float") {
        val result = runProgram { asm =>
          asm.pushImmediateFloat(0.0f)
          asm.not()
        }
        result.booleanValue() shouldBe true
      }
    }

    describe("when popping truthy values") {
      it("should push false for non-null object") {
        val result = runProgram { asm =>
          asm.pushImmediateObject("hello")
          asm.not()
        }
        result.booleanValue() shouldBe false
      }

      it("should push false for true boolean") {
        val result = runProgram { asm =>
          asm.pushImmediateBoolean(true)
          asm.not()
        }
        result.booleanValue() shouldBe false
      }

      it("should push false for non-zero int") {
        val result = runProgram { asm =>
          asm.pushImmediateInt(42)
          asm.not()
        }
        result.booleanValue() shouldBe false
      }

      it("should push false for negative int") {
        val result = runProgram { asm =>
          asm.pushImmediateInt(-1)
          asm.not()
        }
        result.booleanValue() shouldBe false
      }

      it("should push false for non-zero long") {
        val result = runProgram { asm =>
          asm.pushImmediateLong(100L)
          asm.not()
        }
        result.booleanValue() shouldBe false
      }

      it("should push false for non-zero short") {
        val result = runProgram { asm =>
          asm.pushImmediateShort(12.toShort)
          asm.not()
        }
        result.booleanValue() shouldBe false
      }

      it("should push false for non-zero byte") {
        val result = runProgram { asm =>
          asm.pushImmediateByte(5.toByte)
          asm.not()
        }
        result.booleanValue() shouldBe false
      }

      it("should push false for non-zero char") {
        val result = runProgram { asm =>
          asm.pushImmediateChar('a')
          asm.not()
        }
        result.booleanValue() shouldBe false
      }

      it("should push false for non-zero double") {
        val result = runProgram { asm =>
          asm.pushImmediateDouble(3.14)
          asm.not()
        }
        result.booleanValue() shouldBe false
      }

      it("should push false for non-zero float") {
        val result = runProgram { asm =>
          asm.pushImmediateFloat(1.5f)
          asm.not()
        }
        result.booleanValue() shouldBe false
      }
    }

    describe("double negation") {
      it("should restore boolean truthiness when applied twice") {
        val resultTrue = runProgram { asm =>
          asm.pushImmediateInt(123)
          asm.not()
          asm.not()
        }
        resultTrue.booleanValue() shouldBe true

        val resultFalse = runProgram { asm =>
          asm.pushImmediateInt(0)
          asm.not()
          asm.not()
        }
        resultFalse.booleanValue() shouldBe false
      }
    }
  }
}
