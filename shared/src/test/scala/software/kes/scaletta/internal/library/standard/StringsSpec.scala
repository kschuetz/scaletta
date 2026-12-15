package software.kes.scaletta.internal.library.standard

import org.scalatest.funspec.AnyFunSpec
import org.scalatest.matchers.should.Matchers
import software.kes.scaletta.api._
import software.kes.scaletta.common.BasicTypes
import software.kes.scaletta.internal.ScalettaFacade
import software.kes.scaletta.internal.builtins.NativeFunctionTable
import software.kes.scaletta.internal.intermediate.IntermediateExpression.Value._
import software.kes.scaletta.internal.intermediate.IntermediateExpression._
import software.kes.scaletta.internal.intermediate._
import software.kes.scaletta.internal.interpreter.testsupport.TestInterpreterFactory
import software.kes.scaletta.internal.library.standard.testsupport.StandardLibraryLookup
import software.kes.scaletta.internal.runtime.{UserFunctionSignature, VarSpaceSignature}
import software.kes.scaletta.testsupport.emptyContextReader

final class StringsSpec extends AnyFunSpec with Matchers {
  private val interpreterFactory = TestInterpreterFactory.create()
  private val scaletta: ScalettaFacade = Scaletta.create().asInstanceOf[ScalettaFacade]
  private val stdLib: StandardLibraryLookup = StandardLibraryLookup.create(scaletta.universe)
  private val nativeFunctions: NativeFunctionTable = scaletta.universe.methodUniverse.dispatchTable
  private val compiler: IntermediateExpressionCompiler = scaletta.universe.compiler

  private def runExpression(expr: IntermediateExpression): Any = {
    val program = compiler.compile(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Object, 0), expr)
    val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)
    interpreter.run(emptyContextReader).value[Any]()
  }

  describe("Strings standard library") {

    describe("Basic Inspection & Sizing") {
      it("computes length and size of strings") {
        runExpression(NativeCall(stdLib.strings.length, Vector(string("")))) shouldBe 0
        runExpression(NativeCall(stdLib.strings.size, Vector(string("")))) shouldBe 0

        runExpression(NativeCall(stdLib.strings.length, Vector(string("scaletta")))) shouldBe 8
        runExpression(NativeCall(stdLib.strings.size, Vector(string("scaletta")))) shouldBe 8
      }

      it("checks isEmpty and nonEmpty") {
        runExpression(NativeCall(stdLib.strings.isEmpty, Vector(string("")))) shouldBe true
        runExpression(NativeCall(stdLib.strings.nonEmpty, Vector(string("")))) shouldBe false

        runExpression(NativeCall(stdLib.strings.isEmpty, Vector(string("a")))) shouldBe false
        runExpression(NativeCall(stdLib.strings.nonEmpty, Vector(string("a")))) shouldBe true
      }

      it("accesses characters via apply and charAt") {
        val s = string("scaletta")
        runExpression(NativeCall(stdLib.strings.apply, Vector(s, int(0)))) shouldBe 's'
        runExpression(NativeCall(stdLib.strings.apply, Vector(s, int(1)))) shouldBe 'c'
        runExpression(NativeCall(stdLib.strings.charAt, Vector(s, int(2)))) shouldBe 'a'
        runExpression(NativeCall(stdLib.strings.charAt, Vector(s, int(7)))) shouldBe 'a'
      }
    }

    describe("Concatenation (+)") {
      it("concatenates strings and primitives") {
        val base = string("prefix-")
        runExpression(NativeCall(stdLib.strings.add.string, Vector(base, string("suffix")))) shouldBe "prefix-suffix"
        runExpression(NativeCall(stdLib.strings.add.int, Vector(base, int(43)))) shouldBe "prefix-43"
        runExpression(NativeCall(stdLib.strings.add.long, Vector(base, long(101L)))) shouldBe "prefix-101"
        runExpression(NativeCall(stdLib.strings.add.double, Vector(base, double(3.14)))) shouldBe "prefix-3.14"
        runExpression(NativeCall(stdLib.strings.add.float, Vector(base, float(2.5f)))) shouldBe "prefix-2.5"
        runExpression(NativeCall(stdLib.strings.add.boolean, Vector(base, boolean(true)))) shouldBe "prefix-true"
        runExpression(NativeCall(stdLib.strings.add.char, Vector(base, char('X')))) shouldBe "prefix-X"
        runExpression(NativeCall(stdLib.strings.add.short, Vector(base, short(17.toShort)))) shouldBe "prefix-17"
        runExpression(NativeCall(stdLib.strings.add.byte, Vector(base, byte(7.toByte)))) shouldBe "prefix-7"
        runExpression(NativeCall(stdLib.strings.add.any, Vector(base, object_(Vector(1, 2, 3))))) shouldBe "prefix-Vector(1, 2, 3)"
      }
    }

    describe("Substrings & Slicing") {
      it("extracts substrings using 1-arg and 2-arg overloads") {
        val s = string("hello world")
        runExpression(NativeCall(stdLib.strings.substring, Vector(s, int(6)))) shouldBe "world"
        runExpression(NativeCall(stdLib.strings.substring2, Vector(s, int(0), int(5)))) shouldBe "hello"
        runExpression(NativeCall(stdLib.strings.substring2, Vector(s, int(6), int(11)))) shouldBe "world"
      }

      it("slices strings") {
        val s = string("scaletta")
        runExpression(NativeCall(stdLib.strings.slice, Vector(s, int(1), int(4)))) shouldBe "cal"
        runExpression(NativeCall(stdLib.strings.slice, Vector(s, int(-2), int(3)))) shouldBe "sca"
        runExpression(NativeCall(stdLib.strings.slice, Vector(s, int(4), int(20)))) shouldBe "etta"
      }

      it("takes prefix or suffix with take and takeRight") {
        val s = string("scaletta")
        runExpression(NativeCall(stdLib.strings.take, Vector(s, int(4)))) shouldBe "scal"
        runExpression(NativeCall(stdLib.strings.take, Vector(s, int(0)))) shouldBe ""
        runExpression(NativeCall(stdLib.strings.take, Vector(s, int(20)))) shouldBe "scaletta"

        runExpression(NativeCall(stdLib.strings.takeRight, Vector(s, int(4)))) shouldBe "etta"
        runExpression(NativeCall(stdLib.strings.takeRight, Vector(s, int(0)))) shouldBe ""
        runExpression(NativeCall(stdLib.strings.takeRight, Vector(s, int(20)))) shouldBe "scaletta"
      }

      it("drops prefix or suffix with drop and dropRight") {
        val s = string("scaletta")
        runExpression(NativeCall(stdLib.strings.drop, Vector(s, int(4)))) shouldBe "etta"
        runExpression(NativeCall(stdLib.strings.drop, Vector(s, int(0)))) shouldBe "scaletta"
        runExpression(NativeCall(stdLib.strings.drop, Vector(s, int(20)))) shouldBe ""

        runExpression(NativeCall(stdLib.strings.dropRight, Vector(s, int(4)))) shouldBe "scal"
        runExpression(NativeCall(stdLib.strings.dropRight, Vector(s, int(0)))) shouldBe "scaletta"
        runExpression(NativeCall(stdLib.strings.dropRight, Vector(s, int(20)))) shouldBe ""
      }
    }

    describe("Searching & Predicates") {
      it("checks contains for string and char") {
        val s = string("scaletta")
        runExpression(NativeCall(stdLib.strings.containsString, Vector(s, string("cale")))) shouldBe true
        runExpression(NativeCall(stdLib.strings.containsString, Vector(s, string("java")))) shouldBe false

        runExpression(NativeCall(stdLib.strings.containsChar, Vector(s, char('c')))) shouldBe true
        runExpression(NativeCall(stdLib.strings.containsChar, Vector(s, char('z')))) shouldBe false
      }

      it("checks startsWith with and without offset") {
        val s = string("scaletta")
        runExpression(NativeCall(stdLib.strings.startsWith, Vector(s, string("scala")))) shouldBe false
        runExpression(NativeCall(stdLib.strings.startsWith, Vector(s, string("scal")))) shouldBe true

        runExpression(NativeCall(stdLib.strings.startsWithOffset, Vector(s, string("lett"), int(3)))) shouldBe true
        runExpression(NativeCall(stdLib.strings.startsWithOffset, Vector(s, string("lett"), int(2)))) shouldBe false
      }

      it("checks endsWith") {
        val s = string("scaletta")
        runExpression(NativeCall(stdLib.strings.endsWith, Vector(s, string("etta")))) shouldBe true
        runExpression(NativeCall(stdLib.strings.endsWith, Vector(s, string("scal")))) shouldBe false
      }

      it("finds indexOf for string and char") {
        val s = string("banana")
        runExpression(NativeCall(stdLib.strings.indexOfString, Vector(s, string("an")))) shouldBe 1
        runExpression(NativeCall(stdLib.strings.indexOfStringFrom, Vector(s, string("an"), int(2)))) shouldBe 3
        runExpression(NativeCall(stdLib.strings.indexOfString, Vector(s, string("xyz")))) shouldBe -1

        runExpression(NativeCall(stdLib.strings.indexOfChar, Vector(s, char('a')))) shouldBe 1
        runExpression(NativeCall(stdLib.strings.indexOfCharFrom, Vector(s, char('a'), int(2)))) shouldBe 3
        runExpression(NativeCall(stdLib.strings.indexOfChar, Vector(s, char('z')))) shouldBe -1
      }

      it("finds lastIndexOf for string and char") {
        val s = string("banana")
        runExpression(NativeCall(stdLib.strings.lastIndexOfString, Vector(s, string("an")))) shouldBe 3
        runExpression(NativeCall(stdLib.strings.lastIndexOfStringFrom, Vector(s, string("an"), int(2)))) shouldBe 1
        runExpression(NativeCall(stdLib.strings.lastIndexOfString, Vector(s, string("xyz")))) shouldBe -1

        runExpression(NativeCall(stdLib.strings.lastIndexOfChar, Vector(s, char('a')))) shouldBe 5
        runExpression(NativeCall(stdLib.strings.lastIndexOfCharFrom, Vector(s, char('a'), int(4)))) shouldBe 3
        runExpression(NativeCall(stdLib.strings.lastIndexOfChar, Vector(s, char('z')))) shouldBe -1
      }
    }

    describe("Transformations & Formatting") {
      it("transforms casing with toLowerCase and toUpperCase") {
        val s = string("ScALeTtA")
        runExpression(NativeCall(stdLib.strings.toLowerCase, Vector(s))) shouldBe "scaletta"
        runExpression(NativeCall(stdLib.strings.toUpperCase, Vector(s))) shouldBe "SCALETTA"
      }

      it("trims whitespace") {
        val s = string("  hello world \t\n")
        runExpression(NativeCall(stdLib.strings.trim, Vector(s))) shouldBe "hello world"
      }
    }

    describe("Option-Safe Parsing") {
      it("parses integers with toIntOption") {
        runExpression(NativeCall(stdLib.strings.toIntOption, Vector(string("43")))) shouldBe Some(43)
        runExpression(NativeCall(stdLib.strings.toIntOption, Vector(string("-17")))) shouldBe Some(-17)
        runExpression(NativeCall(stdLib.strings.toIntOption, Vector(string("invalid")))) shouldBe None
      }

      it("parses longs with toLongOption") {
        runExpression(NativeCall(stdLib.strings.toLongOption, Vector(string("1000000000001")))) shouldBe Some(1000000000001L)
        runExpression(NativeCall(stdLib.strings.toLongOption, Vector(string("not_a_long")))) shouldBe None
      }

      it("parses doubles with toDoubleOption") {
        runExpression(NativeCall(stdLib.strings.toDoubleOption, Vector(string("3.14159")))) shouldBe Some(3.14159)
        runExpression(NativeCall(stdLib.strings.toDoubleOption, Vector(string("abc")))) shouldBe None
      }

      it("parses floats with toFloatOption") {
        runExpression(NativeCall(stdLib.strings.toFloatOption, Vector(string("2.5")))) shouldBe Some(2.5f)
        runExpression(NativeCall(stdLib.strings.toFloatOption, Vector(string("abc")))) shouldBe None
      }

      it("parses booleans with toBooleanOption") {
        runExpression(NativeCall(stdLib.strings.toBooleanOption, Vector(string("true")))) shouldBe Some(true)
        runExpression(NativeCall(stdLib.strings.toBooleanOption, Vector(string("false")))) shouldBe Some(false)
        runExpression(NativeCall(stdLib.strings.toBooleanOption, Vector(string("TRUE")))) shouldBe Some(true)
        runExpression(NativeCall(stdLib.strings.toBooleanOption, Vector(string("yes")))) shouldBe None
      }

      it("parses bytes with toByteOption") {
        runExpression(NativeCall(stdLib.strings.toByteOption, Vector(string("127")))) shouldBe Some(127.toByte)
        runExpression(NativeCall(stdLib.strings.toByteOption, Vector(string("256")))) shouldBe None
      }

      it("parses shorts with toShortOption") {
        runExpression(NativeCall(stdLib.strings.toShortOption, Vector(string("32000")))) shouldBe Some(32000.toShort)
        runExpression(NativeCall(stdLib.strings.toShortOption, Vector(string("99999")))) shouldBe None
      }
    }

  }

}
