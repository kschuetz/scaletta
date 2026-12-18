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
import software.kes.scaletta.internal.runtime.{CoreTypes, UserFunctionSignature, VarSpaceSignature}
import software.kes.scaletta.internal.symbols.SignatureQuery

final class ConsoleOpsSpec extends AnyFunSpec with Matchers {
  private val interpreterFactory = TestInterpreterFactory.create()
  private val scaletta: ScalettaFacade = Scaletta.create().asInstanceOf[ScalettaFacade]
  private val nativeFunctions: NativeFunctionTable = scaletta.universe.methodUniverse.dispatchTable

  describe("ConsoleOps") {
    it("should compile print and println calls successfully") {
      val result = scaletta.compile(
        """{
          |  val _ = print("hello")
          |  val _ = print(41)
          |  val _ = println()
          |  val _ = println("world")
          |  println(43)
          |}""".stripMargin
      )

      result.isSuccess shouldBe true
      result.errors shouldBe empty
    }

    it("should delegate print and println to Environment console") {
      val mockConsole = new MockConsole
      val env = Environment(platformServices = Environment.default.platformServices.copy(console = mockConsole))

      val printMethod = scaletta.universe.resolveBestStaticFunction(
        QualifiedName.Full(Packages.scaletta, Name("print")),
        SignatureQuery.of(CoreTypes.AnyT)
      ).getOrElse(fail("Could not resolve print method")).nativeFunctionId

      val printlnNoArgs = scaletta.universe.resolveBestStaticFunction(
        QualifiedName.Full(Packages.scaletta, Name("println")),
        SignatureQuery.empty
      ).getOrElse(fail("Could not resolve println() method")).nativeFunctionId

      val printlnOneArg = scaletta.universe.resolveBestStaticFunction(
        QualifiedName.Full(Packages.scaletta, Name("println")),
        SignatureQuery.of(CoreTypes.AnyT)
      ).getOrElse(fail("Could not resolve println(x) method")).nativeFunctionId

      runExpression(NativeCall(printMethod, Vector(string("Hello, "))), env)
      runExpression(NativeCall(printMethod, Vector(int(41))), env)
      runExpression(NativeCall(printlnNoArgs, Vector.empty), env)
      runExpression(NativeCall(printlnOneArg, Vector(string("Next line with "))), env)
      runExpression(NativeCall(printlnOneArg, Vector(int(43))), env)

      mockConsole.output shouldBe "Hello, 41\nNext line with \n43\n"
    }
  }

  final class MockConsole extends Console {
    private val buffer = new StringBuilder()

    def output: String = buffer.toString()

    def print(s: Any): Unit = {
      buffer.append(String.valueOf(s))
      ()
    }

    def println(s: Any): Unit = {
      buffer.append(String.valueOf(s)).append("\n")
      ()
    }
  }

  private lazy val compiler: IntermediateExpressionCompiler = scaletta.universe.compiler

  private def runExpression(expr: IntermediateExpression, env: Environment): Any = {
    val program = compiler.compile(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Object, 0), expr)
    val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)
    interpreter.run(env).value[Any]()
  }
}
