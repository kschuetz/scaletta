package software.kes.scaletta.internal.interpreter

import org.scalatest.funspec.AnyFunSpec
import org.scalatest.matchers.should.Matchers
import software.kes.scaletta.api._
import software.kes.scaletta.common.BasicTypes
import software.kes.scaletta.internal.builtins.NativeFunctionTable
import software.kes.scaletta.internal.interpolators.CustomInterpolatorLookup
import software.kes.scaletta.internal.interpreter.testsupport.TestInterpreterFactory
import software.kes.scaletta.internal.runtime._
import software.kes.scaletta.testsupport.emptyContextReader

final class CallInterpolatorSpec extends AnyFunSpec with Matchers {
  private val interpreterFactory = TestInterpreterFactory.create()
  private val emptyFunctionTable = NativeFunctionTable.builder().result()

  describe("Interpreter CallInterpolator opcode") {
    it("should execute a custom interpolator with 0 splices (1 argument)") {
      val interpolatorId = InterpolatorId(1)
      val interpolator = CustomInterpolator(
        CoreTypes.StringT,
        FunctionImpl.ObjectResult(args => {
          val str = args.read(0).asInstanceOf[String]
          str.toUpperCase
        })
      )

      val lookup = new CustomInterpolatorLookup {
        def getCustomInterpolator(id: InterpolatorId): CustomInterpolator =
          if (id == interpolatorId) interpolator
          else throw new NoSuchElementException(s"Unknown interpolator: $id")
      }

      val builder = ProgramBuilder.create(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Object, 0))
      val assembler = builder.mainAssembler()

      assembler.pushImmediateObject("hello")
      assembler.callInterpolator(interpolatorId, spliceCount = 0)
      assembler.emitReturn()

      val program = builder.build()
      val interpreter = interpreterFactory.create(program, emptyFunctionTable, lookup)
      val result = interpreter.run(emptyContextReader)

      result.value[String]() shouldBe "HELLO"
    }

    it("should execute a custom interpolator with 1 splice (3 arguments)") {
      val interpolatorId = InterpolatorId(2)
      val interpolator = CustomInterpolator(
        CoreTypes.StringT,
        FunctionImpl.ObjectResult(args => {
          val s0 = args.read(0).asInstanceOf[String]
          val expr = args.read(1)
          val s1 = args.read(2).asInstanceOf[String]
          s"$s0<$expr>$s1"
        })
      )

      val lookup = new CustomInterpolatorLookup {
        def getCustomInterpolator(id: InterpolatorId): CustomInterpolator =
          if (id == interpolatorId) interpolator
          else throw new NoSuchElementException(s"Unknown interpolator: $id")
      }

      val builder = ProgramBuilder.create(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Object, 0))
      val assembler = builder.mainAssembler()

      assembler.pushImmediateObject("count = ")
      assembler.pushImmediateObject(Int.box(43))
      assembler.pushImmediateObject(" items")
      assembler.callInterpolator(interpolatorId, spliceCount = 1)
      assembler.emitReturn()

      val program = builder.build()
      val interpreter = interpreterFactory.create(program, emptyFunctionTable, lookup)
      val result = interpreter.run(emptyContextReader)

      result.value[String]() shouldBe "count = <43> items"
    }

    it("should execute a custom interpolator with primitive Int return type") {
      val interpolatorId = InterpolatorId(3)
      val interpolator = CustomInterpolator(
        CoreTypes.IntT,
        FunctionImpl.IntResult(args => {
          val s0 = args.read(0).asInstanceOf[String]
          val v0 = args.readInt(1)
          val s1 = args.read(2).asInstanceOf[String]
          val v1 = args.readInt(3)
          val s2 = args.read(4).asInstanceOf[String]
          s0.length + v0 + s1.length + v1 + s2.length
        })
      )

      val lookup = new CustomInterpolatorLookup {
        def getCustomInterpolator(id: InterpolatorId): CustomInterpolator =
          if (id == interpolatorId) interpolator
          else throw new NoSuchElementException(s"Unknown interpolator: $id")
      }

      val builder = ProgramBuilder.create(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0))
      val assembler = builder.mainAssembler()

      assembler.pushImmediateObject("a") // len 1
      assembler.pushImmediateObject(Int.box(11))
      assembler.pushImmediateObject("bb") // len 2
      assembler.pushImmediateObject(Int.box(31))
      assembler.pushImmediateObject("ccc") // len 3
      assembler.callInterpolator(interpolatorId, spliceCount = 2)
      assembler.emitReturn()

      val program = builder.build()
      val interpreter = interpreterFactory.create(program, emptyFunctionTable, lookup)
      val result = interpreter.run(emptyContextReader)

      result.intValue() shouldBe (1 + 11 + 2 + 31 + 3)
    }

    it("should execute a custom interpolator with runtime context") {
      val ctxId = RuntimeContextId(1)
      val interpolatorId = InterpolatorId(4)
      val interpolator = CustomInterpolator(
        CoreTypes.StringT,
        FunctionImpl.ObjectResultWithContext((env, args) => {
          val prefix = env.runtimeContexts.readRuntimeContext[String](ctxId)
          val s0 = args.read(0).asInstanceOf[String]
          val v0 = args.read(1)
          val s1 = args.read(2).asInstanceOf[String]
          s"$prefix: $s0$v0$s1"
        })
      )

      val lookup = new CustomInterpolatorLookup {
        def getCustomInterpolator(id: InterpolatorId): CustomInterpolator =
          if (id == interpolatorId) interpolator
          else throw new NoSuchElementException(s"Unknown interpolator: $id")
      }

      val builder = ProgramBuilder.create(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Object, 0))
      val assembler = builder.mainAssembler()

      assembler.pushImmediateObject("value=")
      assembler.pushImmediateObject(Int.box(41))
      assembler.pushImmediateObject("!")
      assembler.callInterpolator(interpolatorId, spliceCount = 1)
      assembler.emitReturn()

      val program = builder.build()
      val interpreter = interpreterFactory.create(program, emptyFunctionTable, lookup)
      val contextReader = new RuntimeContextReader {
        def readRuntimeContext[A](id: RuntimeContextId[A]): A =
          if (id == ctxId) "TEST_PREFIX".asInstanceOf[A]
          else throw new NoSuchElementException(s"Context $id not found")
      }
      val result = interpreter.run(Environment(contextReader))

      result.value[String]() shouldBe "TEST_PREFIX: value=41!"
    }

    it("should execute a custom interpolator with higher-order continuation") {
      val interpolatorId = InterpolatorId(5)
      val interpolator = CustomInterpolator(
        CoreTypes.IntT,
        FunctionImpl.HigherOrder(args => {
          val target = args.readObject(1).asInstanceOf[Callback]
          target.setArgument(0, 11)
          NativeStep.Call(target, res => NativeStep.Done(res.asInstanceOf[Int] + 32))
        })
      )

      val lookup = new CustomInterpolatorLookup {
        def getCustomInterpolator(id: InterpolatorId): CustomInterpolator =
          if (id == interpolatorId) interpolator
          else throw new NoSuchElementException(s"Unknown interpolator: $id")
      }

      val builder = ProgramBuilder.create(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0))
      val identityAssembler = builder.addFunction(UserFunctionSignature(VarSpaceSignature.of(FrameSignature.fromBasicTypes(Seq(BasicTypes.Int))), BasicTypes.Int, 1))
      identityAssembler.pushIntFromVar(0)
      identityAssembler.emitReturn()

      val mainAssembler = builder.mainAssembler()
      mainAssembler.pushImmediateObject("fn:")
      mainAssembler.makeClosure(identityAssembler.index, CapturePlan.empty)
      mainAssembler.pushImmediateObject("!")
      mainAssembler.callInterpolator(interpolatorId, spliceCount = 1)
      mainAssembler.emitReturn()

      val program = builder.build()
      val interpreter = interpreterFactory.create(program, emptyFunctionTable, lookup)
      val result = interpreter.run(emptyContextReader)

      result.intValue() shouldBe 43
    }

    it("should correctly disassemble the CallInterpolator opcode") {
      val builder = ProgramBuilder.create(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Object, 0))
      val assembler = builder.mainAssembler()

      assembler.pushImmediateObject("hello ")
      assembler.pushImmediateInt(41)
      assembler.pushImmediateObject(" world")
      assembler.callInterpolator(InterpolatorId(7), spliceCount = 1)
      assembler.emitReturn()

      val program = builder.build()
      val disassembly = Disassembler.disassemble(program.mainFunction)
      disassembly should include("CALL_INTERPOLATOR 7, 1")
    }
  }
}
