package software.kes.scaletta.internal.intermediate

import org.scalatest.funspec.AnyFunSpec
import org.scalatest.matchers.should.Matchers
import software.kes.scaletta.api._
import software.kes.scaletta.common.BasicTypes
import software.kes.scaletta.internal.ScalettaFacade
import software.kes.scaletta.internal.interpreter.testsupport.TestInterpreterFactory
import software.kes.scaletta.internal.library.standard.testsupport.StandardLibraryLookup
import software.kes.scaletta.internal.runtime.{CoreTypes, FrameSignature, UserFunctionSignature, VarSpaceSignature}
import software.kes.scaletta.util.VectorTwoPlus

import scala.collection.mutable

class IntermediateExpressionCompilerSpec extends AnyFunSpec with Matchers {
  private val interpreterFactory = TestInterpreterFactory.create()
  private val scaletta = Scaletta.create().asInstanceOf[ScalettaFacade]
  private val stdLib = StandardLibraryLookup.create(scaletta.universe)
  private val nativeFunctions = scaletta.universe.methodUniverse.dispatchTable
  private val compiler = scaletta.universe.compiler
  private val typeResolver = scaletta.universe.typeResolver

  import IntermediateExpression.Value._
  import IntermediateExpression._

  describe("IntermediateExpressionCompiler") {
    it("should compile literals") {
      val expr = int(41)
      val program = compiler.compile(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0), expr)
      val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)
      interpreter.run(Environment.default).intValue() shouldBe 41
    }

    it("should compile UnitValue") {
      val expr = unit()
      val program = compiler.compile(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Object, 0), expr)
      val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)
      interpreter.run(Environment.default).value[Unit]() shouldBe()
    }

    it("should compile native calls") {
      val expr = NativeCall(stdLib.arithmetic.int.add.int, Vector(int(10), int(31)))
      val program = compiler.compile(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0), expr)
      val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)
      interpreter.run(Environment.default).intValue() shouldBe 41
    }

    it("should handle lexical references (parameters)") {
      val frame = FrameSignature.fromSeq(Seq(CoreTypes.IntT))
      val signature = VarSpaceSignature.of(frame)
      val expr = Reference(0, 0) // scope 0, slot 0 (param)
      val program = compiler.compile(UserFunctionSignature(signature, BasicTypes.Int, 1), expr)
      val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)

      val result = interpreter.run(Environment.default, vs => vs.unsafeWriteInt(0, 43))
      result.intValue() shouldBe 43
    }

    it("should handle WithBindings (val)") {
      val expr = WithBindings(
        Vector(Binding.Val(int(41))),
        Reference(0, 0)
      )
      // Main signature must have space for the local variable
      val signature = VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.IntT)))
      val program = compiler.compile(UserFunctionSignature(signature, BasicTypes.Int, 0), expr)
      val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)
      interpreter.run(Environment.default).intValue() shouldBe 41
    }

    it("should handle nested WithBindings and scoping") {
      // { val x = 10; { val y = 31; x + y } }
      val expr = WithBindings(
        Vector(Binding.Val(int(10))),
        WithBindings(
          Vector(Binding.Val(int(31))),
          NativeCall(stdLib.arithmetic.int.add.int, Vector(Reference(1, 0), Reference(0, 0)))
        )
      )
      // Space for 2 ints (x and y)
      val signature = VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.IntT, CoreTypes.IntT)))
      val program = compiler.compile(UserFunctionSignature(signature, BasicTypes.Int, 0), expr)
      val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)
      interpreter.run(Environment.default).intValue() shouldBe 41
    }

    it("should handle local functions (recursion)") {
      // def factorial(n: Int): Int = if (n <= 1) 1 else n * factorial(n - 1)
      val fSignature = UserFunctionSignature(
        VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.IntT))), // param n
        BasicTypes.Int,
        1
      )

      val factorialBody = Conditional(
        NativeCall(stdLib.comparison.int.le.int, Vector(Reference(0, 0), int(1))),
        int(1),
        NativeCall(stdLib.arithmetic.int.multiply.int, Vector(
          Reference(0, 0),
          LocalCall(1, 0, Vector(NativeCall(stdLib.arithmetic.int.subtract.int, Vector(Reference(0, 0), int(1)))))
        ))
      )

      val expr = WithBindings(
        Vector(Binding.Def(fSignature, factorialBody)),
        LocalCall(0, 0, Vector(int(5)))
      )

      val program = compiler.compile(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0), expr)
      val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)
      interpreter.run(Environment.default).intValue() shouldBe 120
    }

    it("should handle closures (lambdas and ClosureCall)") {
      // val f = (x: Int) => x + 1; f(40)
      val lambdaSignature = UserFunctionSignature(
        VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.IntT))), // param x
        BasicTypes.Int,
        1
      )
      val lambdaBody = NativeCall(stdLib.arithmetic.int.add.int, Vector(Reference(0, 0), int(1)))
      val lambdaExpr = Lambda(lambdaSignature, Vector.empty, lambdaBody)

      val expr = WithBindings(
        Vector(Binding.Val(lambdaExpr)),
        ClosureCall(Reference(0, 0), Vector(int(40)), BasicTypes.Int)
      )

      val signature = VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.AnyRefT)))
      val program = compiler.compile(UserFunctionSignature(signature, BasicTypes.Int, 0), expr)
      val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)
      interpreter.run(Environment.default).intValue() shouldBe 41
    }

    it("should handle closures with captures") {
      // val a = 11; val f = (x: Int) => x + a; f(32)
      val aValue = int(11)
      val lambdaSignature = UserFunctionSignature(
        VarSpaceSignature.of(FrameSignature.fromSeq(Seq(
          CoreTypes.IntT, // param x
          CoreTypes.IntT // capture a
        ))),
        BasicTypes.Int,
        1 // 1 param
      )
      // Reference(0, 0) is x, Reference(0, 1) is a (capture)
      val lambdaBody = NativeCall(stdLib.arithmetic.int.add.int, Vector(Reference(0, 0), Reference(0, 1)))
      // In the context of lambdaExpr definition, a is at (0, 0)
      val lambdaExpr = Lambda(lambdaSignature, Vector(Reference(0, 0)), lambdaBody)

      val expr = WithBindings(
        Vector(Binding.Val(aValue)), // a = 11 (at slot 0 in outer scope)
        ClosureCall(lambdaExpr, Vector(int(32)), BasicTypes.Int)
      )

      val signature = VarSpaceSignature.of(
        FrameSignature.fromSeq(Seq(CoreTypes.IntT)) // a
      )
      val program = compiler.compile(UserFunctionSignature(signature, BasicTypes.Int, 0), expr)
      val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)
      interpreter.run(Environment.default).intValue() shouldBe 43
    }

    it("should handle short-circuiting And") {
      // false && { sideEffect(); true }
      var failingNative: NativeFunctionId = NativeFunctionId(-1)
      val module = ScalettaModule { setup =>
        failingNative = setup.methodRegistry.addMethod(
          MethodName(ReceiverType.Static(PackagePath.root), Name("failAnd")),
          Vector.empty,
          CoreTypes.BooleanT,
          FunctionImpl.booleanResult(_ => throw new RuntimeException("Should not be called"))
        )
      }
      val customScaletta = Scaletta.create(Scaletta.addModule(module)).asInstanceOf[ScalettaFacade]
      val customNativeFunctions = customScaletta.universe.methodUniverse.dispatchTable
      val customStdLib = StandardLibraryLookup.create(customScaletta.universe)

      val expr = NativeCall(customStdLib.logical.and, Vector(boolean(false), NativeCall(failingNative, Vector.empty)))
      val program = customScaletta.universe.compiler.compile(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Boolean, 0), expr)
      val interpreter = interpreterFactory.create(program, customNativeFunctions, customScaletta.universe)
      interpreter.run(Environment.default).booleanValue() shouldBe false
    }

    it("should handle short-circuiting Or") {
      // true || { sideEffect(); false }
      var failingNative: NativeFunctionId = NativeFunctionId(-1)
      val module = ScalettaModule { setup =>
        failingNative = setup.methodRegistry.addMethod(
          MethodName(ReceiverType.Static(PackagePath.root), Name("failOr")),
          Vector.empty,
          CoreTypes.BooleanT,
          FunctionImpl.booleanResult(_ => throw new RuntimeException("Should not be called"))
        )
      }
      val customScaletta = Scaletta.create(Scaletta.addModule(module)).asInstanceOf[ScalettaFacade]
      val customNativeFunctions = customScaletta.universe.methodUniverse.dispatchTable
      val customStdLib = StandardLibraryLookup.create(customScaletta.universe)

      val expr = NativeCall(customStdLib.logical.or, Vector(boolean(true), NativeCall(failingNative, Vector.empty)))
      val program = customScaletta.universe.compiler.compile(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Boolean, 0), expr)
      val interpreter = interpreterFactory.create(program, customNativeFunctions, customScaletta.universe)
      interpreter.run(Environment.default).booleanValue() shouldBe true
    }

    it("should handle Not") {
      val exprTrue = NativeCall(stdLib.logical.not, Vector(boolean(true)))
      val progTrue = compiler.compile(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Boolean, 0), exprTrue)
      interpreterFactory.create(progTrue, nativeFunctions, scaletta.universe).run(Environment.default).booleanValue() shouldBe false

      val exprFalse = NativeCall(stdLib.logical.not, Vector(boolean(false)))
      val progFalse = compiler.compile(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Boolean, 0), exprFalse)
      interpreterFactory.create(progFalse, nativeFunctions, scaletta.universe).run(Environment.default).booleanValue() shouldBe true

      val exprDoubleNeg = NativeCall(stdLib.logical.not, Vector(NativeCall(stdLib.logical.not, Vector(boolean(true)))))
      val progDoubleNeg = compiler.compile(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Boolean, 0), exprDoubleNeg)
      interpreterFactory.create(progDoubleNeg, nativeFunctions, scaletta.universe).run(Environment.default).booleanValue() shouldBe true

      val exprZero = NativeCall(stdLib.logical.not, Vector(int(0)))
      val progZero = compiler.compile(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Boolean, 0), exprZero)
      interpreterFactory.create(progZero, nativeFunctions, scaletta.universe).run(Environment.default).booleanValue() shouldBe true

      val exprNonZero = NativeCall(stdLib.logical.not, Vector(int(41)))
      val progNonZero = compiler.compile(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Boolean, 0), exprNonZero)
      interpreterFactory.create(progNonZero, nativeFunctions, scaletta.universe).run(Environment.default).booleanValue() shouldBe false

      val exprNull = NativeCall(stdLib.logical.not, Vector(null_()))
      val progNull = compiler.compile(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Boolean, 0), exprNull)
      interpreterFactory.create(progNull, nativeFunctions, scaletta.universe).run(Environment.default).booleanValue() shouldBe true

      val exprStr = NativeCall(stdLib.logical.not, Vector(string("scaletta")))
      val progStr = compiler.compile(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Boolean, 0), exprStr)
      interpreterFactory.create(progStr, nativeFunctions, scaletta.universe).run(Environment.default).booleanValue() shouldBe false

      val exprWithVar = WithBindings(
        Vector(Binding.Val(boolean(false))),
        NativeCall(stdLib.logical.not, Vector(Reference(0, 0)))
      )
      val sigWithVar = VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.BooleanT)))
      val progWithVar = compiler.compile(UserFunctionSignature(sigWithVar, BasicTypes.Boolean, 0), exprWithVar)
      interpreterFactory.create(progWithVar, nativeFunctions, scaletta.universe).run(Environment.default).booleanValue() shouldBe true
    }

    it("should handle standard non-intrinsic native boolean calls") {
      var callCount = 0
      var customBoolId: NativeFunctionId = NativeFunctionId(-1)
      val module = ScalettaModule { setup =>
        customBoolId = setup.methodRegistry.addMethod(
          MethodName(ReceiverType.Static(PackagePath.root), Name("isEven")),
          Vector(FormalParameter.int(Name("n"))),
          CoreTypes.BooleanT,
          FunctionImpl.booleanResult { args =>
            callCount += 1
            args.readInt(0) % 2 == 0
          }
        )
      }
      val customScaletta = Scaletta.create(Scaletta.addModule(module)).asInstanceOf[ScalettaFacade]
      val customNativeFunctions = customScaletta.universe.methodUniverse.dispatchTable

      val expr = NativeCall(customBoolId, Vector(int(10)))
      val program = customScaletta.universe.compiler.compile(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Boolean, 0), expr)
      val interpreter = interpreterFactory.create(program, customNativeFunctions, customScaletta.universe)

      interpreter.run(Environment.default).booleanValue() shouldBe true
      callCount shouldBe 1
    }

    it("should handle StringConcat") {
      val expr = StringConcat(Vector(string("Hello, "), string("World!")))
      val program = compiler.compile(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Object, 0), expr)
      val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)
      interpreter.run(Environment.default).value[String]() shouldBe "Hello, World!"
    }

    it("should handle Convert") {
      val expr = Convert(int(41), BasicTypes.Long)
      val program = compiler.compile(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Long, 0), expr)
      val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)
      interpreter.run(Environment.default).longValue() shouldBe 41L

      val expr2 = Convert(long(43L), BasicTypes.Int)
      val program2 = compiler.compile(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0), expr2)
      val interpreter2 = interpreterFactory.create(program2, nativeFunctions, scaletta.universe)
      interpreter2.run(Environment.default).intValue() shouldBe 43
    }

    it("should handle LazyVal") {
      val expr = WithBindings(
        Vector(Binding.LazyVal(int(41))),
        NativeCall(stdLib.arithmetic.int.add.int, Vector(Reference(0, 0), int(1)))
      )
      // Slot for LazyVal must be ObjectT
      val signature = VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.AnyRefT)))
      val program = compiler.compile(UserFunctionSignature(signature, BasicTypes.Int, 0), expr)
      val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)

      interpreter.run(Environment.default).intValue() shouldBe 42
    }

    it("should handle LazyVal and evaluate it only once") {
      var callCount = 0
      var incrementId: NativeFunctionId = NativeFunctionId(-1)

      val module = ScalettaModule { setup =>
        incrementId = setup.methodRegistry.addMethod(
          MethodName(ReceiverType.Static(PackagePath.root), Name("increment")),
          Vector.empty,
          CoreTypes.IntT,
          FunctionImpl.intResult { _ =>
            callCount += 1
            callCount
          }
        )
      }
      val customScaletta = Scaletta.create(Scaletta.addModule(module)).asInstanceOf[ScalettaFacade]
      val customNativeFunctions = customScaletta.universe.methodUniverse.dispatchTable

      val expr = WithBindings(
        Vector(Binding.LazyVal(NativeCall(incrementId, Vector.empty))),
        NativeCall(stdLib.arithmetic.int.add.int, Vector(Reference(0, 0), Reference(0, 0)))
      )

      val signature = VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.AnyRefT)))
      val program = customScaletta.universe.compiler.compile(UserFunctionSignature(signature, BasicTypes.Int, 0), expr)
      val interpreter = interpreterFactory.create(program, customNativeFunctions, customScaletta.universe)

      // (callCount=1) + (cached callCount=1) = 2
      interpreter.run(Environment.default).intValue() shouldBe 2
      callCount shouldBe 1
    }

    it("should handle LazyVal referencing outer variables") {
      val expr = WithBindings(
        Vector(Binding.Val(int(10))),
        WithBindings(
          Vector(Binding.LazyVal(NativeCall(stdLib.arithmetic.int.add.int, Vector(Reference(2, 0), int(31))))),
          Reference(0, 0)
        )
      )
      val signature = VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.IntT, CoreTypes.AnyRefT)))
      val program = compiler.compile(UserFunctionSignature(signature, BasicTypes.Int, 0), expr)
      val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)
      interpreter.run(Environment.default).intValue() shouldBe 41
    }

    it("should detect circular dependencies in LazyVal") {
      val expr = WithBindings(
        Vector(Binding.LazyVal(Reference(1, 0))),
        Reference(0, 0)
      )
      val signature = VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.AnyRefT)))
      val program = compiler.compile(UserFunctionSignature(signature, BasicTypes.Int, 0), expr)
      val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)

      val exception = the[RuntimeException] thrownBy {
        interpreter.run(Environment.default)
      }
      exception.getMessage should include("Circular dependency")
    }

    it("should resolve type of Lambda") {
      val sig = UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0)
      val expr = Lambda(sig, Vector.empty, int(41))
      typeResolver.resolveType(expr, CompileEnv.empty, sig) shouldBe BasicTypes.Object
    }

    it("should compile Lambda without captures") {
      val lambdaSig = UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0)
      val expr = Lambda(lambdaSig, Vector.empty, int(41))
      val mainSig = UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Object, 0)
      val program = compiler.compile(mainSig, expr)

      val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)
      val result = interpreter.run(Environment.default)
      result.value[AnyRef]() shouldNot be(null)
    }

    it("should compile Lambda with captures") {
      val outerSig = VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.IntT)))
      val lambdaSig = UserFunctionSignature(
        VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.IntT))),
        BasicTypes.Int,
        0
      )

      val expr = WithBindings(
        Vector(Binding.Val(int(10))),
        Lambda(lambdaSig, Vector(Reference(0, 0)), Reference(0, 0))
      )

      val program = compiler.compile(UserFunctionSignature(outerSig, BasicTypes.Object, 0), expr)
      val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)
      val result = interpreter.run(Environment.default)
      result.value[AnyRef]() shouldNot be(null)
    }

    it("should compile Lambda capturing a LazyVal") {
      val outerSig = VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.AnyRefT)))
      val lambdaSig = UserFunctionSignature(
        VarSpaceSignature.of(
          FrameSignature.fromSeq(Seq(CoreTypes.IntT)),
          FrameSignature.fromSeq(Seq(CoreTypes.AnyRefT))
        ),
        BasicTypes.Int,
        1
      )

      val expr = WithBindings(
        Vector(Binding.LazyVal(int(41))),
        Lambda(lambdaSig, Vector(Reference(0, 0)), Reference(0, 1))
      )

      val program = compiler.compile(UserFunctionSignature(outerSig, BasicTypes.Object, 0), expr)
      val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)
      val closure = interpreter.run(Environment.default).value[AnyRef]()
      closure shouldNot be(null)
    }

    it("should compile Lambda capturing a mix of Vals and LazyVals") {
      val outerSig = VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.IntT, CoreTypes.AnyRefT)))
      val lambdaSig = UserFunctionSignature(
        VarSpaceSignature.of(
          FrameSignature.empty,
          FrameSignature.fromSeq(Seq(CoreTypes.IntT, CoreTypes.AnyRefT))
        ),
        BasicTypes.Int,
        0
      )

      val expr = WithBindings(
        Vector(Binding.Val(int(10)), Binding.LazyVal(int(31))),
        Lambda(lambdaSig, Vector(Reference(0, 0), Reference(0, 1)),
          NativeCall(stdLib.arithmetic.int.add.int, Vector(Reference(0, 0), Reference(0, 1)))
        )
      )

      val program = compiler.compile(UserFunctionSignature(outerSig, BasicTypes.Object, 0), expr)
      val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)
      val closure = interpreter.run(Environment.default).value[AnyRef]()
      closure shouldNot be(null)
    }

    it("should handle FunctionValue (def as a value)") {
      val fSignature = UserFunctionSignature(
        VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.IntT))), // param x
        BasicTypes.Int,
        1
      )
      val fBody = NativeCall(stdLib.arithmetic.int.add.int, Vector(Reference(0, 0), int(1)))

      val expr = WithBindings(
        Vector(Binding.Def(fSignature, fBody)),
        ClosureCall(FunctionValue(0, 0, fSignature, Vector.empty), Vector(int(40)), BasicTypes.Int)
      )

      val program = compiler.compile(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0), expr)
      val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)
      interpreter.run(Environment.default).intValue() shouldBe 41
    }

    it("should handle FunctionValue with captures") {
      val fSignature = UserFunctionSignature(
        VarSpaceSignature.of(FrameSignature.fromSeq(Seq(
          CoreTypes.IntT, // param x
          CoreTypes.IntT // capture a
        ))),
        BasicTypes.Int,
        1
      )
      // Reference(0, 0) is x, Reference(0, 1) is a (capture)
      val fBody = NativeCall(stdLib.arithmetic.int.add.int, Vector(Reference(0, 0), Reference(0, 1)))

      val expr = WithBindings(
        Vector(Binding.Val(int(10))), // a = 10
        WithBindings(
          Vector(Binding.Def(fSignature, fBody)),
          ClosureCall(FunctionValue(0, 0, fSignature, Vector(Reference(1, 0))), Vector(int(32)), BasicTypes.Int)
        )
      )

      val signature = VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.IntT)))
      val program = compiler.compile(UserFunctionSignature(signature, BasicTypes.Int, 0), expr)
      val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)
      interpreter.run(Environment.default).intValue() shouldBe 42
    }

    it("should handle Tuple") {
      val expr = Tuple(VectorTwoPlus(int(11), string("hello"), boolean(true)))
      val program = compiler.compile(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Object, 0), expr)
      val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)
      val result = interpreter.run(Environment.default).value[Product]()
      result shouldBe(11, "hello", true)
    }

    it("should handle Format") {
      val spec = software.kes.scaletta.internal.format.FormatSpecifier.DecimalIntegral(
        alignment = software.kes.scaletta.internal.format.FormatSpecifier.Alignment.ZeroPad(5)
      )
      val expr = Format(int(43), spec)
      val program = compiler.compile(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Object, 0), expr)
      val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)
      val result = interpreter.run(Environment.default).value[String]()
      result shouldBe "00043"
    }

    it("should handle Format with local function captures") {
      val spec = software.kes.scaletta.internal.format.FormatSpecifier.DecimalIntegral(
        alignment = software.kes.scaletta.internal.format.FormatSpecifier.Alignment.ZeroPad(4)
      )
      val fSignature = UserFunctionSignature(
        VarSpaceSignature.of(FrameSignature.fromSeq(Seq(
          CoreTypes.IntT // capture a
        ))),
        BasicTypes.Object,
        0
      )
      val fBody = Format(Reference(0, 0), spec)

      val expr = WithBindings(
        Vector(Binding.Val(int(47))),
        WithBindings(
          Vector(Binding.Def(fSignature, fBody)),
          ClosureCall(FunctionValue(0, 0, fSignature, Vector(Reference(1, 0))), Vector.empty, BasicTypes.Object)
        )
      )

      val signature = VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.IntT)))
      val program = compiler.compile(UserFunctionSignature(signature, BasicTypes.Object, 0), expr)
      val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)
      val result = interpreter.run(Environment.default).value[String]()
      result shouldBe "0047"
    }

    describe("CustomInterpolate") {
      val interp0 = CustomInterpolator(
        CoreTypes.StringT,
        FunctionImpl.objectResult { args =>
          val leading = args.read(0).asInstanceOf[String]
          s"interp0:$leading"
        }
      )

      val interp1Int = CustomInterpolator(
        CoreTypes.IntT,
        FunctionImpl.intResult { args =>
          val leading = args.read(0).asInstanceOf[String]
          val splice1 = args.read(1).asInstanceOf[Int]
          val trailing1 = args.read(2).asInstanceOf[String]
          leading.length + splice1 + trailing1.length
        }
      )

      val interpMulti = CustomInterpolator(
        CoreTypes.StringT,
        FunctionImpl.objectResult { args =>
          val leading = args.read(0).asInstanceOf[String]
          val splice1 = args.read(1).asInstanceOf[Int]
          val trailing1 = args.read(2).asInstanceOf[String]
          val splice2 = args.read(3).asInstanceOf[Boolean]
          val trailing2 = args.read(4).asInstanceOf[String]
          s"$leading($splice1)$trailing1($splice2)$trailing2"
        }
      )

      val customModule: ScalettaModule[Unit] =
        ScalettaModule.interpolatorsOnly { registry =>
          registry.registerInterpolator(Name("interp0"), interp0)
          registry.registerInterpolator(Name("interp1Int"), interp1Int)
          registry.registerInterpolator(Name("interpMulti"), interpMulti)
        }

      val customScaletta = Scaletta.builder
        .addModule(customModule)
        .build
        .asInstanceOf[ScalettaFacade]

      val customUniverse = customScaletta.universe
      val customCompiler = customUniverse.compiler
      val customNativeFunctions = customUniverse.methodUniverse.dispatchTable
      val idInterp0 = customUniverse.getInterpolatorByName(Name("interp0")).get
      val idInterp1Int = customUniverse.getInterpolatorByName(Name("interp1Int")).get
      val idInterpMulti = customUniverse.getInterpolatorByName(Name("interpMulti")).get

      it("should compile custom interpolator with 0 splices") {
        val expr = CustomInterpolate(idInterp0, "hello", Vector.empty)
        val program = customCompiler.compile(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Object, 0), expr)
        val interpreter = interpreterFactory.create(program, customNativeFunctions, customUniverse)
        val result = interpreter.run(Environment.default).value[String]()
        result shouldBe "interp0:hello"
      }

      it("should compile custom interpolator with 1 splice and primitive boxing") {
        val expr = CustomInterpolate(
          idInterp1Int,
          "abc",
          Vector(InterpolatorSegment(int(43), "de"))
        )
        val program = customCompiler.compile(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0), expr)
        val interpreter = interpreterFactory.create(program, customNativeFunctions, customUniverse)
        val result = interpreter.run(Environment.default).intValue()
        result shouldBe 48
      }

      it("should compile custom interpolator with multiple splices and mixed types") {
        val expr = CustomInterpolate(
          idInterpMulti,
          "pre-",
          Vector(
            InterpolatorSegment(int(17), "-mid-"),
            InterpolatorSegment(boolean(true), "-post")
          )
        )
        val program = customCompiler.compile(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Object, 0), expr)
        val interpreter = interpreterFactory.create(program, customNativeFunctions, customUniverse)
        val result = interpreter.run(Environment.default).value[String]()
        result shouldBe "pre-(17)-mid-(true)-post"
      }

      it("should compile custom interpolator inside local functions with captures") {
        val fSignature = UserFunctionSignature(
          VarSpaceSignature.of(FrameSignature.fromSeq(Seq(
            CoreTypes.IntT
          ))),
          BasicTypes.Int,
          0
        )
        val fBody = CustomInterpolate(
          idInterp1Int,
          "a",
          Vector(InterpolatorSegment(Reference(0, 0), "b"))
        )

        val expr = WithBindings(
          Vector(Binding.Val(int(31))),
          WithBindings(
            Vector(Binding.Def(fSignature, fBody)),
            ClosureCall(FunctionValue(0, 0, fSignature, Vector(Reference(1, 0))), Vector.empty, BasicTypes.Int)
          )
        )

        val signature = VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.IntT)))
        val program = customCompiler.compile(UserFunctionSignature(signature, BasicTypes.Int, 0), expr)
        val interpreter = interpreterFactory.create(program, customNativeFunctions, customUniverse)
        val result = interpreter.run(Environment.default).intValue()
        result shouldBe 33
      }
    }

    it("should compile and evaluate a 0-capture Thunk via ForceThunk") {
      val thunkSig = UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0)
      val thunkExpr = Thunk(thunkSig, Vector.empty, int(43))
      val expr = ForceThunk(thunkExpr, BasicTypes.Int)

      val program = compiler.compile(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0), expr)
      val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)
      interpreter.run(Environment.default).intValue() shouldBe 43
    }

    it("should compile a Thunk capturing lexical variables and evaluate via ForceThunk") {
      val thunkFrame = FrameSignature.fromSeq(Seq(CoreTypes.IntT))
      val thunkSig = UserFunctionSignature(VarSpaceSignature.of(thunkFrame), BasicTypes.Int, 0)

      // { val a = 41; val t = thunk { a + 2 }; force(t) }
      val thunkBody = NativeCall(stdLib.arithmetic.int.add.int, Vector(Reference(0, 0), int(2)))
      val thunkExpr = Thunk(thunkSig, Vector(Reference(0, 0)), thunkBody)

      val expr = WithBindings(
        Vector(
          Binding.Val(int(41)),
          Binding.Val(thunkExpr)
        ),
        ForceThunk(Reference(0, 1), BasicTypes.Int)
      )

      val mainSig = VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.IntT, CoreTypes.AnyRefT)))
      val program = compiler.compile(UserFunctionSignature(mainSig, BasicTypes.Int, 0), expr)
      val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)
      interpreter.run(Environment.default).intValue() shouldBe 43
    }

    it("should compile ForceThunk in tail position using tailCallThunk") {
      val targetSig = UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0)
      val targetThunk = Thunk(targetSig, Vector.empty, int(47))

      val trampSig = UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0)
      val trampBody = ForceThunk(targetThunk, BasicTypes.Int)
      val trampThunk = Thunk(trampSig, Vector.empty, trampBody)

      val expr = ForceThunk(trampThunk, BasicTypes.Int)

      val program = compiler.compile(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0), expr)
      val interpreter = interpreterFactory.create(program, nativeFunctions, scaletta.universe)
      interpreter.run(Environment.default).intValue() shouldBe 47
    }

    describe("unbound expressions in blocks") {
      it("should execute a single unbound Unit expression and pop its result") {
        var sideEffectRun = false
        var logId: NativeFunctionId = NativeFunctionId(-1)
        val module = ScalettaModule { setup =>
          logId = setup.methodRegistry.addMethod(
            MethodName(ReceiverType.Static(PackagePath.root), Name("logUnit")),
            Vector.empty,
            CoreTypes.UnitT,
            FunctionImpl.objectResult { _ =>
              sideEffectRun = true
              scala.runtime.BoxedUnit.UNIT
            }
          )
        }
        val customScaletta = Scaletta.create(Scaletta.addModule(module)).asInstanceOf[ScalettaFacade]
        val customNativeFunctions = customScaletta.universe.methodUniverse.dispatchTable

        // { logUnit(); val x = 41; x }
        val expr = WithBindings(
          Vector(
            Binding.Unbound(NativeCall(logId, Vector.empty)),
            Binding.Val(int(41))
          ),
          Reference(0, 0)
        )

        val sig = VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.IntT)))
        val program = customScaletta.universe.compiler.compile(UserFunctionSignature(sig, BasicTypes.Int, 0), expr)
        val interpreter = interpreterFactory.create(program, customNativeFunctions, customScaletta.universe)

        val result = interpreter.run(Environment.default)
        result.intValue() shouldBe 41
        sideEffectRun shouldBe true
      }

      it("should execute multiple unbound Unit expressions in sequence") {
        val buffer = mutable.ArrayBuffer.empty[Int]
        var logIntId: NativeFunctionId = NativeFunctionId(-1)
        val module = ScalettaModule { setup =>
          logIntId = setup.methodRegistry.addMethod(
            MethodName(ReceiverType.Static(PackagePath.root), Name("logInt")),
            Vector(FormalParameter.int(Name("n"))),
            CoreTypes.UnitT,
            FunctionImpl.objectResult { args =>
              buffer += args.readInt(0)
              scala.runtime.BoxedUnit.UNIT
            }
          )
        }
        val customScaletta = Scaletta.create(Scaletta.addModule(module)).asInstanceOf[ScalettaFacade]
        val customNativeFunctions = customScaletta.universe.methodUniverse.dispatchTable

        // { logInt(11); logInt(13); logInt(17); 43 }
        val expr = WithBindings(
          Vector(
            Binding.Unbound(NativeCall(logIntId, Vector(int(11)))),
            Binding.Unbound(NativeCall(logIntId, Vector(int(13)))),
            Binding.Unbound(NativeCall(logIntId, Vector(int(17))))
          ),
          int(43)
        )

        val program = customScaletta.universe.compiler.compile(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0), expr)
        val interpreter = interpreterFactory.create(program, customNativeFunctions, customScaletta.universe)

        val result = interpreter.run(Environment.default)
        result.intValue() shouldBe 43
        buffer shouldBe Seq(11, 13, 17)
      }

      it("should handle interleaved variable bindings and unbound expressions") {
        val logBuffer = mutable.ArrayBuffer.empty[Int]
        var logIntId: NativeFunctionId = NativeFunctionId(-1)
        val module = ScalettaModule { setup =>
          logIntId = setup.methodRegistry.addMethod(
            MethodName(ReceiverType.Static(PackagePath.root), Name("logVal")),
            Vector(FormalParameter.int(Name("v"))),
            CoreTypes.UnitT,
            FunctionImpl.objectResult { args =>
              logBuffer += args.readInt(0)
              scala.runtime.BoxedUnit.UNIT
            }
          )
        }
        val customScaletta = Scaletta.create(Scaletta.addModule(module)).asInstanceOf[ScalettaFacade]
        val customNativeFunctions = customScaletta.universe.methodUniverse.dispatchTable
        val customStdLib = StandardLibraryLookup.create(customScaletta.universe)

        // { val a = 41; logVal(a); val b = 43; logVal(b); a + b }
        val expr = WithBindings(
          Vector(
            Binding.Val(int(41)),
            Binding.Unbound(NativeCall(logIntId, Vector(Reference(0, 0)))),
            Binding.Val(int(43)),
            Binding.Unbound(NativeCall(logIntId, Vector(Reference(0, 1))))
          ),
          NativeCall(customStdLib.arithmetic.int.add.int, Vector(Reference(0, 0), Reference(0, 1)))
        )

        val sig = VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.IntT, CoreTypes.IntT)))
        val program = customScaletta.universe.compiler.compile(UserFunctionSignature(sig, BasicTypes.Int, 0), expr)
        val interpreter = interpreterFactory.create(program, customNativeFunctions, customScaletta.universe)

        val result = interpreter.run(Environment.default)
        result.intValue() shouldBe 84
        logBuffer shouldBe Seq(41, 43)
      }

      it("should handle nested blocks with unbound expressions at different lexical scopes") {
        val trace = mutable.ArrayBuffer.empty[String]
        var logStrId: NativeFunctionId = NativeFunctionId(-1)
        val module = ScalettaModule { setup =>
          logStrId = setup.methodRegistry.addMethod(
            MethodName(ReceiverType.Static(PackagePath.root), Name("logStr")),
            Vector(FormalParameter.string(Name("s"))),
            CoreTypes.UnitT,
            FunctionImpl.objectResult { args =>
              trace += args.read(0).asInstanceOf[String]
              scala.runtime.BoxedUnit.UNIT
            }
          )
        }
        val customScaletta = Scaletta.create(Scaletta.addModule(module)).asInstanceOf[ScalettaFacade]
        val customNativeFunctions = customScaletta.universe.methodUniverse.dispatchTable
        val customStdLib = StandardLibraryLookup.create(customScaletta.universe)

        // {
        //   logStr("outer-start")
        //   val x = 11
        //   val y = {
        //     logStr("inner-start")
        //     val z = 13
        //     logStr("inner-end")
        //     x + z
        //   }
        //   logStr("outer-end")
        //   x + y
        // }
        val innerBlock = WithBindings(
          Vector(
            Binding.Unbound(NativeCall(logStrId, Vector(string("inner-start")))),
            Binding.Val(int(13)),
            Binding.Unbound(NativeCall(logStrId, Vector(string("inner-end"))))
          ),
          NativeCall(customStdLib.arithmetic.int.add.int, Vector(Reference(1, 0), Reference(0, 0)))
        )

        val outerBlock = WithBindings(
          Vector(
            Binding.Unbound(NativeCall(logStrId, Vector(string("outer-start")))),
            Binding.Val(int(11)),
            Binding.Val(innerBlock),
            Binding.Unbound(NativeCall(logStrId, Vector(string("outer-end"))))
          ),
          NativeCall(customStdLib.arithmetic.int.add.int, Vector(Reference(0, 0), Reference(0, 1)))
        )

        val sig = VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.IntT, CoreTypes.IntT, CoreTypes.IntT)))
        val program = customScaletta.universe.compiler.compile(UserFunctionSignature(sig, BasicTypes.Int, 0), outerBlock)
        val interpreter = interpreterFactory.create(program, customNativeFunctions, customScaletta.universe)

        val result = interpreter.run(Environment.default)
        result.intValue() shouldBe 35
        trace shouldBe Seq("outer-start", "inner-start", "inner-end", "outer-end")
      }
    }

    describe("requiredContexts") {
      val ctx1 = RuntimeContextId[Int](1)
      val ctx2 = RuntimeContextId[String](2)
      val ctx3 = RuntimeContextId[Double](3)

      var needsCtx1Id: NativeFunctionId = NativeFunctionId(-1)
      var needsCtx2Id: NativeFunctionId = NativeFunctionId(-1)
      var needsCtx3Id: NativeFunctionId = NativeFunctionId(-1)

      val contextModule = ScalettaModule { setup =>
        setup.methodRegistry.pushSettings(_.requireContexts(ctx1))
        needsCtx1Id = setup.methodRegistry.addMethod(
          MethodName(ReceiverType.Static(PackagePath.root), Name("needsCtx1")),
          Vector.empty,
          CoreTypes.IntT,
          FunctionImpl.intResultWithContext((env, _) => env.runtimeContexts.get[Int](ctx1))
        )
        setup.methodRegistry.popSettings()

        setup.methodRegistry.pushSettings(_.requireContexts(ctx2))
        needsCtx2Id = setup.methodRegistry.addMethod(
          MethodName(ReceiverType.Static(PackagePath.root), Name("needsCtx2")),
          Vector.empty,
          CoreTypes.StringT,
          FunctionImpl.objectResultWithContext((env, _) => env.runtimeContexts.get[String](ctx2))
        )
        setup.methodRegistry.popSettings()

        setup.methodRegistry.pushSettings(_.requireContexts(ctx3))
        needsCtx3Id = setup.methodRegistry.addMethod(
          MethodName(ReceiverType.Static(PackagePath.root), Name("needsCtx3")),
          Vector.empty,
          CoreTypes.DoubleT,
          FunctionImpl.doubleResultWithContext((env, _) => env.runtimeContexts.get[Double](ctx3))
        )
        setup.methodRegistry.popSettings()
      }

      val contextScaletta = Scaletta.create(Scaletta.addModule(contextModule)).asInstanceOf[ScalettaFacade]
      val ctxCompiler = contextScaletta.universe.compiler

      it("should be empty for pure expressions without context-requiring native calls") {
        val expr = NativeCall(stdLib.arithmetic.int.add.int, Vector(int(41), int(43)))
        val program = ctxCompiler.compile(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0), expr)
        program.requiredContexts shouldBe Set.empty
      }

      it("should be empty for intrinsic functions") {
        val expr = NativeCall(stdLib.logical.and, Vector(boolean(true), boolean(false)))
        val program = ctxCompiler.compile(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Boolean, 0), expr)
        program.requiredContexts shouldBe Set.empty
      }

      it("should contain required context for direct native call") {
        val expr = NativeCall(needsCtx1Id, Vector.empty)
        val program = ctxCompiler.compile(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0), expr)
        program.requiredContexts shouldBe Set(ctx1)
      }

      it("should collect contexts across defs, lazy vals, and nested expressions") {
        val defSig = UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0)
        val expr = WithBindings(
          Vector(
            Binding.Def(defSig, NativeCall(needsCtx1Id, Vector.empty)),
            Binding.LazyVal(NativeCall(needsCtx2Id, Vector.empty)),
            Binding.Val(NativeCall(needsCtx3Id, Vector.empty))
          ),
          LocalCall(0, 0, Vector.empty)
        )
        val sig = VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.StringT, CoreTypes.DoubleT)))
        val program = ctxCompiler.compile(UserFunctionSignature(sig, BasicTypes.Int, 0), expr)
        program.requiredContexts shouldBe Set(ctx1, ctx2, ctx3)
      }

      it("should collect contexts from lambda bodies") {
        val lambdaSig = UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Int, 0)
        val expr = Lambda(lambdaSig, Vector.empty, NativeCall(needsCtx1Id, Vector.empty))
        val program = ctxCompiler.compile(UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Object, 0), expr)
        program.requiredContexts shouldBe Set(ctx1)
      }
    }
  }
}
