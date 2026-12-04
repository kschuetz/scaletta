package software.kes.scaletta.internal.intermediate

import org.scalatest.funspec.AnyFunSpec
import org.scalatest.matchers.should.Matchers
import software.kes.scaletta.api.{CustomInterpolator, FunctionImpl, InterpolatorId}
import software.kes.scaletta.common.BasicTypes
import software.kes.scaletta.internal.builtins.{NativeFunction, NativeFunctionTable}
import software.kes.scaletta.internal.interpolators.CustomInterpolatorLookup
import software.kes.scaletta.internal.runtime._

class TypeResolverSpec extends AnyFunSpec with Matchers {
  private val (nativeTable, idInt, idBool) = {
    val builder = NativeFunctionTable.builder()
    val id1 = builder.add(NativeFunction(ParamsSignature.empty, BasicTypes.Int.toInt, FunctionImpl.intResult(_ => 0)))
    val id2 = builder.add(NativeFunction(ParamsSignature.empty, BasicTypes.Boolean.toInt, FunctionImpl.booleanResult(_ => true)))
    (builder.result(), id1, id2)
  }

  private val interpIdInt = InterpolatorId(1)
  private val interpIdString = InterpolatorId(2)
  private val dummyInterpolatorLookup = new CustomInterpolatorLookup {
    def getCustomInterpolator(id: InterpolatorId): CustomInterpolator =
      id match {
        case `interpIdInt` => CustomInterpolator(CoreTypes.IntT, FunctionImpl.intResult(_ => 0))
        case `interpIdString` => CustomInterpolator(CoreTypes.StringT, FunctionImpl.objectResult(_ => "test"))
        case _ => throw new NoSuchElementException(s"Unknown interpolator: $id")
      }
  }

  private val typeResolver = TypeResolver.create(nativeTable, dummyInterpolatorLookup)

  private val emptySignature = UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Object, 0)
  private val emptyEnv = CompileEnv.empty

  describe("TypeResolver") {
    it("should resolve literal values") {
      typeResolver.resolveType(IntermediateExpression.Value.int(41), emptyEnv, emptySignature) shouldBe BasicTypes.Int
      typeResolver.resolveType(IntermediateExpression.Value.string("hello"), emptyEnv, emptySignature) shouldBe BasicTypes.Object
      typeResolver.resolveType(IntermediateExpression.Value.boolean(true), emptyEnv, emptySignature) shouldBe BasicTypes.Boolean
      typeResolver.resolveType(IntermediateExpression.Value.unit(), emptyEnv, emptySignature) shouldBe BasicTypes.Object
    }

    it("should resolve references to variables") {
      val signature = UserFunctionSignature(
        VarSpaceSignature.of(FrameSignature.of(CoreTypes.IntT, CoreTypes.StringT)),
        BasicTypes.Object,
        2
      )
      val env = CompileEnv(List(Vector(BindingInfo.Val(0), BindingInfo.Val(1))), 2)

      typeResolver.resolveType(IntermediateExpression.Reference(0, 0), env, signature) shouldBe BasicTypes.Int
      typeResolver.resolveType(IntermediateExpression.Reference(0, 1), env, signature) shouldBe BasicTypes.Object
    }

    it("should resolve native calls") {
      typeResolver.resolveType(IntermediateExpression.NativeCall(idInt, Vector.empty), emptyEnv, emptySignature) shouldBe BasicTypes.Int
      typeResolver.resolveType(IntermediateExpression.NativeCall(idBool, Vector.empty), emptyEnv, emptySignature) shouldBe BasicTypes.Boolean
    }

    it("should resolve logical expressions") {
      val exprAnd = IntermediateExpression.NativeCall(idBool, Vector(IntermediateExpression.Value.boolean(true), IntermediateExpression.Value.boolean(false)))
      typeResolver.resolveType(exprAnd, emptyEnv, emptySignature) shouldBe BasicTypes.Boolean
      val exprOr = IntermediateExpression.NativeCall(idBool, Vector(IntermediateExpression.Value.boolean(true), IntermediateExpression.Value.boolean(false)))
      typeResolver.resolveType(exprOr, emptyEnv, emptySignature) shouldBe BasicTypes.Boolean
      val exprNot = IntermediateExpression.NativeCall(idBool, Vector(IntermediateExpression.Value.boolean(true)))
      typeResolver.resolveType(exprNot, emptyEnv, emptySignature) shouldBe BasicTypes.Boolean
    }

    it("should resolve conditional expressions") {
      val expr = IntermediateExpression.Conditional(
        IntermediateExpression.Value.boolean(true),
        IntermediateExpression.Value.int(41),
        IntermediateExpression.Value.int(43)
      )
      typeResolver.resolveType(expr, emptyEnv, emptySignature) shouldBe BasicTypes.Int
    }

    it("should resolve WithBindings and local calls") {
      val localFuncSignature = UserFunctionSignature(VarSpaceSignature.empty, BasicTypes.Float, 0)
      val expr = IntermediateExpression.WithBindings(
        Vector(
          Binding.Val(IntermediateExpression.Value.int(101)),
          Binding.Def(localFuncSignature, IntermediateExpression.Value.float(1.1f))
        ),
        IntermediateExpression.LocalCall(0, 1, Vector.empty)
      )

      typeResolver.resolveType(expr, emptyEnv, emptySignature) shouldBe BasicTypes.Float
    }

    it("should resolve WithBindings and references to bound values") {
      val expr = IntermediateExpression.WithBindings(
        Vector(
          Binding.Val(IntermediateExpression.Value.int(101))
        ),
        IntermediateExpression.Reference(0, 0)
      )

      // We need a signature that has the slot for the bound value
      val signature = UserFunctionSignature(
        VarSpaceSignature.of(FrameSignature.of(CoreTypes.IntT)),
        BasicTypes.Object,
        0
      )

      typeResolver.resolveType(expr, emptyEnv, signature) shouldBe BasicTypes.Int
    }

    it("should resolve StringConcat as Object") {
      val expr = IntermediateExpression.StringConcat(Vector(IntermediateExpression.Value.string("a"), IntermediateExpression.Value.int(1)))
      typeResolver.resolveType(expr, emptyEnv, emptySignature) shouldBe BasicTypes.Object
    }

    it("should resolve Format as Object") {
      val expr = IntermediateExpression.Format(
        IntermediateExpression.Value.int(43),
        software.kes.scaletta.internal.format.FormatSpecifier.DecimalIntegral()
      )
      typeResolver.resolveType(expr, emptyEnv, emptySignature) shouldBe BasicTypes.Object
    }

    it("should resolve WithBindings with LazyVal") {
      val expr = IntermediateExpression.WithBindings(
        Vector(
          Binding.LazyVal(IntermediateExpression.Value.int(41))
        ),
        IntermediateExpression.Reference(0, 0)
      )

      val signature = UserFunctionSignature(
        VarSpaceSignature.of(FrameSignature.of(CoreTypes.IntT)),
        BasicTypes.Object,
        0
      )

      typeResolver.resolveType(expr, emptyEnv, signature) shouldBe BasicTypes.Int
    }

    it("should resolve CustomInterpolate return type from lookup") {
      val exprInt = IntermediateExpression.CustomInterpolate(
        interpIdInt,
        "pre",
        Vector(InterpolatorSegment(IntermediateExpression.Value.int(41), "post"))
      )
      typeResolver.resolveType(exprInt, emptyEnv, emptySignature) shouldBe BasicTypes.Int

      val exprString = IntermediateExpression.CustomInterpolate(
        interpIdString,
        "pre",
        Vector.empty
      )
      typeResolver.resolveType(exprString, emptyEnv, emptySignature) shouldBe BasicTypes.Object
    }
  }
}
