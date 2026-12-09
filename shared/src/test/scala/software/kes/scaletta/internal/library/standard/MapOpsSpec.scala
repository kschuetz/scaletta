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
import software.kes.scaletta.internal.runtime.{CoreTypes, FrameSignature, UserFunctionSignature, VarSpaceSignature}
import software.kes.scaletta.testsupport.emptyContextReader

final class MapOpsSpec extends AnyFunSpec with Matchers {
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

  private def makeIntToIntLambda(bodyFn: Reference => IntermediateExpression): Lambda = {
    val sig = UserFunctionSignature(
      VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.IntT))),
      BasicTypes.Int,
      1
    )
    Lambda(sig, Vector.empty, bodyFn(Reference(0, 0)))
  }

  private def makeStringPredicateLambda(bodyFn: Reference => IntermediateExpression): Lambda = {
    val sig = UserFunctionSignature(
      VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.StringT))),
      BasicTypes.Boolean,
      1
    )
    Lambda(sig, Vector.empty, bodyFn(Reference(0, 0)))
  }

  private def makeIntPredicateLambda(bodyFn: Reference => IntermediateExpression): Lambda = {
    val sig = UserFunctionSignature(
      VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.IntT))),
      BasicTypes.Boolean,
      1
    )
    Lambda(sig, Vector.empty, bodyFn(Reference(0, 0)))
  }

  describe("Map Operations") {

    describe("Lookups & Predicates") {
      it("supports get and contains") {
        val m = Map("a" -> 41, "b" -> 43)

        val getAExpr = NativeCall(stdLib.collections.map.get, Vector(object_(m), string("a")))
        val getCExpr = NativeCall(stdLib.collections.map.get, Vector(object_(m), string("c")))
        val containsBExpr = NativeCall(stdLib.collections.map.contains, Vector(object_(m), string("b")))
        val containsZExpr = NativeCall(stdLib.collections.map.contains, Vector(object_(m), string("z")))

        runExpression(getAExpr) shouldBe Some(41)
        runExpression(getCExpr) shouldBe None
        runExpression(containsBExpr) shouldBe true
        runExpression(containsZExpr) shouldBe false
      }

      it("supports apply on existing keys") {
        val m = Map("a" -> 41, "b" -> 43)
        val applyExpr = NativeCall(stdLib.collections.map.apply, Vector(object_(m), string("a")))

        runExpression(applyExpr) shouldBe 41
      }
    }

    describe("Transformations & Modifications") {
      it("supports updated and removed") {
        val m = Map("a" -> 41)
        val updatedExpr = NativeCall(stdLib.collections.map.updated, Vector(object_(m), string("b"), int(43)))
        val updatedMap = runExpression(updatedExpr)
        updatedMap shouldBe Map("a" -> 41, "b" -> 43)

        val removedExpr = NativeCall(stdLib.collections.map.removed, Vector(object_(updatedMap.asInstanceOf[AnyRef]), string("a")))
        val removedMap = runExpression(removedExpr)
        removedMap shouldBe Map("b" -> 43)
      }

      it("supports mapValues and filterKeys") {
        val m = Map("a" -> 11, "b" -> 13, "c" -> 17)

        val mapValuesLambda = makeIntToIntLambda(p =>
          NativeCall(stdLib.arithmetic.int.add.int, Vector(p, int(30)))
        )
        val mapValuesExpr = NativeCall(stdLib.collections.map.mapValues, Vector(object_(m), mapValuesLambda))
        val mapped = runExpression(mapValuesExpr)
        mapped shouldBe Map("a" -> 41, "b" -> 43, "c" -> 47)

        val filterKeysLambda = makeStringPredicateLambda(p =>
          NativeCall(stdLib.equality.string.neq.any, Vector(p, string("b")))
        )
        val filterKeysExpr = NativeCall(stdLib.collections.map.filterKeys, Vector(object_(mapped.asInstanceOf[AnyRef]), filterKeysLambda))
        val filtered = runExpression(filterKeysExpr)
        filtered shouldBe Map("a" -> 41, "c" -> 47)
      }
    }

    describe("Projections") {
      it("retrieves keySet, keys, and values") {
        val m = Map("a" -> 41, "b" -> 43)
        val keySetExpr = NativeCall(stdLib.collections.map.keySet, Vector(object_(m)))
        val keysExpr = NativeCall(stdLib.collections.map.keys, Vector(object_(m)))
        val valuesExpr = NativeCall(stdLib.collections.map.values, Vector(object_(m)))

        val keySetRes = runExpression(keySetExpr)
        val keysRes = runExpression(keysExpr).asInstanceOf[Iterable[String]]
        val valuesRes = runExpression(valuesExpr).asInstanceOf[Iterable[Int]]

        keySetRes shouldBe Set("a", "b")
        keysRes.toSet shouldBe Set("a", "b")
        valuesRes.toSet shouldBe Set(41, 43)
      }
    }

    describe("WithFilter chaining") {
      it("chains withFilter lazily and materializes on map") {
        val v = Vector(3, 5, 7, 11, 41, 43)
        val p1 = makeIntPredicateLambda(p =>
          NativeCall(stdLib.comparison.int.gt.int, Vector(p, int(5)))
        )
        val p2 = makeIntPredicateLambda(p =>
          NativeCall(stdLib.comparison.int.lt.int, Vector(p, int(40)))
        )
        val mapLambda = makeIntToIntLambda(p =>
          NativeCall(stdLib.arithmetic.int.add.int, Vector(p, int(6)))
        )

        val wf1Expr = NativeCall(stdLib.collections.vector.withFilter, Vector(object_(v), p1))
        val wf2Expr = NativeCall(stdLib.collections.vectorWithFilter.withFilter, Vector(wf1Expr, p2))
        val mapExpr = NativeCall(stdLib.collections.vectorWithFilter.map, Vector(wf2Expr, mapLambda))

        val res = runExpression(mapExpr)
        res shouldBe Vector(13, 17)
      }

      it("chains withFilter lazily and materializes on List") {
        val l = List(3, 5, 7, 11, 41, 43)
        val p1 = makeIntPredicateLambda(p =>
          NativeCall(stdLib.comparison.int.gt.int, Vector(p, int(5)))
        )
        val p2 = makeIntPredicateLambda(p =>
          NativeCall(stdLib.comparison.int.lt.int, Vector(p, int(40)))
        )
        val mapLambda = makeIntToIntLambda(p =>
          NativeCall(stdLib.arithmetic.int.add.int, Vector(p, int(6)))
        )

        val wf1Expr = NativeCall(stdLib.collections.list.withFilter, Vector(object_(l), p1))
        val wf2Expr = NativeCall(stdLib.collections.listWithFilter.withFilter, Vector(wf1Expr, p2))
        val mapExpr = NativeCall(stdLib.collections.listWithFilter.map, Vector(wf2Expr, mapLambda))

        val res = runExpression(mapExpr)
        res shouldBe List(13, 17)
      }
    }

    describe("Boundary & Edge Cases") {
      it("handles empty maps across operations") {
        val emptyMap = Map.empty[String, Int]
        val getRes = runExpression(NativeCall(stdLib.collections.map.get, Vector(object_(emptyMap), string("k"))))
        val containsRes = runExpression(NativeCall(stdLib.collections.map.contains, Vector(object_(emptyMap), string("k"))))
        val keySetRes = runExpression(NativeCall(stdLib.collections.map.keySet, Vector(object_(emptyMap))))
        val keysRes = runExpression(NativeCall(stdLib.collections.map.keys, Vector(object_(emptyMap)))).asInstanceOf[Iterable[String]]
        val valuesRes = runExpression(NativeCall(stdLib.collections.map.values, Vector(object_(emptyMap)))).asInstanceOf[Iterable[Int]]

        val mapValuesLambda = makeIntToIntLambda(p => NativeCall(stdLib.arithmetic.int.add.int, Vector(p, int(1))))
        val mapValuesRes = runExpression(NativeCall(stdLib.collections.map.mapValues, Vector(object_(emptyMap), mapValuesLambda)))

        val filterKeysLambda = makeStringPredicateLambda(p => NativeCall(stdLib.equality.string.eq.any, Vector(p, string("k"))))
        val filterKeysRes = runExpression(NativeCall(stdLib.collections.map.filterKeys, Vector(object_(emptyMap), filterKeysLambda)))

        val updatedRes = runExpression(NativeCall(stdLib.collections.map.updated, Vector(object_(emptyMap), string("k"), int(41))))
        val removedRes = runExpression(NativeCall(stdLib.collections.map.removed, Vector(object_(emptyMap), string("k"))))

        getRes shouldBe None
        containsRes shouldBe false
        keySetRes shouldBe Set.empty
        keysRes.toList shouldBe Nil
        valuesRes.toList shouldBe Nil
        mapValuesRes shouldBe Map.empty
        filterKeysRes shouldBe Map.empty
        updatedRes shouldBe Map("k" -> 41)
        removedRes shouldBe Map.empty
      }

      it("handles removal of non-existent key and update of existing key") {
        val m = Map("a" -> 41, "b" -> 43)

        val removedMissing = runExpression(NativeCall(stdLib.collections.map.removed, Vector(object_(m), string("c"))))
        removedMissing shouldBe Map("a" -> 41, "b" -> 43)

        val updatedExisting = runExpression(NativeCall(stdLib.collections.map.updated, Vector(object_(m), string("a"), int(47))))
        updatedExisting shouldBe Map("a" -> 47, "b" -> 43)
      }

      it("handles multi-step chained transformations") {
        val m = Map("a" -> 11, "b" -> 13)
        val add30 = makeIntToIntLambda(p => NativeCall(stdLib.arithmetic.int.add.int, Vector(p, int(30))))
        val notA = makeStringPredicateLambda(p => NativeCall(stdLib.equality.string.neq.any, Vector(p, string("a"))))

        val step1 = runExpression(NativeCall(stdLib.collections.map.updated, Vector(object_(m), string("c"), int(17))))
        val step2 = runExpression(NativeCall(stdLib.collections.map.mapValues, Vector(object_(step1.asInstanceOf[AnyRef]), add30)))
        val step3 = runExpression(NativeCall(stdLib.collections.map.filterKeys, Vector(object_(step2.asInstanceOf[AnyRef]), notA)))
        val step4 = runExpression(NativeCall(stdLib.collections.map.removed, Vector(object_(step3.asInstanceOf[AnyRef]), string("b"))))

        step4 shouldBe Map("c" -> 47)
      }
    }
  }
}
