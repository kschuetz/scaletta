package software.kes.scaletta.internal.library.standard

import org.scalatest.funspec.AnyFunSpec
import org.scalatest.matchers.should.Matchers
import software.kes.scaletta.api._
import software.kes.scaletta.common.BasicTypes
import software.kes.scaletta.internal.ScalettaFacade
import software.kes.scaletta.internal.builtins.{MethodResolver, NativeFunctionTable}
import software.kes.scaletta.internal.intermediate.IntermediateExpression.Value._
import software.kes.scaletta.internal.intermediate.IntermediateExpression._
import software.kes.scaletta.internal.intermediate._
import software.kes.scaletta.internal.interpreter.testsupport.TestInterpreterFactory
import software.kes.scaletta.internal.library.standard.testsupport.StandardLibraryLookup
import software.kes.scaletta.internal.runtime.{CoreTypes, FrameSignature, UserFunctionSignature, VarSpaceSignature}
import software.kes.scaletta.internal.symbols.{SignatureQuery, SignatureQueryParameter}
import software.kes.scaletta.internal.types.TypeRegistryImpl
import software.kes.scaletta.testsupport.emptyContextReader

final class IterableOpsSpec extends AnyFunSpec with Matchers {
  private val interpreterFactory = TestInterpreterFactory.create()
  private val scaletta: ScalettaFacade = Scaletta.create().asInstanceOf[ScalettaFacade]
  private val stdLib: StandardLibraryLookup = StandardLibraryLookup.create(scaletta.universe)
  private val nativeFunctions: NativeFunctionTable = scaletta.universe.methodUniverse.dispatchTable
  private val compiler: IntermediateExpressionCompiler = scaletta.universe.compiler
  private val standardTypes: StandardTypes = new StandardTypesImpl(new TypeRegistryImpl())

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

  private def makeIntToStringLambda(bodyFn: Reference => IntermediateExpression): Lambda = {
    val sig = UserFunctionSignature(
      VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.IntT))),
      BasicTypes.Object,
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

  private def makeIntIntToIntLambda(bodyFn: (Reference, Reference) => IntermediateExpression): Lambda = {
    val sig = UserFunctionSignature(
      VarSpaceSignature.of(FrameSignature.fromSeq(Seq(CoreTypes.IntT, CoreTypes.IntT))),
      BasicTypes.Int,
      2
    )
    Lambda(sig, Vector.empty, bodyFn(Reference(0, 0), Reference(0, 1)))
  }

  describe("Unary Collection Operations") {

    describe("Subtype return type preservation & execution") {

      describe("Vector") {
        it("preserves Vector type on take, drop, and slice") {
          val v = Vector(1, 2, 3, 41, 43)
          val takeExpr = NativeCall(stdLib.collections.vector.take, Vector(object_(v), int(3)))
          val dropExpr = NativeCall(stdLib.collections.vector.drop, Vector(object_(v), int(2)))
          val sliceExpr = NativeCall(stdLib.collections.vector.slice, Vector(object_(v), int(1), int(4)))

          val takeRes = runExpression(takeExpr)
          takeRes shouldBe a[Vector[_]]
          takeRes shouldBe Vector(1, 2, 3)

          val dropRes = runExpression(dropExpr)
          dropRes shouldBe a[Vector[_]]
          dropRes shouldBe Vector(3, 41, 43)

          val sliceRes = runExpression(sliceExpr)
          sliceRes shouldBe a[Vector[_]]
          sliceRes shouldBe Vector(2, 3, 41)
        }

        it("preserves Vector type on map and filter") {
          val v = Vector(1, 2, 3, 43)
          val mapLambda = makeIntToIntLambda(p => NativeCall(stdLib.arithmetic.int.add.int, Vector(p, int(1))))
          val filterLambda = makeIntPredicateLambda(p => NativeCall(stdLib.comparison.int.gt.int, Vector(p, int(2))))

          val mapExpr = NativeCall(stdLib.collections.vector.map, Vector(object_(v), mapLambda))
          val filterExpr = NativeCall(stdLib.collections.vector.filter, Vector(object_(v), filterLambda))

          val mapRes = runExpression(mapExpr)
          mapRes shouldBe a[Vector[_]]
          mapRes shouldBe Vector(2, 3, 4, 44)

          val filterRes = runExpression(filterExpr)
          filterRes shouldBe a[Vector[_]]
          filterRes shouldBe Vector(3, 43)
        }

        it("preserves Vector type on filterNot") {
          val v = Vector(1, 2, 3, 41)
          val filterNotLambda = makeIntPredicateLambda(p => NativeCall(stdLib.comparison.int.gt.int, Vector(p, int(2))))
          val filterNotExpr = NativeCall(stdLib.collections.vector.filterNot, Vector(object_(v), filterNotLambda))

          val filterNotRes = runExpression(filterNotExpr)
          filterNotRes shouldBe a[Vector[_]]
          filterNotRes shouldBe Vector(1, 2)
        }

        it("preserves Vector type on tail and init") {
          val v = Vector(1, 2, 41)
          val tailExpr = NativeCall(stdLib.collections.vector.tail, Vector(object_(v)))
          val initExpr = NativeCall(stdLib.collections.vector.init, Vector(object_(v)))

          val tailRes = runExpression(tailExpr)
          tailRes shouldBe a[Vector[_]]
          tailRes shouldBe Vector(2, 41)

          val initRes = runExpression(initExpr)
          initRes shouldBe a[Vector[_]]
          initRes shouldBe Vector(1, 2)
        }

        it("preserves Vector type on splitAt, partition, and span") {
          val v = Vector(1, 2, 41, 43)
          val splitExpr = NativeCall(stdLib.collections.vector.splitAt, Vector(object_(v), int(2)))
          val (left, right) = runExpression(splitExpr).asInstanceOf[(Vector[_], Vector[_])]
          left shouldBe Vector(1, 2)
          right shouldBe Vector(41, 43)

          val pred = makeIntPredicateLambda(p => NativeCall(stdLib.comparison.int.lt.int, Vector(p, int(10))))
          val partExpr = NativeCall(stdLib.collections.vector.partition, Vector(object_(v), pred))
          val (pLeft, pRight) = runExpression(partExpr).asInstanceOf[(Vector[_], Vector[_])]
          pLeft shouldBe Vector(1, 2)
          pRight shouldBe Vector(41, 43)

          val spanExpr = NativeCall(stdLib.collections.vector.span, Vector(object_(v), pred))
          val (sLeft, sRight) = runExpression(spanExpr).asInstanceOf[(Vector[_], Vector[_])]
          sLeft shouldBe Vector(1, 2)
          sRight shouldBe Vector(41, 43)
        }

        it("preserves Vector type on concat, zip, and zipWithIndex") {
          val v1 = Vector(1, 2)
          val v2 = Vector(41, 43)
          val concatExpr = NativeCall(stdLib.collections.vector.concat, Vector(object_(v1), object_(v2)))
          val concatRes = runExpression(concatExpr)
          concatRes shouldBe a[Vector[_]]
          concatRes shouldBe Vector(1, 2, 41, 43)

          val zipExpr = NativeCall(stdLib.collections.vector.zip, Vector(object_(v1), object_(v2)))
          val zipRes = runExpression(zipExpr)
          zipRes shouldBe a[Vector[_]]
          zipRes shouldBe Vector((1, 41), (2, 43))

          val zipWithIndexExpr = NativeCall(stdLib.collections.vector.zipWithIndex, Vector(object_(v1)))
          val zipWithIndexRes = runExpression(zipWithIndexExpr)
          zipWithIndexRes shouldBe a[Vector[_]]
          zipWithIndexRes shouldBe Vector((1, 0), (2, 1))
        }

        it("preserves Vector type on scanLeft, takeWhile, and dropWhile") {
          val v = Vector(1, 2, 3)
          val op = makeIntIntToIntLambda((acc, el) => NativeCall(stdLib.arithmetic.int.add.int, Vector(acc, el)))
          val scanExpr = NativeCall(stdLib.collections.vector.scanLeft, Vector(object_(v), int(0), op))
          val scanRes = runExpression(scanExpr)
          scanRes shouldBe a[Vector[_]]
          scanRes shouldBe Vector(0, 1, 3, 6)

          val pred = makeIntPredicateLambda(p => NativeCall(stdLib.comparison.int.lt.int, Vector(p, int(3))))
          val takeWhileExpr = NativeCall(stdLib.collections.vector.takeWhile, Vector(object_(v), pred))
          val takeWhileRes = runExpression(takeWhileExpr)
          takeWhileRes shouldBe a[Vector[_]]
          takeWhileRes shouldBe Vector(1, 2)

          val dropWhileExpr = NativeCall(stdLib.collections.vector.dropWhile, Vector(object_(v), pred))
          val dropWhileRes = runExpression(dropWhileExpr)
          dropWhileRes shouldBe a[Vector[_]]
          dropWhileRes shouldBe Vector(3)
        }
      }

      describe("List") {
        it("preserves List type on take, drop, and slice") {
          val l = List(1, 2, 3, 41, 43)
          val takeExpr = NativeCall(stdLib.collections.list.take, Vector(object_(l), int(3)))
          val dropExpr = NativeCall(stdLib.collections.list.drop, Vector(object_(l), int(2)))
          val sliceExpr = NativeCall(stdLib.collections.list.slice, Vector(object_(l), int(1), int(4)))

          val takeRes = runExpression(takeExpr)
          takeRes shouldBe a[List[_]]
          takeRes shouldBe List(1, 2, 3)

          val dropRes = runExpression(dropExpr)
          dropRes shouldBe a[List[_]]
          dropRes shouldBe List(3, 41, 43)

          val sliceRes = runExpression(sliceExpr)
          sliceRes shouldBe a[List[_]]
          sliceRes shouldBe List(2, 3, 41)
        }

        it("preserves List type on map and filter") {
          val l = List(1, 2, 3, 43)
          val mapLambda = makeIntToIntLambda(p => NativeCall(stdLib.arithmetic.int.add.int, Vector(p, int(1))))
          val filterLambda = makeIntPredicateLambda(p => NativeCall(stdLib.comparison.int.gt.int, Vector(p, int(2))))

          val mapExpr = NativeCall(stdLib.collections.list.map, Vector(object_(l), mapLambda))
          val filterExpr = NativeCall(stdLib.collections.list.filter, Vector(object_(l), filterLambda))

          val mapRes = runExpression(mapExpr)
          mapRes shouldBe a[List[_]]
          mapRes shouldBe List(2, 3, 4, 44)

          val filterRes = runExpression(filterExpr)
          filterRes shouldBe a[List[_]]
          filterRes shouldBe List(3, 43)
        }

        it("preserves List type on filterNot") {
          val l = List(1, 2, 3, 41)
          val filterNotLambda = makeIntPredicateLambda(p => NativeCall(stdLib.comparison.int.gt.int, Vector(p, int(2))))
          val filterNotExpr = NativeCall(stdLib.collections.list.filterNot, Vector(object_(l), filterNotLambda))

          val filterNotRes = runExpression(filterNotExpr)
          filterNotRes shouldBe a[List[_]]
          filterNotRes shouldBe List(1, 2)
        }
      }

      describe("Set") {
        it("preserves Set type on filter and filterNot") {
          val s = Set(1, 2, 41, 43)
          val filterLambda = makeIntPredicateLambda(p => NativeCall(stdLib.comparison.int.gt.int, Vector(p, int(2))))
          val filterExpr = NativeCall(stdLib.collections.set.filter, Vector(object_(s), filterLambda))

          val filterRes = runExpression(filterExpr)
          filterRes shouldBe a[Set[_]]
          filterRes shouldBe Set(41, 43)

          val filterNotExpr = NativeCall(stdLib.collections.set.filterNot, Vector(object_(s), filterLambda))
          val filterNotRes = runExpression(filterNotExpr)
          filterNotRes shouldBe a[Set[_]]
          filterNotRes shouldBe Set(1, 2)
        }
      }
    }

    describe("Supertype terminal operation inheritance") {

      it("inherits foldLeft across List, Vector, and Set") {
        val op = makeIntIntToIntLambda((acc, el) => NativeCall(stdLib.arithmetic.int.add.int, Vector(acc, el)))

        val vecFold = runExpression(NativeCall(stdLib.collections.vector.foldLeft, Vector(object_(Vector(1, 2, 3, 41)), int(0), op)))
        vecFold shouldBe 47

        val listFold = runExpression(NativeCall(stdLib.collections.list.foldLeft, Vector(object_(List(1, 2, 3, 43)), int(0), op)))
        listFold shouldBe 49

        val setFold = runExpression(NativeCall(stdLib.collections.set.foldLeft, Vector(object_(Set(1, 2, 3)), int(0), op)))
        setFold shouldBe 6
      }

      it("inherits reduceLeft and reduceLeftOption across collections") {
        val op = makeIntIntToIntLambda((acc, el) => NativeCall(stdLib.arithmetic.int.add.int, Vector(acc, el)))

        val vecRed = runExpression(NativeCall(stdLib.collections.vector.reduceLeft, Vector(object_(Vector(1, 2, 41)), op)))
        vecRed shouldBe 44

        val listRedOpt = runExpression(NativeCall(stdLib.collections.list.reduceLeftOption, Vector(object_(List(1, 2, 43)), op)))
        listRedOpt shouldBe Some(46)

        val emptyRedOpt = runExpression(NativeCall(stdLib.collections.list.reduceLeftOption, Vector(object_(Nil), op)))
        emptyRedOpt shouldBe None
      }

      it("inherits exists, forall, find, and count across collections") {
        val eq41 = makeIntPredicateLambda(p => NativeCall(stdLib.equality.int.eq.int, Vector(p, int(41))))
        val gt0 = makeIntPredicateLambda(p => NativeCall(stdLib.comparison.int.gt.int, Vector(p, int(0))))

        runExpression(NativeCall(stdLib.collections.vector.exists, Vector(object_(Vector(1, 2, 41)), eq41))) shouldBe true
        runExpression(NativeCall(stdLib.collections.vector.forall, Vector(object_(Vector(1, 2, 41)), gt0))) shouldBe true
        runExpression(NativeCall(stdLib.collections.list.exists, Vector(object_(List(1, 2, 43)), eq41))) shouldBe false

        runExpression(NativeCall(stdLib.collections.vector.find, Vector(object_(Vector(1, 2, 41)), eq41))) shouldBe Some(41)
        runExpression(NativeCall(stdLib.collections.list.find, Vector(object_(List(1, 2, 43)), eq41))) shouldBe None

        runExpression(NativeCall(stdLib.collections.vector.count, Vector(object_(Vector(1, 2, 41)), gt0))) shouldBe 3
      }

      it("inherits size, knownSize, hasDefiniteSize, isEmpty, and nonEmpty") {
        runExpression(NativeCall(stdLib.collections.vector.size, Vector(object_(Vector(1, 2, 41))))) shouldBe 3
        runExpression(NativeCall(stdLib.collections.vector.knownSize, Vector(object_(Vector(1, 2, 41))))) shouldBe 3
        runExpression(NativeCall(stdLib.collections.vector.hasDefiniteSize, Vector(object_(Vector(1, 2, 41))))) shouldBe true
        runExpression(NativeCall(stdLib.collections.vector.nonEmpty, Vector(object_(Vector(1, 2, 41))))) shouldBe true
        runExpression(NativeCall(stdLib.collections.list.isEmpty, Vector(object_(Nil)))) shouldBe true
      }

      it("inherits head, headOption, last, and lastOption") {
        runExpression(NativeCall(stdLib.collections.vector.head, Vector(object_(Vector(41, 43))))) shouldBe 41
        runExpression(NativeCall(stdLib.collections.vector.headOption, Vector(object_(Vector(41, 43))))) shouldBe Some(41)
        runExpression(NativeCall(stdLib.collections.vector.last, Vector(object_(Vector(41, 43))))) shouldBe 43
        runExpression(NativeCall(stdLib.collections.vector.lastOption, Vector(object_(Vector(41, 43))))) shouldBe Some(43)
        runExpression(NativeCall(stdLib.collections.list.headOption, Vector(object_(Nil)))) shouldBe None
        runExpression(NativeCall(stdLib.collections.list.lastOption, Vector(object_(Nil)))) shouldBe None
      }

      it("inherits mkString overloads") {
        runExpression(NativeCall(stdLib.collections.vector.mkString, Vector(object_(Vector(1, 2, 41))))) shouldBe "1241"
        runExpression(NativeCall(stdLib.collections.vector.mkStringSep, Vector(object_(Vector(1, 2, 41)), string(",")))) shouldBe "1,2,41"
        runExpression(NativeCall(stdLib.collections.list.mkStringPrefixSepSuffix, Vector(object_(List(1, 2, 43)), string("["), string("; "), string("]")))) shouldBe "[1; 2; 43]"
      }
    }

    describe("Supertype reference invocations and host preservation") {

      it("preserves underlying Vector representation when calling take on Iterable") {
        val itCol: Iterable[Int] = Vector(1, 2, 3, 41)
        val takeExpr = NativeCall(stdLib.collections.iterable.take, Vector(object_(itCol), int(2)))
        val result = runExpression(takeExpr)
        result shouldBe a[Vector[_]]
        result shouldBe Vector(1, 2)
      }

      it("preserves underlying List representation when calling map on Iterable") {
        val itCol: Iterable[Int] = List(1, 2, 41)
        val lambda = makeIntToIntLambda(p => NativeCall(stdLib.arithmetic.int.multiply.int, Vector(p, int(2))))
        val mapExpr = NativeCall(stdLib.collections.iterable.map, Vector(object_(itCol), lambda))
        val result = runExpression(mapExpr)
        result shouldBe a[List[_]]
        result shouldBe List(2, 4, 82)
      }

      it("preserves underlying Set representation when calling filter on Iterable") {
        val itCol: Iterable[Int] = Set(1, 2, 41, 43)
        val pred = makeIntPredicateLambda(p => NativeCall(stdLib.comparison.int.gt.int, Vector(p, int(2))))
        val filterExpr = NativeCall(stdLib.collections.iterable.filter, Vector(object_(itCol), pred))
        val result = runExpression(filterExpr)
        result shouldBe a[Set[_]]
        result shouldBe Set(41, 43)
      }
    }

    describe("Static type resolution & inheritance validation") {

      it("resolves subtype-preserving return types on concrete collections") {
        val resolver: MethodResolver = scaletta.universe
        val typeA = Type.variable(0)
        val vecTc = TypeApplier.fromNode(standardTypes.VectorT)
        val listTc = TypeApplier.fromNode(standardTypes.ListT)
        val setTc = TypeApplier.fromNode(standardTypes.SetT)
        val itTc = TypeApplier.fromNode(standardTypes.IterableT)

        val vecTake = resolver.resolveBestMethod(standardTypes.VectorT, Name("take"), SignatureQuery.of(SignatureQueryParameter.unknown)).toOption.get
        vecTake.returnType shouldBe vecTc.applyAll(typeA)

        val listMap = resolver.resolveBestMethod(standardTypes.ListT, Name("map"), SignatureQuery.of(SignatureQueryParameter.unknown)).toOption.get
        listMap.returnType shouldBe listTc.applyAll(Type.variable(1))

        val setFilter = resolver.resolveBestMethod(standardTypes.SetT, Name("filter"), SignatureQuery.of(SignatureQueryParameter.unknown)).toOption.get
        setFilter.returnType shouldBe setTc.applyAll(typeA)

        val itTake = resolver.resolveBestMethod(standardTypes.IterableT, Name("take"), SignatureQuery.of(SignatureQueryParameter.unknown)).toOption.get
        itTake.returnType shouldBe itTc.applyAll(typeA)
      }

      it("resolves inherited supertype terminal operations on concrete collections") {
        val resolver: MethodResolver = scaletta.universe

        val vecSize = resolver.resolveBestMethod(standardTypes.VectorT, Name("size"), SignatureQuery.empty).toOption.get
        vecSize.returnType shouldBe standardTypes.IntT

        val listFold = resolver.resolveBestMethod(standardTypes.ListT, Name("foldLeft"), SignatureQuery.of(SignatureQueryParameter.unknown)
          .addGroup(SignatureQueryParameter.unknown)).toOption.get
        listFold.returnType shouldBe Type.variable(1)

        val setMkString = resolver.resolveBestMethod(standardTypes.SetT, Name("mkString"), SignatureQuery.empty).toOption.get
        setMkString.returnType shouldBe standardTypes.StringT
      }
    }

    describe("Boundary & Slicing Edge Cases") {

      it("handles out-of-bounds take, drop, and slice on Vector") {
        val v = Vector(1, 2, 41, 43)

        val take0 = runExpression(NativeCall(stdLib.collections.vector.take, Vector(object_(v), int(0))))
        val take100 = runExpression(NativeCall(stdLib.collections.vector.take, Vector(object_(v), int(100))))
        val takeNeg = runExpression(NativeCall(stdLib.collections.vector.take, Vector(object_(v), int(-5))))

        val drop0 = runExpression(NativeCall(stdLib.collections.vector.drop, Vector(object_(v), int(0))))
        val drop100 = runExpression(NativeCall(stdLib.collections.vector.drop, Vector(object_(v), int(100))))
        val dropNeg = runExpression(NativeCall(stdLib.collections.vector.drop, Vector(object_(v), int(-5))))

        val sliceNormal = runExpression(NativeCall(stdLib.collections.vector.slice, Vector(object_(v), int(1), int(3))))
        val sliceInverted = runExpression(NativeCall(stdLib.collections.vector.slice, Vector(object_(v), int(3), int(1))))
        val sliceOutOfBounds = runExpression(NativeCall(stdLib.collections.vector.slice, Vector(object_(v), int(-2), int(10))))

        take0 shouldBe a[Vector[_]]
        take0 shouldBe Vector.empty

        take100 shouldBe a[Vector[_]]
        take100 shouldBe Vector(1, 2, 41, 43)

        takeNeg shouldBe a[Vector[_]]
        takeNeg shouldBe Vector.empty

        drop0 shouldBe a[Vector[_]]
        drop0 shouldBe Vector(1, 2, 41, 43)

        drop100 shouldBe a[Vector[_]]
        drop100 shouldBe Vector.empty

        dropNeg shouldBe a[Vector[_]]
        dropNeg shouldBe Vector(1, 2, 41, 43)

        sliceNormal shouldBe a[Vector[_]]
        sliceNormal shouldBe Vector(2, 41)

        sliceInverted shouldBe a[Vector[_]]
        sliceInverted shouldBe Vector.empty

        sliceOutOfBounds shouldBe a[Vector[_]]
        sliceOutOfBounds shouldBe Vector(1, 2, 41, 43)
      }

      it("handles out-of-bounds take, drop, and slice on List") {
        val l = List(1, 2, 41, 43)

        val take0 = runExpression(NativeCall(stdLib.collections.list.take, Vector(object_(l), int(0))))
        val take100 = runExpression(NativeCall(stdLib.collections.list.take, Vector(object_(l), int(100))))
        val takeNeg = runExpression(NativeCall(stdLib.collections.list.take, Vector(object_(l), int(-5))))

        val drop0 = runExpression(NativeCall(stdLib.collections.list.drop, Vector(object_(l), int(0))))
        val drop100 = runExpression(NativeCall(stdLib.collections.list.drop, Vector(object_(l), int(100))))
        val dropNeg = runExpression(NativeCall(stdLib.collections.list.drop, Vector(object_(l), int(-5))))

        val sliceNormal = runExpression(NativeCall(stdLib.collections.list.slice, Vector(object_(l), int(1), int(3))))
        val sliceInverted = runExpression(NativeCall(stdLib.collections.list.slice, Vector(object_(l), int(3), int(1))))
        val sliceOutOfBounds = runExpression(NativeCall(stdLib.collections.list.slice, Vector(object_(l), int(-2), int(10))))

        take0 shouldBe a[List[_]]
        take0 shouldBe Nil

        take100 shouldBe a[List[_]]
        take100 shouldBe List(1, 2, 41, 43)

        takeNeg shouldBe a[List[_]]
        takeNeg shouldBe Nil

        drop0 shouldBe a[List[_]]
        drop0 shouldBe List(1, 2, 41, 43)

        drop100 shouldBe a[List[_]]
        drop100 shouldBe Nil

        dropNeg shouldBe a[List[_]]
        dropNeg shouldBe List(1, 2, 41, 43)

        sliceNormal shouldBe a[List[_]]
        sliceNormal shouldBe List(2, 41)

        sliceInverted shouldBe a[List[_]]
        sliceInverted shouldBe Nil

        sliceOutOfBounds shouldBe a[List[_]]
        sliceOutOfBounds shouldBe List(1, 2, 41, 43)
      }

      it("handles splitAt, partition, and span across boundary conditions on Vector") {
        val v = Vector(1, 2, 41, 43)
        val gt10 = makeIntPredicateLambda(p => NativeCall(stdLib.comparison.int.gt.int, Vector(p, int(10))))
        val gt100 = makeIntPredicateLambda(p => NativeCall(stdLib.comparison.int.gt.int, Vector(p, int(100))))
        val lt10 = makeIntPredicateLambda(p => NativeCall(stdLib.comparison.int.lt.int, Vector(p, int(10))))

        val split0 = runExpression(NativeCall(stdLib.collections.vector.splitAt, Vector(object_(v), int(0))))
        val split2 = runExpression(NativeCall(stdLib.collections.vector.splitAt, Vector(object_(v), int(2))))
        val split100 = runExpression(NativeCall(stdLib.collections.vector.splitAt, Vector(object_(v), int(100))))

        val partGt10 = runExpression(NativeCall(stdLib.collections.vector.partition, Vector(object_(v), gt10)))
        val partGt100 = runExpression(NativeCall(stdLib.collections.vector.partition, Vector(object_(v), gt100)))

        val spanLt10 = runExpression(NativeCall(stdLib.collections.vector.span, Vector(object_(v), lt10)))
        val spanGt100 = runExpression(NativeCall(stdLib.collections.vector.span, Vector(object_(v), gt100)))

        split0 shouldBe ((Vector.empty, Vector(1, 2, 41, 43)))
        split2 shouldBe ((Vector(1, 2), Vector(41, 43)))
        split100 shouldBe ((Vector(1, 2, 41, 43), Vector.empty))

        partGt10 shouldBe ((Vector(41, 43), Vector(1, 2)))
        partGt100 shouldBe ((Vector.empty, Vector(1, 2, 41, 43)))

        spanLt10 shouldBe ((Vector(1, 2), Vector(41, 43)))
        spanGt100 shouldBe ((Vector.empty, Vector(1, 2, 41, 43)))
      }

      it("handles splitAt, partition, and span across boundary conditions on List") {
        val l = List(1, 2, 41, 43)
        val gt10 = makeIntPredicateLambda(p => NativeCall(stdLib.comparison.int.gt.int, Vector(p, int(10))))
        val gt100 = makeIntPredicateLambda(p => NativeCall(stdLib.comparison.int.gt.int, Vector(p, int(100))))
        val lt10 = makeIntPredicateLambda(p => NativeCall(stdLib.comparison.int.lt.int, Vector(p, int(10))))

        val split0 = runExpression(NativeCall(stdLib.collections.list.splitAt, Vector(object_(l), int(0))))
        val split2 = runExpression(NativeCall(stdLib.collections.list.splitAt, Vector(object_(l), int(2))))
        val split100 = runExpression(NativeCall(stdLib.collections.list.splitAt, Vector(object_(l), int(100))))

        val partGt10 = runExpression(NativeCall(stdLib.collections.list.partition, Vector(object_(l), gt10)))
        val partGt100 = runExpression(NativeCall(stdLib.collections.list.partition, Vector(object_(l), gt100)))

        val spanLt10 = runExpression(NativeCall(stdLib.collections.list.span, Vector(object_(l), lt10)))
        val spanGt100 = runExpression(NativeCall(stdLib.collections.list.span, Vector(object_(l), gt100)))

        split0 shouldBe ((Nil, List(1, 2, 41, 43)))
        split2 shouldBe ((List(1, 2), List(41, 43)))
        split100 shouldBe ((List(1, 2, 41, 43), Nil))

        partGt10 shouldBe ((List(41, 43), List(1, 2)))
        partGt100 shouldBe ((Nil, List(1, 2, 41, 43)))

        spanLt10 shouldBe ((List(1, 2), List(41, 43)))
        spanGt100 shouldBe ((Nil, List(1, 2, 41, 43)))
      }

      it("handles empty collections gracefully across all operations") {
        val emptyVec = Vector.empty[Int]
        val eq41 = makeIntPredicateLambda(p => NativeCall(stdLib.equality.int.eq.int, Vector(p, int(41))))
        val addOp = makeIntIntToIntLambda((acc, el) => NativeCall(stdLib.arithmetic.int.add.int, Vector(acc, el)))
        val incOp = makeIntToIntLambda(p => NativeCall(stdLib.arithmetic.int.add.int, Vector(p, int(1))))

        runExpression(NativeCall(stdLib.collections.vector.isEmpty, Vector(object_(emptyVec)))) shouldBe true
        runExpression(NativeCall(stdLib.collections.vector.nonEmpty, Vector(object_(emptyVec)))) shouldBe false
        runExpression(NativeCall(stdLib.collections.vector.size, Vector(object_(emptyVec)))) shouldBe 0
        runExpression(NativeCall(stdLib.collections.vector.headOption, Vector(object_(emptyVec)))) shouldBe None
        runExpression(NativeCall(stdLib.collections.vector.lastOption, Vector(object_(emptyVec)))) shouldBe None
        runExpression(NativeCall(stdLib.collections.vector.take, Vector(object_(emptyVec), int(5)))) shouldBe Vector.empty
        runExpression(NativeCall(stdLib.collections.vector.drop, Vector(object_(emptyVec), int(5)))) shouldBe Vector.empty
        runExpression(NativeCall(stdLib.collections.vector.slice, Vector(object_(emptyVec), int(1), int(3)))) shouldBe Vector.empty
        runExpression(NativeCall(stdLib.collections.vector.foldLeft, Vector(object_(emptyVec), int(41), addOp))) shouldBe 41
        runExpression(NativeCall(stdLib.collections.vector.reduceLeftOption, Vector(object_(emptyVec), addOp))) shouldBe None
        runExpression(NativeCall(stdLib.collections.vector.find, Vector(object_(emptyVec), eq41))) shouldBe None
        runExpression(NativeCall(stdLib.collections.vector.exists, Vector(object_(emptyVec), eq41))) shouldBe false
        runExpression(NativeCall(stdLib.collections.vector.forall, Vector(object_(emptyVec), eq41))) shouldBe true
        runExpression(NativeCall(stdLib.collections.vector.count, Vector(object_(emptyVec), eq41))) shouldBe 0
        runExpression(NativeCall(stdLib.collections.vector.mkStringSep, Vector(object_(emptyVec), string(",")))) shouldBe ""
        runExpression(NativeCall(stdLib.collections.vector.map, Vector(object_(emptyVec), incOp))) shouldBe Vector.empty
        runExpression(NativeCall(stdLib.collections.vector.filter, Vector(object_(emptyVec), eq41))) shouldBe Vector.empty
      }
    }

    describe("Higher-Order State Machines & Combining") {

      it("evaluates scanLeft with multiple parameter groups on Vector and List") {
        val v = Vector(1, 2, 3)
        val l = List(1, 2, 3)
        val addOp = makeIntIntToIntLambda((acc, el) => NativeCall(stdLib.arithmetic.int.add.int, Vector(acc, el)))

        val vScan = runExpression(NativeCall(stdLib.collections.vector.scanLeft, Vector(object_(v), int(41), addOp)))
        vScan shouldBe a[Vector[_]]
        vScan shouldBe Vector(41, 42, 44, 47)

        val lScan = runExpression(NativeCall(stdLib.collections.list.scanLeft, Vector(object_(l), int(41), addOp)))
        lScan shouldBe a[List[_]]
        lScan shouldBe List(41, 42, 44, 47)
      }

      it("evaluates takeWhile and dropWhile predicates") {
        val v = Vector(1, 3, 5, 41, 2, 4)
        val l = List(1, 3, 5, 41, 2, 4)
        val isOdd = makeIntPredicateLambda(p =>
          NativeCall(stdLib.equality.int.neq.int, Vector(
            NativeCall(stdLib.arithmetic.int.modulo.int, Vector(p, int(2))),
            int(0)
          ))
        )

        val vTakeWhile = runExpression(NativeCall(stdLib.collections.vector.takeWhile, Vector(object_(v), isOdd)))
        val vDropWhile = runExpression(NativeCall(stdLib.collections.vector.dropWhile, Vector(object_(v), isOdd)))
        vTakeWhile shouldBe Vector(1, 3, 5, 41)
        vDropWhile shouldBe Vector(2, 4)

        val lTakeWhile = runExpression(NativeCall(stdLib.collections.list.takeWhile, Vector(object_(l), isOdd)))
        val lDropWhile = runExpression(NativeCall(stdLib.collections.list.dropWhile, Vector(object_(l), isOdd)))
        lTakeWhile shouldBe List(1, 3, 5, 41)
        lDropWhile shouldBe List(2, 4)
      }

      it("evaluates zip, zipWithIndex, and concat") {
        val v1 = Vector(1, 2, 41)
        val v2 = Vector("a", "b", "c")

        val zipped = runExpression(NativeCall(stdLib.collections.vector.zip, Vector(object_(v1), object_(v2))))
        zipped shouldBe a[Vector[_]]
        zipped shouldBe Vector((1, "a"), (2, "b"), (41, "c"))

        val zippedWithIdx = runExpression(NativeCall(stdLib.collections.vector.zipWithIndex, Vector(object_(v1))))
        zippedWithIdx shouldBe a[Vector[_]]
        zippedWithIdx shouldBe Vector((1, 0), (2, 1), (41, 2))

        val concatenated = runExpression(NativeCall(stdLib.collections.vector.concat, Vector(object_(v1), object_(Vector(43, 47)))))
        concatenated shouldBe a[Vector[_]]
        concatenated shouldBe Vector(1, 2, 41, 43, 47)
      }

      it("preserves dynamic host collection type across chained pipelines on Iterable references") {
        val itCol: Iterable[Int] = Vector(1, 2, 3, 41, 43)
        val gt2 = makeIntPredicateLambda(p => NativeCall(stdLib.comparison.int.gt.int, Vector(p, int(2))))
        val doubleOp = makeIntToIntLambda(p => NativeCall(stdLib.arithmetic.int.multiply.int, Vector(p, int(2))))
        val addOp = makeIntIntToIntLambda((acc, el) => NativeCall(stdLib.arithmetic.int.add.int, Vector(acc, el)))

        val stage1 = runExpression(NativeCall(stdLib.collections.iterable.filter, Vector(object_(itCol), gt2)))
        stage1 shouldBe a[Vector[_]]
        stage1 shouldBe Vector(3, 41, 43)

        val stage2 = runExpression(NativeCall(stdLib.collections.iterable.map, Vector(object_(stage1.asInstanceOf[AnyRef]), doubleOp)))
        stage2 shouldBe a[Vector[_]]
        stage2 shouldBe Vector(6, 82, 86)

        val stage3 = runExpression(NativeCall(stdLib.collections.iterable.take, Vector(object_(stage2.asInstanceOf[AnyRef]), int(2))))
        stage3 shouldBe a[Vector[_]]
        stage3 shouldBe Vector(6, 82)

        val sum = runExpression(NativeCall(stdLib.collections.iterable.foldLeft, Vector(object_(stage3.asInstanceOf[AnyRef]), int(0), addOp)))
        sum shouldBe 88
      }
    }
  }
}
