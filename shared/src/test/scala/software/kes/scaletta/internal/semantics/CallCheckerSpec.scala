package software.kes.scaletta.internal.semantics

import org.scalatest.funspec.AnyFunSpec
import org.scalatest.matchers.should.Matchers
import software.kes.scaletta.api._
import software.kes.scaletta.internal.ast._
import software.kes.scaletta.internal.runtime.CoreTypes

final class CallCheckerSpec extends AnyFunSpec with Matchers with SemanticsTestFixture {

  private def matchingSpans(result: TypeCheckingResult, predicate: SemanticError => Boolean): Vector[(Int, Int)] =
    result.errors.foldLeft(Vector.empty[(Int, Int)]) { (spans, pos) =>
      if (predicate(pos.value)) spans :+ pos.positionTuple else spans
    }

  describe("CallChecker") {
    describe("arithmetic and method overloads") {
      it("resolves infix arithmetic operators to MethodCall") {
        val attributed = typeCheck("41 + 43").shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
        attributed.value match {
          case TypedPhase.Call.Infix(left, op, _, right) =>
            left.properType shouldBe CoreTypes.IntT
            right.properType shouldBe CoreTypes.IntT
            op.value shouldBe a[TypedInfo.MethodCall]
          case other => fail(s"Expected Infix Call, got $other")
        }
      }

      it("resolves comparison operators returning Boolean") {
        val attributed = typeCheck("41 < 43").shouldSucceed
        attributed.properType shouldBe CoreTypes.BooleanT
      }

      it("records SemanticError on incompatible method arguments") {
        typeCheck("41 + \"invalid\"") should haveErrorOfType[SemanticError.NoSuchMethod]
      }
    }

    describe("right-associative and left-associative sequence infix operators") {
      it("resolves right-associative infix operator +: with right receiver and left argument") {
        val attributed = typeCheckHof("41 +: sampleVectorInt()").shouldSucceed
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        attributed.properType shouldBe expectedVecInt
        attributed.value match {
          case TypedPhase.Call.Infix(left, op, _, right) =>
            left.properType shouldBe CoreTypes.IntT
            right.properType shouldBe expectedVecInt
            op.value shouldBe a[TypedInfo.MethodCall]
          case other => fail(s"Expected Infix Call, got $other")
        }
      }

      it("resolves right-associative infix operator :: with right receiver and left argument") {
        val attributed = typeCheckHof("41 :: sampleListInt()").shouldSucceed
        val expectedListInt = TypeApplier.fromNode(hofFixture.listT).applyAll(CoreTypes.IntT)
        attributed.properType shouldBe expectedListInt
      }

      it("resolves right-associative infix operator :: on Nil receiver") {
        val attributed = typeCheckHof("41 :: Nil").shouldSucceed
        val expectedListInt = TypeApplier.fromNode(hofFixture.listT).applyAll(CoreTypes.IntT)
        attributed.properType shouldBe expectedListInt
      }

      it("resolves chained right-associative infix operator :: on Nil") {
        val attributed = typeCheckHof("41 :: 43 :: 47 :: Nil").shouldSucceed
        val expectedListInt = TypeApplier.fromNode(hofFixture.listT).applyAll(CoreTypes.IntT)
        attributed.properType shouldBe expectedListInt
      }

      it("resolves right-associative infix operator ::: with right receiver and left argument") {
        val attributed = typeCheckHof("sampleListInt() ::: sampleListInt()").shouldSucceed
        val expectedListInt = TypeApplier.fromNode(hofFixture.listT).applyAll(CoreTypes.IntT)
        attributed.properType shouldBe expectedListInt
      }

      it("resolves right-associative infix operator ::: on Nil receiver") {
        val attributed = typeCheckHof("sampleListInt() ::: Nil").shouldSucceed
        val expectedListInt = TypeApplier.fromNode(hofFixture.listT).applyAll(CoreTypes.IntT)
        attributed.properType shouldBe expectedListInt
      }

      it("resolves right-associative infix operator ::: with Nil on left and List on right") {
        val attributed = typeCheckHof("Nil ::: sampleListInt()").shouldSucceed
        val expectedListInt = TypeApplier.fromNode(hofFixture.listT).applyAll(CoreTypes.IntT)
        attributed.properType shouldBe expectedListInt
      }

      it("widens collection element type to LUB for numeric types in right-associative infix operator +:") {
        val attributed = typeCheckHof("2.5 +: sampleVectorInt()").shouldSucceed
        val expectedVecDouble = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.DoubleT)
        attributed.properType shouldBe expectedVecDouble
      }

      it("widens collection element type for unrelated types in right-associative infix operator ::") {
        val attributed = typeCheckHof("\"scaletta\" :: sampleListInt()").shouldSucceed
        val expectedListStr = TypeApplier.fromNode(hofFixture.listT).applyAll(CoreTypes.StringT)
        attributed.properType shouldBe expectedListStr
      }

      it("supports ascription to List[Any] when prepending unrelated types with ::") {
        val attributed = typeCheckHof("(\"scaletta\" :: sampleListInt()): List[Any]").shouldSucceed
        val expectedListAny = TypeApplier.fromNode(hofFixture.listT).applyAll(CoreTypes.AnyT)
        attributed.properType shouldBe expectedListAny
      }

      it("records SemanticError.NoSuchMethod when colon-ending operator is invoked on invalid receiver") {
        typeCheckHof("41 :: 43") should haveErrorOfType[SemanticError.NoSuchMethod]
      }

      it("records SemanticError.NoSuchMethod when colon-ending operator does not exist on receiver") {
        typeCheckHof("41 ::: sampleVectorInt()") should haveErrorOfType[SemanticError.NoSuchMethod]
      }

      it("resolves explicit :: method call on Nil") {
        val attributed = typeCheckHof("Nil.::(41)").shouldSucceed
        val expectedListInt = TypeApplier.fromNode(hofFixture.listT).applyAll(CoreTypes.IntT)
        attributed.properType shouldBe expectedListInt
      }

      it("resolves explicit ::: method call on Nil") {
        val attributed = typeCheckHof("Nil.:::(sampleListInt())").shouldSucceed
        val expectedListInt = TypeApplier.fromNode(hofFixture.listT).applyAll(CoreTypes.IntT)
        attributed.properType shouldBe expectedListInt
      }

      it("resolves left-associative infix operator :+ with left receiver and right argument") {
        val attributed = typeCheckHof("sampleVectorInt() :+ 41").shouldSucceed
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        attributed.properType shouldBe expectedVecInt
      }

      it("resolves infix operator ++ with left receiver and right argument") {
        val attributed = typeCheckHof("sampleVectorInt() ++ sampleVectorInt()").shouldSucceed
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        attributed.properType shouldBe expectedVecInt
      }
    }

    describe("bidirectional type flow for closures") {
      it("infers parameter and return types for unannotated receiver lambda (Some(41).map(x => x + 2))") {
        val attributed = typeCheckHof("Some(41).map(x => x + 2)").shouldSucceed
        val expectedOptInt = TypeApplier.fromNode(hofFixture.optionT).applyAll(CoreTypes.IntT)
        attributed.properType shouldBe expectedOptInt
        assertNoTypeVariables(attributed)
      }

      it("infers chained higher-order invocations (Vector(\"41\", \"43\").map(s => s.length).filter(n => n > 1))") {
        val attributed = typeCheckHof("Vector(\"41\", \"43\").map(s => s.length).filter(n => n > 1)").shouldSucceed
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        attributed.properType shouldBe expectedVecInt
        assertNoTypeVariables(attributed)
      }

      it("infers multi-parameter closures in curried methods (Vector(41, 43).foldLeft(0)((acc, el) => acc + el))") {
        val attributed = typeCheckHof("Vector(41, 43).foldLeft(0)((acc, el) => acc + el)").shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
        assertNoTypeVariables(attributed)
      }

      it("supports explicit parameter ascriptions aligning with expected types (Some(41).map((x: Int) => x.toString))") {
        val attributed = typeCheckHof("Some(41).map((x: Int) => x.toString)").shouldSucceed
        val expectedOptStr = TypeApplier.fromNode(hofFixture.optionT).applyAll(CoreTypes.StringT)
        attributed.properType shouldBe expectedOptStr
        assertNoTypeVariables(attributed)
      }

      it("records SemanticError.TypeMismatch when closure return type does not match expected result type") {
        typeCheckHof("Vector(41, 43).filter(x => \"invalid\")") should haveErrorOfType[SemanticError.TypeMismatch]
      }

      it("preserves monomorphic fast-path and standard diagnostic behavior for ground call sites") {
        val attrAdd = typeCheckHof("41 + 43").shouldSucceed
        attrAdd.properType shouldBe CoreTypes.IntT
        assertNoTypeVariables(attrAdd)

        val attrComp = typeCheckHof("41 < 43").shouldSucceed
        attrComp.properType shouldBe CoreTypes.BooleanT
        assertNoTypeVariables(attrComp)

        typeCheckHof("41 + \"invalid\"") should haveErrorOfType[SemanticError.NoSuchMethod]
      }

      it("infers single generator comprehension with map") {
        val attributed = typeCheckHof("for { x <- Some(41) } yield x + 41").shouldSucceed
        val expectedOptInt = TypeApplier.fromNode(hofFixture.optionT).applyAll(CoreTypes.IntT)
        attributed.properType shouldBe expectedOptInt
        assertNoTypeVariables(attributed)
      }

      it("infers multi-generator Option comprehension with flatMap and map") {
        val attributed = typeCheckHof("for { a <- Some(41); b <- Some(43) } yield a + b").shouldSucceed
        val expectedOptInt = TypeApplier.fromNode(hofFixture.optionT).applyAll(CoreTypes.IntT)
        attributed.properType shouldBe expectedOptInt
        assertNoTypeVariables(attributed)
      }

      it("infers multi-stage Option pipeline with filter map and getOrElse") {
        val attributed = typeCheckHof("Some(41).filter(x => x > 0).map(x => x.toString).getOrElse(\"fallback\")").shouldSucceed
        attributed.properType shouldBe CoreTypes.StringT
        assertNoTypeVariables(attributed)
      }

      it("infers multi-stage Vector pipeline with map filter and foldLeft") {
        val attributed = typeCheckHof("Vector(\"41\", \"43\", \"47\").map(s => s.length).filter(len => len > 1).foldLeft(0)((acc, n) => acc + n)").shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
        assertNoTypeVariables(attributed)
      }

      it("infers Map get and transformation pipeline") {
        val attributed = typeCheckHof("sampleMap().get(\"key\").map(v => v + 1)").shouldSucceed
        val expectedOptInt = TypeApplier.fromNode(hofFixture.optionT).applyAll(CoreTypes.IntT)
        attributed.properType shouldBe expectedOptInt
        assertNoTypeVariables(attributed)
      }

      it("infers multi-generator Vector comprehension with filter guards") {
        val attributed = typeCheckHof(
          """for {
            |  x <- Vector(41, 43, 47)
            |  if x > 41
            |  y <- Vector(53, 59)
            |  if y > x
            |} yield (x, y)""".stripMargin
        ).shouldSucceed
        val tupleT = Type.tuple(CoreTypes.IntT, CoreTypes.IntT)
        val expectedVecTuple = TypeApplier.fromNode(hofFixture.vectorT).applyAll(tupleT)
        attributed.properType shouldBe expectedVecTuple
        assertNoTypeVariables(attributed)
      }

      it("propagates expected function type into conditional passed as method argument") {
        val attributed = typeCheckHof("Some(41).map(if (true) x => x + 1 else x => x + 2)").shouldSucceed
        val expectedOptInt = TypeApplier.fromNode(hofFixture.optionT).applyAll(CoreTypes.IntT)
        attributed.properType shouldBe expectedOptInt
        assertNoTypeVariables(attributed)
      }

      it("propagates expected function type into block passed as method argument") {
        val attributed = typeCheckHof("Some(41).map({ val y = 2; x => x + y })").shouldSucceed
        val expectedOptInt = TypeApplier.fromNode(hofFixture.optionT).applyAll(CoreTypes.IntT)
        attributed.properType shouldBe expectedOptInt
        assertNoTypeVariables(attributed)
      }

      it("propagates expected function type into match expression passed as method argument") {
        val attributed = typeCheckHof(
          """Some(41).map(41 match {
            |  case 41 => x => x + 1
            |  case _ => x => x + 2
            |})""".stripMargin
        ).shouldSucceed
        val expectedOptInt = TypeApplier.fromNode(hofFixture.optionT).applyAll(CoreTypes.IntT)
        attributed.properType shouldBe expectedOptInt
        assertNoTypeVariables(attributed)
      }

      it("propagates expected function type into higher-order function value call") {
        val attributed = typeCheckHof("{ val applyFn: (Int => Int) => Int = f => f(41); applyFn(x => x + 2) }").shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("reports LambdaArityMismatch when method argument lambda has incorrect parameter count") {
        typeCheckHof("Some(41).map((x, y) => x + y)") should haveErrorOfType[SemanticError.LambdaArityMismatch]
      }
    }

    describe("explicit type arguments on native calls") {
      it("resolves static factory with explicit type arguments (Vector.empty[Int]())") {
        val attributed = typeCheckHof("Vector.empty[Int]()").shouldSucceed
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        attributed.properType shouldBe expectedVecInt
        assertNoTypeVariables(attributed)
      }

      it("resolves static factory with explicit type arguments without parens (Vector.empty[Int])") {
        val attributed = typeCheckHof("Vector.empty[Int]").shouldSucceed
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        attributed.properType shouldBe expectedVecInt
        assertNoTypeVariables(attributed)
      }

      it("resolves root function with explicit type arguments (emptyVector[String]())") {
        val attributed = typeCheckHof("emptyVector[String]()").shouldSucceed
        val expectedVecStr = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.StringT)
        attributed.properType shouldBe expectedVecStr
        assertNoTypeVariables(attributed)
      }

      it("resolves root function with explicit type arguments without parens (emptyVector[String])") {
        val attributed = typeCheckHof("emptyVector[String]").shouldSucceed
        val expectedVecStr = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.StringT)
        attributed.properType shouldBe expectedVecStr
        assertNoTypeVariables(attributed)
      }

      it("resolves multiple explicit type arguments (invariantFactory[String, Int]())") {
        val attributed = typeCheckHof("invariantFactory[String, Int]()").shouldSucceed
        val expectedMap = TypeApplier.fromNode(hofFixture.mapT).applyAll(CoreTypes.StringT, CoreTypes.IntT)
        attributed.properType shouldBe expectedMap
        assertNoTypeVariables(attributed)
      }

      it("resolves multiple explicit type arguments without parens (invariantFactory[String, Int])") {
        val attributed = typeCheckHof("invariantFactory[String, Int]").shouldSucceed
        val expectedMap = TypeApplier.fromNode(hofFixture.mapT).applyAll(CoreTypes.StringT, CoreTypes.IntT)
        attributed.properType shouldBe expectedMap
        assertNoTypeVariables(attributed)
      }

      it("resolves complex applied types as arguments (emptyVector[Option[Int]]())") {
        val attributed = typeCheckHof("emptyVector[Option[Int]]()").shouldSucceed
        val expectedOptInt = TypeApplier.fromNode(hofFixture.optionT).applyAll(CoreTypes.IntT)
        val expectedVecOptInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(expectedOptInt)
        attributed.properType shouldBe expectedVecOptInt
        assertNoTypeVariables(attributed)
      }

      it("resolves instance method with explicit type arguments (opt.getOrElseWidened[Any](43))") {
        val attributed = typeCheckHof("Some(41).getOrElseWidened[Any](\"fallback\")").shouldSucceed
        attributed.properType shouldBe CoreTypes.AnyT
        assertNoTypeVariables(attributed)
      }

      it("resolves multi-parameter-group methods with explicit type arguments (Vector(41, 43).foldLeft[Int]...)") {
        val attributed = typeCheckHof("Vector(41, 43).foldLeft[Int](0)((acc, el) => acc + el)").shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
        assertNoTypeVariables(attributed)
      }

      it("propagates widened accumulator type in multi-parameter-group method (Vector(41, 43).foldLeft[String]... )") {
        val attributed = typeCheckHof("Vector(41, 43).foldLeft[String](\"\")((acc, el) => acc + el.toString)").shouldSucceed
        attributed.properType shouldBe CoreTypes.StringT
        assertNoTypeVariables(attributed)
      }

      it("infers unconstrained type variable from contextual expected return type (val v: Vector[Int] = Vector.empty())") {
        val attributed = typeCheckHof("{ val v: Vector[Int] = Vector.empty(); v }").shouldSucceed
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        attributed.properType shouldBe expectedVecInt
        assertNoTypeVariables(attributed)
      }

      it("infers unconstrained type variable from contextual expected type for root functions") {
        val attributed = typeCheckHof("{ val v: Vector[String] = emptyVector(); v }").shouldSucceed
        val expectedVecStr = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.StringT)
        attributed.properType shouldBe expectedVecStr
        assertNoTypeVariables(attributed)
      }

      it("infers invariant type parameters when contextual expected type is available") {
        val attributed = typeCheckHof("{ val m: Map[String, Int] = invariantFactory(); m }").shouldSucceed
        val expectedMap = TypeApplier.fromNode(hofFixture.mapT).applyAll(CoreTypes.StringT, CoreTypes.IntT)
        attributed.properType shouldBe expectedMap
        assertNoTypeVariables(attributed)
      }

      it("grounds unconstrained covariant type parameter to Nothing when no context is provided") {
        val attributed = typeCheckHof("{ val v = Vector.empty(); v }").shouldSucceed
        val expectedVecNothing = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.NothingT)
        attributed.properType shouldBe expectedVecNothing
        assertNoTypeVariables(attributed)
      }

      it("reports TypeArgumentArityMismatch when supplied type argument count exceeds candidate") {
        typeCheckHof("Vector.empty[Int, String]()") should haveErrorOfType[SemanticError.TypeArgumentArityMismatch]
      }

      it("reports TypeArgumentArityMismatch when supplied type argument count is fewer than candidate") {
        typeCheckHof("invariantFactory[String]()") should haveErrorOfType[SemanticError.TypeArgumentArityMismatch]
      }

      it("reports TypeResolution error for unresolvable type in type argument") {
        typeCheckHof("Vector.empty[NonExistentType]()") should haveErrorOfType[SemanticError.TypeResolution]
      }

      it("reports error when value arguments conflict with explicit type argument") {
        val res = typeCheckHof("Vector(41, 43).foldLeft[Int](\"invalid\")((acc, el) => acc + el)")
        res.shouldFail
      }

      it("reports UnresolvedTypeParameter when an invariant type parameter cannot be inferred without context") {
        typeCheckHof("{ val m = invariantFactory(); m }") should haveErrorOfType[SemanticError.UnresolvedTypeParameter]
      }
    }

    describe("polymorphic variadics and splat unification") {
      it("infers least upper bound with numeric widening for heterogeneous arguments") {
        val attributed = typeCheckHof("variadicVector(41, 2.5, 43)").shouldSucceed
        val expectedVecDouble = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.DoubleT)
        attributed.properType shouldBe expectedVecDouble
        assertNoTypeVariables(attributed)
      }

      it("infers common supertype Any for heterogeneous mixed types") {
        val attributed = typeCheckHof("variadicVector(\"scaletta\", 41)").shouldSucceed
        val expectedVecAny = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.AnyT)
        attributed.properType shouldBe expectedVecAny
        assertNoTypeVariables(attributed)
      }

      it("infers exact element type for homogeneous variadic calls") {
        val attributed = typeCheckHof("variadicVector(41, 43, 47)").shouldSucceed
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        attributed.properType shouldBe expectedVecInt
        assertNoTypeVariables(attributed)
      }

      it("grounds empty variadic calls via contextual type") {
        val attributed = typeCheckHof("{ val v: Vector[Int] = variadicVector(); v }").shouldSucceed
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        attributed.properType shouldBe expectedVecInt
        assertNoTypeVariables(attributed)
      }

      it("grounds empty variadic calls to Nothing without contextual type") {
        val attributed = typeCheckHof("{ val v = variadicVector(); v }").shouldSucceed
        val expectedVecNothing = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.NothingT)
        attributed.properType shouldBe expectedVecNothing
        assertNoTypeVariables(attributed)
      }

      it("deconstructs splatted collection argument to match variadic parameter") {
        val attributed = typeCheckHof("{ val xs = sampleVectorInt(); variadicVector(xs: _*) }").shouldSucceed
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        attributed.properType shouldBe expectedVecInt
        assertNoTypeVariables(attributed)
      }

      it("deconstructs splatted List and Seq arguments to match variadic parameter") {
        val attrList = typeCheckHof("{ val xs = sampleListInt(); variadicVector(xs: _*) }").shouldSucceed
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        attrList.properType shouldBe expectedVecInt
        assertNoTypeVariables(attrList)
      }

      it("deconstructs splatted Nil argument to match variadic parameter") {
        val attributed = typeCheckHof("{ val xs = sampleNil(); variadicVector(xs: _*) }").shouldSucceed
        val expectedVecNothing = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.NothingT)
        attributed.properType shouldBe expectedVecNothing
        assertNoTypeVariables(attributed)
      }

      it("deconstructs splatted collection in multi-argument variadic functions") {
        val attributed = typeCheckHof("{ val list1 = sampleVectorInt(); val list2 = sampleVectorInt(); concat(list1, list2: _*) }").shouldSucceed
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        attributed.properType shouldBe expectedVecInt
        assertNoTypeVariables(attributed)
      }

      it("reports SplatNonCollection diagnostic when splatting non-collection types") {
        typeCheckHof("{ val x = 41; variadicVector(x: _*) }") should haveErrorOfType[SemanticError.SplatNonCollection]
      }

      it("reports SplatNonCollection diagnostic when splatting non-Seq types such as Option, Map, or Set") {
        typeCheckHof("{ val opt = Some(41); variadicVector(opt: _*) }") should haveErrorOfType[SemanticError.SplatNonCollection]
        typeCheckHof("{ val m = sampleMap(); variadicVector(m: _*) }") should haveErrorOfType[SemanticError.SplatNonCollection]
        typeCheckHof("{ val s = sampleSetInt(); variadicVector(s: _*) }") should haveErrorOfType[SemanticError.SplatNonCollection]
      }

      it("reports NoSuchFunction when splat is applied to non-variadic function parameter") {
        typeCheckHof("{ val xs = sampleVectorInt(); fixedFunc(xs: _*) }") should haveErrorOfType[SemanticError.NoSuchFunction]
      }
    }

    describe("sequence splatting and variadic call resolution") {
      describe("native / host variadic functions with splats") {
        it("succeeds when calling host variadic function with splatted Vector[Int]") {
          val attributed = typeCheckHof("{ val xs = sampleVectorInt(); variadicVector(xs: _*) }").shouldSucceed
          val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
          attributed.properType shouldBe expectedVecInt
          assertNoTypeVariables(attributed)
        }

        it("succeeds when calling host variadic function with splatted List[String]") {
          val attributed = typeCheckHof("{ val xs = sampleListString(); variadicVector(xs: _*) }").shouldSucceed
          val expectedVecString = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.StringT)
          attributed.properType shouldBe expectedVecString
          assertNoTypeVariables(attributed)
        }

        it("succeeds when calling host variadic function with mixed positional and splatted arguments") {
          val attributed = typeCheckHof("{ val vec = sampleVectorInt(); concat(vec, vec: _*) }").shouldSucceed
          val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
          attributed.properType shouldBe expectedVecInt
          assertNoTypeVariables(attributed)
        }
      }

      describe("local function calls with splats") {
        it("succeeds when calling local def with splatted collection") {
          val attributed = typeCheckHof("{ def sum(xs: Int*): Int = 41; sum(sampleVectorInt(): _*) }").shouldSucceed
          attributed.properType shouldBe CoreTypes.IntT
          assertNoTypeVariables(attributed)
        }

        it("succeeds when calling local def with mixed positional and splatted arguments") {
          val attributed = typeCheckHof("{ def formatList(prefix: String, xs: Int*): String = prefix; formatList(\"items\", sampleVectorInt(): _*) }").shouldSucceed
          attributed.properType shouldBe CoreTypes.StringT
          assertNoTypeVariables(attributed)
        }
      }

      describe("non-collection splat expression errors") {
        it("reports SplatNonCollection when passing an integer literal as splat") {
          typeCheckHof("variadicVector(41: _*)") should haveErrorOfType[SemanticError.SplatNonCollection]
        }

        it("reports SplatNonCollection when passing a boolean literal as splat") {
          typeCheckHof("variadicVector(true: _*)") should haveErrorOfType[SemanticError.SplatNonCollection]
        }

        it("reports SplatNonCollection when passing a string literal as splat") {
          typeCheckHof("variadicVector(\"hello\": _*)") should haveErrorOfType[SemanticError.SplatNonCollection]
        }
      }

      describe("element type mismatch errors") {
        it("reports TypeMismatch when passing Seq[String] to a local function expecting Int* via splat") {
          typeCheckHof("{ def sum(xs: Int*): Int = 41; sum(sampleVectorString(): _*) }") should haveErrorOfType[SemanticError.TypeMismatch]
        }

        it("reports TypeMismatch when passing Seq[String] to a local function with fixed and variadic parameters via splat") {
          typeCheckHof("{ def formatList(prefix: Int, xs: Int*): Int = prefix; formatList(41, sampleVectorString(): _*) }") should haveErrorOfType[SemanticError.TypeMismatch]
        }

        it("reports NoSuchFunction when passing Seq[String] to an overloaded host function expecting Int* via splat") {
          typeCheckHof("{ val ss = sampleVectorString(); concat(sampleVectorInt(), ss: _*) }") should haveErrorOfType[SemanticError.NoSuchFunction]
        }
      }

      describe("non-variadic target rejection") {
        it("reports NoSuchFunction when passing splat argument to a non-variadic local function") {
          typeCheckHof("{ def g(x: Int, y: Int): Int = x + y; g(sampleVectorInt(): _*) }") should haveErrorOfType[SemanticError.NoSuchFunction]
        }

        it("reports NoSuchFunction when passing splat argument to a non-variadic host function") {
          typeCheckHof("{ val xs = sampleVectorInt(); fixedFunc(xs: _*) }") should haveErrorOfType[SemanticError.NoSuchFunction]
        }

        it("reports NoSuchMethod when passing splat argument to a non-variadic method") {
          typeCheckHof("{ val x = 41; x.toString(sampleVectorInt(): _*) }") should haveErrorOfType[SemanticError.NoSuchMethod]
          typeCheckHof("{ val xs = sampleVectorInt(); 41.+(xs: _*) }") should haveErrorOfType[SemanticError.NoSuchMethod]
        }
      }
    }

    describe("higher-order overload disambiguation") {
      describe("compatible higher-order overloads") {
        it("infers lambda parameter type and resolves to Int => String overload") {
          val attributed = typeCheckHof("hoMatching(x => x.toString)").shouldSucceed
          attributed.properType shouldBe CoreTypes.StringT
          assertNoTypeVariables(attributed)
        }

        it("infers lambda parameter type and resolves to Int => Int overload") {
          val attributed = typeCheckHof("hoMatching(x => x + 1)").shouldSucceed
          attributed.properType shouldBe CoreTypes.IntT
          assertNoTypeVariables(attributed)
        }

        it("resolves instance method call with matching higher-order overloads") {
          val attr1 = typeCheckHof("41.hoMethodMatching(x => x.toString)").shouldSucceed
          attr1.properType shouldBe CoreTypes.StringT
          assertNoTypeVariables(attr1)

          val attr2 = typeCheckHof("41.hoMethodMatching(x => x + 1)").shouldSucceed
          attr2.properType shouldBe CoreTypes.IntT
          assertNoTypeVariables(attr2)
        }
      }

      describe("conflicting higher-order overloads") {
        it("reports AmbiguousCall when unascribed lambda is passed to divergent parameter overloads") {
          typeCheckHof("hoDivergent(x => x.toString)") should haveErrorOfType[SemanticError.AmbiguousCall]
        }

        it("reports AmbiguousCall when unascribed lambda with body operations is passed to divergent parameter overloads") {
          typeCheckHof("hoDivergent(x => x + 1)") should haveErrorOfType[SemanticError.AmbiguousCall]
        }

        it("reports AmbiguousCall on method call when unascribed lambda is passed to divergent parameter overloads") {
          typeCheckHof("41.hoMethodDivergent(x => x.toString)") should haveErrorOfType[SemanticError.AmbiguousCall]
        }

        it("successfully disambiguates when explicit parameter type ascription matches Double") {
          val attributed = typeCheckHof("hoDivergent((x: Double) => x.toString)").shouldSucceed
          attributed.properType shouldBe CoreTypes.DoubleT
          assertNoTypeVariables(attributed)
        }

        it("successfully disambiguates when explicit parameter type ascription matches Int") {
          val attributed = typeCheckHof("hoDivergent((x: Int) => x.toString)").shouldSucceed
          attributed.properType shouldBe CoreTypes.StringT
          assertNoTypeVariables(attributed)
        }

        it("successfully disambiguates method call when explicit parameter type ascription is provided") {
          val attributed = typeCheckHof("41.hoMethodDivergent((x: Double) => x.toString)").shouldSucceed
          attributed.properType shouldBe CoreTypes.DoubleT
          assertNoTypeVariables(attributed)
        }
      }
    }

    describe("Runtime Context Propagation") {
      it("accumulates required runtime context from a single polymorphic function call") {
        val res = typeCheckHof("contextualIdentity(41)")
        res should haveNoErrors
        res.requiredContexts shouldBe Set(RuntimeContextId(1))
        assertGroundTree(res.attributed)
      }

      it("accumulates required runtime context from curried polymorphic function call") {
        val res = typeCheckHof("contextualCurried(41)(\"hello\")")
        res should haveNoErrors
        res.requiredContexts shouldBe Set(RuntimeContextId(3))
        assertGroundTree(res.attributed)
      }

      it("accumulates required runtime context from infix polymorphic call") {
        val res = typeCheckHof("contextualInfix(41, 43)")
        res should haveNoErrors
        res.requiredContexts shouldBe Set(RuntimeContextId(2))
        assertGroundTree(res.attributed)
      }

      it("accumulates union of required runtime contexts across chained and nested polymorphic calls") {
        val res = typeCheckHof(
          """{
            |  val a = contextualIdentity(41)
            |  val b = contextualInfix(a, 43)
            |  contextualCurried(b)("result")
            |}""".stripMargin
        )
        res should haveNoErrors
        res.requiredContexts shouldBe Set(RuntimeContextId(1), RuntimeContextId(2), RuntimeContextId(3))
        assertGroundTree(res.attributed)
      }

      it("accumulates required runtime contexts from contextual calls inside lambda bodies") {
        val res = typeCheckHof("sampleVectorInt.foldLeft(0)((acc, el) => acc + contextualIdentity(el))")
        res should haveNoErrors
        res.requiredContexts shouldBe Set(RuntimeContextId(1))
        assertGroundTree(res.attributed)
      }
    }

    describe("named arguments and default parameter values") {
      describe("success cases") {
        it("aligns mixed positional and named arguments in declaration order") {
          val attributed = typeCheck("{ def greet(prefix: String, name: String): String = prefix; greet(\"Hello\", name = \"World\") }").shouldSucceed
          attributed.properType shouldBe CoreTypes.StringT
          val emittedArgs = attributed.value match {
            case TypedPhase.Block(_, result) =>
              result.value match {
                case TypedPhase.Call.Standard(_, _, args) => args.head.value.arguments
                case other => fail(s"Expected Call.Standard, got $other")
              }
            case other => fail(s"Expected Block, got $other")
          }
          emittedArgs.size shouldBe 2
          emittedArgs(0).value.name shouldBe None
          emittedArgs(0).value.value.value shouldBe TypedPhase.Literal.StringLiteral("Hello")
          emittedArgs(1).value.name match {
            case Some(n) => n.value match {
              case TypedInfo.FieldAccess("name", CoreTypes.StringT) => ()
              case other => fail(s"Expected FieldAccess(name), got $other")
            }
            case None => fail("Expected named argument name")
          }
          emittedArgs(1).value.value.value shouldBe TypedPhase.Literal.StringLiteral("World")
        }

        it("reorders named arguments to formal declaration order while retaining argument names") {
          val attributed = typeCheck("{ def configure(host: String, port: Int, ssl: Boolean): String = host; configure(ssl = true, host = \"localhost\", port = 8080) }").shouldSucceed
          attributed.properType shouldBe CoreTypes.StringT
          val emittedArgs = attributed.value match {
            case TypedPhase.Block(_, result) =>
              result.value match {
                case TypedPhase.Call.Standard(_, _, args) => args.head.value.arguments
                case other => fail(s"Expected Call.Standard, got $other")
              }
            case other => fail(s"Expected Block, got $other")
          }
          emittedArgs.size shouldBe 3
          emittedArgs(0).value.name match {
            case Some(n) => n.value match {
              case TypedInfo.FieldAccess("host", CoreTypes.StringT) => ()
              case other => fail(s"Expected FieldAccess(host), got $other")
            }
            case None => fail("Expected named argument host")
          }
          emittedArgs(0).value.value.value shouldBe TypedPhase.Literal.StringLiteral("localhost")

          emittedArgs(1).value.name match {
            case Some(n) => n.value match {
              case TypedInfo.FieldAccess("port", CoreTypes.IntT) => ()
              case other => fail(s"Expected FieldAccess(port), got $other")
            }
            case None => fail("Expected named argument port")
          }
          emittedArgs(1).value.value.value shouldBe TypedPhase.Literal.IntLiteral(8080)

          emittedArgs(2).value.name match {
            case Some(n) => n.value match {
              case TypedInfo.FieldAccess("ssl", CoreTypes.BooleanT) => ()
              case other => fail(s"Expected FieldAccess(ssl), got $other")
            }
            case None => fail("Expected named argument ssl")
          }
          emittedArgs(2).value.value.value shouldBe TypedPhase.Literal.True()
        }

        it("splices unnamed default expressions for omitted trailing arguments") {
          val attributed = typeCheck("{ def connect(host: String, port: Int = 4141, timeout: Int = 5000): String = host; connect(\"127.0.0.1\") }").shouldSucceed
          attributed.properType shouldBe CoreTypes.StringT
          val emittedArgs = attributed.value match {
            case TypedPhase.Block(_, result) =>
              result.value match {
                case TypedPhase.Call.Standard(_, _, args) => args.head.value.arguments
                case other => fail(s"Expected Call.Standard, got $other")
              }
            case other => fail(s"Expected Block, got $other")
          }
          emittedArgs.size shouldBe 3
          emittedArgs(0).value.name shouldBe None
          emittedArgs(0).value.value.value shouldBe TypedPhase.Literal.StringLiteral("127.0.0.1")
          emittedArgs(1).value.name shouldBe None
          emittedArgs(1).value.value.value shouldBe TypedPhase.Literal.IntLiteral(4141)
          emittedArgs(2).value.name shouldBe None
          emittedArgs(2).value.value.value shouldBe TypedPhase.Literal.IntLiteral(5000)
        }

        it("splices defaults interleaved with explicit named arguments") {
          val attributed = typeCheck("{ def query(sql: String, limit: Int = 10, offset: Int = 0, timeout: Int = 30): String = sql; query(\"SELECT 1\", offset = 20) }").shouldSucceed
          attributed.properType shouldBe CoreTypes.StringT
          val emittedArgs = attributed.value match {
            case TypedPhase.Block(_, result) =>
              result.value match {
                case TypedPhase.Call.Standard(_, _, args) => args.head.value.arguments
                case other => fail(s"Expected Call.Standard, got $other")
              }
            case other => fail(s"Expected Block, got $other")
          }
          emittedArgs.size shouldBe 4
          emittedArgs(0).value.name shouldBe None
          emittedArgs(0).value.value.value shouldBe TypedPhase.Literal.StringLiteral("SELECT 1")
          emittedArgs(1).value.name shouldBe None
          emittedArgs(1).value.value.value shouldBe TypedPhase.Literal.IntLiteral(10)
          emittedArgs(2).value.name match {
            case Some(n) => n.value match {
              case TypedInfo.FieldAccess("offset", CoreTypes.IntT) => ()
              case other => fail(s"Expected FieldAccess(offset), got $other")
            }
            case None => fail("Expected named argument offset")
          }
          emittedArgs(2).value.value.value shouldBe TypedPhase.Literal.IntLiteral(20)
          emittedArgs(3).value.name shouldBe None
          emittedArgs(3).value.value.value shouldBe TypedPhase.Literal.IntLiteral(30)
        }

        it("propagates expected type into unannotated lambda passed as named argument") {
          val attributed = typeCheck("{ def transform(fallback: Int, fn: Int => Int): Int = fn(fallback); transform(fn = x => x + 1, fallback = 41) }").shouldSucceed
          attributed.properType shouldBe CoreTypes.IntT
          val emittedArgs = attributed.value match {
            case TypedPhase.Block(_, result) =>
              result.value match {
                case TypedPhase.Call.Standard(_, _, args) => args.head.value.arguments
                case other => fail(s"Expected Call.Standard, got $other")
              }
            case other => fail(s"Expected Block, got $other")
          }
          emittedArgs.size shouldBe 2
          emittedArgs(0).value.name match {
            case Some(n) => n.value match {
              case TypedInfo.FieldAccess("fallback", CoreTypes.IntT) => ()
              case other => fail(s"Expected FieldAccess(fallback), got $other")
            }
            case None => fail("Expected named argument fallback")
          }
          emittedArgs(0).value.value.value shouldBe TypedPhase.Literal.IntLiteral(41)

          emittedArgs(1).value.name match {
            case Some(n) => n.value match {
              case TypedInfo.FieldAccess("fn", _) => ()
              case other => fail(s"Expected FieldAccess(fn), got $other")
            }
            case None => fail("Expected named argument fn")
          }
          emittedArgs(1).value.value.value match {
            case TypedPhase.Lambda(params, _) =>
              params.size shouldBe 1
              params.head.properType shouldBe CoreTypes.IntT
            case other => fail(s"Expected Lambda, got $other")
          }
        }

        it("supports named arguments and default parameter values across multiple parameter groups") {
          val attributed = typeCheck(
            """{
              |  def format(prefix: String, indent: Int = 3)(suffix: String, uppercase: Boolean = false): String = prefix;
              |  format("Item")(suffix = "!")
              |}""".stripMargin
          ).shouldSucceed
          attributed.properType shouldBe CoreTypes.StringT
          val (group1Args, group2Args) = attributed.value match {
            case TypedPhase.Block(_, result) =>
              result.value match {
                case TypedPhase.Call.Standard(_, _, args) =>
                  args.size shouldBe 2
                  (args(0).value.arguments, args(1).value.arguments)
                case other => fail(s"Expected Call.Standard, got $other")
              }
            case other => fail(s"Expected Block, got $other")
          }
          group1Args.size shouldBe 2
          group1Args(0).value.name shouldBe None
          group1Args(0).value.value.value shouldBe TypedPhase.Literal.StringLiteral("Item")
          group1Args(1).value.name shouldBe None
          group1Args(1).value.value.value shouldBe TypedPhase.Literal.IntLiteral(3)

          group2Args.size shouldBe 2
          group2Args(0).value.name match {
            case Some(n) => n.value match {
              case TypedInfo.FieldAccess("suffix", CoreTypes.StringT) => ()
              case other => fail(s"Expected FieldAccess(suffix), got $other")
            }
            case None => fail("Expected named argument suffix")
          }
          group2Args(0).value.value.value shouldBe TypedPhase.Literal.StringLiteral("!")
          group2Args(1).value.name shouldBe None
          group2Args(1).value.value.value shouldBe TypedPhase.Literal.False()
        }
      }

      describe("failure cases") {
        it("reports PositionalAfterNamed and MissingArgument on trailing unnamed arguments") {
          val res = typeCheck("{ def configure(host: String, port: Int, ssl: Boolean): String = host; configure(host = \"localhost\", 8080, true) }")
          res should haveErrorOfType[SemanticError.PositionalAfterNamed]
          res should haveErrorOfType[SemanticError.MissingArgument]
        }

        it("reports UnknownParameterName when named argument is absent from formals") {
          typeCheck("{ def greet(prefix: String, name: String): String = prefix; greet(title = \"Dr\", name = \"Alice\") }") should haveErrorOfType[SemanticError.UnknownParameterName]
        }

        it("reports DuplicateArgument when a formal parameter is bound more than once") {
          typeCheck("{ def greet(prefix: String, name: String): String = prefix; greet(\"Hello\", prefix = \"Hi\") }") should haveErrorOfType[SemanticError.DuplicateArgument]
          typeCheck("{ def greet(prefix: String, name: String): String = prefix; greet(name = \"A\", name = \"B\") }") should haveErrorOfType[SemanticError.DuplicateArgument]
        }

        it("reports MissingArgument when required parameter without default is omitted") {
          typeCheck("{ def configure(host: String, port: Int, ssl: Boolean): String = host; configure(host = \"localhost\", ssl = true) }") should haveErrorOfType[SemanticError.MissingArgument]
        }

        it("reports TooManyArguments when excess positional arguments are passed to a function") {
          typeCheck("{ def add(a: Int, b: Int): Int = a + b; add(1, 3, 5) }") should haveErrorOfType[SemanticError.TooManyArguments]
        }

        it("locates named-argument diagnostics on the complete offending argument") {
          val unknownNameCode = "{ def f(value: Int): Unit = (); f(other = 41) }"
          Vector(typeCheck(unknownNameCode), typeCheckDesugared(unknownNameCode)).foreach { result =>
            matchingSpans(result, {
              case _: SemanticError.UnknownParameterName => true
              case _ => false
            }) shouldBe Vector((34, 43))
          }

          val duplicateCode = "{ def f(a: Int): Unit = (); f(a = 41, a = 43) }"
          Vector(typeCheck(duplicateCode), typeCheckDesugared(duplicateCode)).foreach { result =>
            matchingSpans(result, {
              case _: SemanticError.DuplicateArgument => true
              case _ => false
            }) shouldBe Vector((38, 43))
          }

          val positionalCode = "{ def f(a: Int, b: Int): Unit = (); f(a = 41, 43) }"
          Vector(typeCheck(positionalCode), typeCheckDesugared(positionalCode)).foreach { result =>
            matchingSpans(result, {
              case _: SemanticError.PositionalAfterNamed => true
              case _ => false
            }) shouldBe Vector((46, 47))
          }
        }

        it("uses the complete call span for a missing-argument diagnostic") {
          val code = "{ def f(a: Int): Unit = (); f() }"
          val result = typeCheck(code)

          matchingSpans(result, {
            case _: SemanticError.MissingArgument => true
            case _ => false
          }) shouldBe Vector((28, 30))
        }
      }

      describe("behavioral locks") {
        it("supports partial application when fewer groups are supplied, and splices when empty group is supplied") {
          val attributed1 = typeCheck("{ def f(a: Int)(b: Int = 1): Int = a; f(1) }").shouldSucceed
          attributed1.properType shouldBe Type.Function(Vector(CoreTypes.IntT), CoreTypes.IntT)

          val attributed2 = typeCheck("{ def f(a: Int)(b: Int = 1): Int = a; f(1)() }").shouldSucceed
          attributed2.properType shouldBe CoreTypes.IntT
          val args2 = attributed2.value match {
            case TypedPhase.Block(_, result) =>
              result.value match {
                case TypedPhase.Call.Standard(_, _, args) => args
                case other => fail(s"Expected Block, got $other")
              }
            case other => fail(s"Expected Block, got $other")
          }
          args2.size shouldBe 2
          args2(1).value.arguments.size shouldBe 1
          args2(1).value.arguments.head.value.value.value shouldBe TypedPhase.Literal.IntLiteral(1)
        }

        it("reports TooManyArguments on function val with excess positional arguments and UnknownParameterName on named arguments") {
          typeCheck("{ val fn: Int => Int = x => x; fn(1, 43) }") should haveErrorOfType[SemanticError.TooManyArguments]
          typeCheck("{ val fn: Int => Int = x => x; fn(x = 1) }") should haveErrorOfType[SemanticError.UnknownParameterName]
          typeCheck("{ val fn: (Int, Int) => Int = (a, b) => a + b; fn(1) }") should haveErrorOfType[SemanticError.NoSuchFunction]
        }
      }

      describe("apply method delegation on objects") {
        it("resolves direct call on local object variable to apply method") {
          val attributed = typeCheckHof("{ val m = sampleMap(); m(\"key\") }").shouldSucceed
          attributed.properType shouldBe CoreTypes.IntT
          attributed.value match {
            case TypedPhase.Block(_, result) =>
              result.value match {
                case TypedPhase.Call.Standard(target, _, args) =>
                  target.value match {
                    case TypedPhase.Select(_, name) =>
                      name.value match {
                        case TypedInfo.MethodCall(_, retType) =>
                          retType shouldBe CoreTypes.IntT
                        case other => fail(s"Expected MethodCall, got $other")
                      }
                    case other => fail(s"Expected Select, got $other")
                  }
                  args.size shouldBe 1
                  args.head.value.arguments.size shouldBe 1
                  args.head.value.arguments.head.value.value.value shouldBe TypedPhase.Literal.StringLiteral("key")
                case other => fail(s"Expected Call.Standard, got $other")
              }
            case other => fail(s"Expected Block, got $other")
          }
        }

        // TODO: fix this
        ignore("resolves direct call on function/method invocation returning an object with apply") {
          val attributed = typeCheckHof("sampleMap()(\"key\")").shouldSucceed
          attributed.properType shouldBe CoreTypes.IntT
          attributed.value match {
            case TypedPhase.Call.Standard(target, _, _) =>
              target.value match {
                case TypedPhase.Select(_, name) =>
                  name.value match {
                    case TypedInfo.MethodCall(_, retType) =>
                      retType shouldBe CoreTypes.IntT
                    case other => fail(s"Expected MethodCall, got $other")
                  }
                case other => fail(s"Expected Select, got $other")
              }
            case other => fail(s"Expected Call.Standard, got $other")
          }
        }

        it("supports named arguments when calling apply on an object") {
          val attributed = typeCheckHof("{ val m = sampleMap(); m(key = \"key\") }").shouldSucceed
          attributed.properType shouldBe CoreTypes.IntT
        }

        it("reports NotCallable when calling an object whose type does not have an apply method") {
          typeCheckHof("{ val x = 41; x(43) }") should haveErrorOfType[SemanticError.NotCallable]
        }

        it("reports NoSuchMethod when calling an object with apply with incompatible argument types") {
          typeCheckHof("{ val m = sampleMap(); m(41) }") should haveErrorOfType[SemanticError.NoSuchMethod]
        }

        it("reports error when calling an object with apply with too many arguments") {
          val res = typeCheckHof("{ val m = sampleMap(); m(\"key\", 41) }")
          res.shouldFail
        }
      }
    }

    describe("polymorphic variadic inference and overload disambiguation") {
      describe("polymorphic variadic instantiation and least upper bound") {
        it("infers exact element type for homogeneous variadic calls (Vector(41, 43, 47))") {
          val attributed = typeCheckHof("variadicVector(41, 43, 47)").shouldSucceed
          val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
          attributed.properType shouldBe expectedVecInt
          assertNoTypeVariables(attributed)
        }

        it("infers least upper bound AnyVal for heterogeneous value type arguments (Vector(41, true))") {
          val attributed = typeCheckHof("variadicVector(41, true)").shouldSucceed
          val expectedVecAnyVal = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.AnyValT)
          attributed.properType shouldBe expectedVecAnyVal
          assertNoTypeVariables(attributed)
        }

        it("infers reference type for string elements (List(\"scaletta\", \"rocks\"))") {
          val attributed = typeCheckHof("variadicList(\"scaletta\", \"rocks\")").shouldSucceed
          val expectedListString = TypeApplier.fromNode(hofFixture.listT).applyAll(CoreTypes.StringT)
          attributed.properType shouldBe expectedListString
          assertNoTypeVariables(attributed)
        }
      }

      describe("zero-argument grounding and bidirectional contextual type propagation") {
        it("grounds zero-argument variadic calls to Nothing without contextual type (Vector())") {
          val attributed = typeCheckHof("variadicVector()").shouldSucceed
          val expectedVecNothing = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.NothingT)
          attributed.properType shouldBe expectedVecNothing
          assertNoTypeVariables(attributed)
        }

        it("grounds zero-argument variadic calls to contextual expected type ({ val xs: Vector[Int] = Vector(); xs })") {
          val attributed = typeCheckHof("{ val xs: Vector[Int] = variadicVector(); xs }").shouldSucceed
          val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
          attributed.properType shouldBe expectedVecInt
          assertNoTypeVariables(attributed)
        }
      }

      describe("sequence splatting with polymorphic functions") {
        it("infers type parameter from splatted sequence ({ val nums = sampleVectorInt(); Vector(nums: _*) })") {
          val attributed = typeCheckHof("{ val nums = sampleVectorInt(); variadicVector(nums: _*) }").shouldSucceed
          val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
          attributed.properType shouldBe expectedVecInt
          assertNoTypeVariables(attributed)
        }
      }

      describe("overload disambiguation with variadics") {
        it("resolves to fixed parameter signature over variadic signature for exact arity match in host functions") {
          val attributed = typeCheckHof("fixedAndVarOverload(\"scaletta\")").shouldSucceed
          attributed.properType shouldBe CoreTypes.StringT
          assertNoTypeVariables(attributed)

          val attributedVar = typeCheckHof("fixedAndVarOverload(\"scaletta\", \"rocks\")").shouldSucceed
          attributedVar.properType shouldBe CoreTypes.IntT
          assertNoTypeVariables(attributedVar)
        }
      }
    }

    describe("curried function values and chained invocations") {
      it("resolves chained argument groups on curried lambda values") {
        val attributed = typeCheck(
          """{
            |  val curriedFn = (x: Int) => (y: Int) => x + y;
            |  curriedFn(41)(43)
            |}""".stripMargin
        ).shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("resolves chained invocations across three function layers") {
        val attributed = typeCheck(
          """{
            |  val f3 = (x: Int) => (y: Int) => (z: Int) => x + y + z;
            |  f3(41)(43)(47)
            |}""".stripMargin
        ).shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("supports partial application on curried function values") {
        val attributed = typeCheck(
          """{
            |  val f3 = (x: Int) => (y: Int) => (z: Int) => x + y + z;
            |  val f2 = f3(41);
            |  val f1 = f2(43);
            |  f1(47)
            |}""".stripMargin
        ).shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("reports NotCallable when excess argument groups are applied to a chained function value") {
        val res = typeCheck(
          """{
            |  val curriedFn = (x: Int) => (y: Int) => x + y;
            |  curriedFn(41)(43)(47)
            |}""".stripMargin
        )
        res should haveErrorOfType[SemanticError.NotCallable]
      }

      it("reports TypeMismatch when arguments in chained function groups fail subtype checks") {
        val res1 = typeCheck(
          """{
            |  val curriedFn = (x: Int) => (y: Int) => x + y;
            |  curriedFn("invalid")(43)
            |}""".stripMargin
        )
        res1 should haveErrorOfType[SemanticError.TypeMismatch]

        val res2 = typeCheck(
          """{
            |  val curriedFn = (x: Int) => (y: Int) => x + y;
            |  curriedFn(41)("invalid")
            |}""".stripMargin
        )
        res2 should haveErrorOfType[SemanticError.TypeMismatch]
      }
    }

    describe("multi-parameter groups and currying type flow") {
      describe("generic method currying (foldLeft and foldRight)") {
        it("propagates inferred type substitutions to subsequent parameter groups (foldLeft)") {
          val attributed = typeCheckHof("sampleVectorInt().foldLeft(0)((acc, el) => acc + el)").shouldSucceed
          attributed.properType shouldBe CoreTypes.IntT
          assertNoTypeVariables(attributed)
        }

        it("propagates inferred type substitutions to subsequent parameter groups (foldRight)") {
          val attributed = typeCheckHof("sampleVectorInt().foldRight(0)((el, acc) => el + acc)").shouldSucceed
          attributed.properType shouldBe CoreTypes.IntT
          assertNoTypeVariables(attributed)
        }

        it("infers widened accumulator types in curried parameter groups (foldLeft with String)") {
          val attributed = typeCheckHof("sampleVectorInt().foldLeft(\"\")((acc, el) => acc + el.toString)").shouldSucceed
          attributed.properType shouldBe CoreTypes.StringT
          assertNoTypeVariables(attributed)
        }

        it("accepts explicit type arguments on multi-group generic method calls") {
          val attributed = typeCheckHof("sampleVectorInt().foldLeft[Int](0)((acc, el) => acc + el)").shouldSucceed
          attributed.properType shouldBe CoreTypes.IntT
          assertNoTypeVariables(attributed)

          val attributedString = typeCheckHof("sampleVectorInt().foldLeft[String](\"\")((acc, el) => acc + el.toString)").shouldSucceed
          attributedString.properType shouldBe CoreTypes.StringT
          assertNoTypeVariables(attributedString)
        }

        it("reports TypeMismatch when lambda return type does not match accumulator type in foldLeft") {
          val res = typeCheckHof("sampleVectorInt().foldLeft(0)((acc, el) => \"notAnInt\")")
          res should haveErrorOfType[SemanticError.TypeMismatch]
        }
      }

      describe("local and static multi-group functions") {
        it("resolves calls to curried local function definitions") {
          val attributed = typeCheck(
            """{
              |  def curriedAdd(x: Int)(y: Int): Int = x + y;
              |  curriedAdd(41)(43)
              |}""".stripMargin
          ).shouldSucceed
          attributed.properType shouldBe CoreTypes.IntT
        }

        it("supports partial application of curried local function definitions") {
          val attributed = typeCheck(
            """{
              |  def curriedAdd(x: Int)(y: Int): Int = x + y;
              |  val add41 = curriedAdd(41);
              |  add41(43)
              |}""".stripMargin
          ).shouldSucceed
          attributed.properType shouldBe CoreTypes.IntT
        }

        it("resolves multi-group static generic functions (applyTwice)") {
          val attributed = typeCheckHof("applyTwice(41)(x => x + 2)").shouldSucceed
          attributed.properType shouldBe CoreTypes.IntT
          assertNoTypeVariables(attributed)
        }

        it("resolves multi-group static functions across multiple arguments and groups (map2)") {
          val attributed = typeCheckHof("map2(Some(41), Some(43))((a, b) => a + b)").shouldSucceed
          val expectedOptionInt = TypeApplier.fromNode(hofFixture.optionT).applyAll(CoreTypes.IntT)
          attributed.properType shouldBe expectedOptionInt
          assertNoTypeVariables(attributed)
        }
      }

      describe("mismatched group counts and error paths") {
        it("reports NotCallable when excess argument groups are applied to a local curried def") {
          val res = typeCheck(
            """{
              |  def curriedAdd(x: Int)(y: Int): Int = x + y;
              |  curriedAdd(41)(43)(47)
              |}""".stripMargin
          )
          res should haveErrorOfType[SemanticError.NotCallable]
        }

        it("reports NoSuchMethod when excess argument groups are applied to a curried method") {
          val res = typeCheckHof("sampleVectorInt().foldLeft(0)((acc, el) => acc + el)(47)")
          res should haveErrorOfType[SemanticError.NoSuchMethod]
        }

        it("reports TypeMismatch when arguments in subsequent parameter groups fail type checks") {
          val res = typeCheck(
            """{
              |  def testFn(x: Int)(y: String): String = y;
              |  testFn(41)(43)
              |}""".stripMargin
          )
          res should haveErrorOfType[SemanticError.TypeMismatch]
        }
      }
    }

    describe("call-by-name parameter typing and metadata propagation") {
      it("types by-name arguments directly against parameter type T without explicit lambdas") {
        val attributed = typeCheck(
          """{
            |  def whenTrue(cond: Boolean)(action: => Unit): Unit = action;
            |  def logIf(level: Int, msg: => String): Unit = ();
            |  val _ = whenTrue(true)(logIf(1, "hello " + "world"));
            |  41
            |}""".stripMargin
        ).shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("resolves static functions with by-name parameter groups (whenTrue, logIf)") {
        val attributed = typeCheckHof(
          """{
            |  val _ = whenTrue(true)(());
            |  logIf(1, "test message")
            |}""".stripMargin
        ).shouldSucceed
        attributed.properType shouldBe CoreTypes.UnitT
      }

      it("evaluates complex expressions passed to by-name parameters") {
        val attributed = typeCheck(
          """{
            |  def compute(flag: Boolean, expr: => Int): Int = if (flag) expr else 0;
            |  compute(true, { val a = 41; val b = 43; a + b })
            |}""".stripMargin
        ).shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("propagates expected type into unannotated lambda passed to by-name parameter") {
        val attributed = typeCheck(
          """{
            |  def applyFn(arg: Int, fn: => (Int => Int)): Int = fn(arg);
            |  applyFn(41, x => x + 43)
            |}""".stripMargin
        ).shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("supports infix operator method calls with by-name parameter (orElse, orElseBoolean)") {
        val attributedOpt = typeCheckHof("Some(41) orElse Some(43)").shouldSucceed
        val expectedOptInt = TypeApplier.fromNode(hofFixture.optionT).applyAll(CoreTypes.IntT)
        attributedOpt.properType shouldBe expectedOptInt

        val attributedInfix = typeCheckHof("true orElseBoolean false").shouldSucceed
        attributedInfix.properType shouldBe CoreTypes.BooleanT
        attributedInfix.value match {
          case TypedPhase.Call.Infix(left, op, _, right) =>
            left.properType shouldBe CoreTypes.BooleanT
            right.properType shouldBe CoreTypes.BooleanT
            op.value match {
              case TypedInfo.MethodCall(target, _) =>
                target.paramGroups.head.params(1).callByName shouldBe true
              case other => fail(s"Expected MethodCall, got $other")
            }
          case other => fail(s"Expected Infix Call, got $other")
        }

        val attributedDot = typeCheckHof("true.orElseBoolean(false)").shouldSucceed
        attributedDot.properType shouldBe CoreTypes.BooleanT
      }

      it("supports variadic by-name parameters with zero, single, and multiple arguments") {
        val attributedZero = typeCheck(
          """{
            |  def sumBy(args: => Int*): Int = 41;
            |  sumBy()
            |}""".stripMargin
        ).shouldSucceed
        attributedZero.properType shouldBe CoreTypes.IntT

        val attributedSingle = typeCheck(
          """{
            |  def sumBy(args: => Int*): Int = 41;
            |  sumBy(41)
            |}""".stripMargin
        ).shouldSucceed
        attributedSingle.properType shouldBe CoreTypes.IntT

        val attributedMulti = typeCheck(
          """{
            |  def sumBy(args: => Int*): Int = 41;
            |  sumBy(41, 43, 47)
            |}""".stripMargin
        ).shouldSucceed
        attributedMulti.properType shouldBe CoreTypes.IntT

        val attributedStaticVar = typeCheckHof("byNameVariadic(41, 43, 47)").shouldSucceed
        attributedStaticVar.properType shouldBe CoreTypes.IntT
      }

      it("records SemanticError.TypeMismatch when by-name arguments fail subtype checks") {
        val res = typeCheck(
          """{
            |  def logIf(level: Int, msg: => String): Unit = ();
            |  logIf(1, 41)
            |}""".stripMargin
        )
        res should haveErrorOfType[SemanticError.TypeMismatch]
      }

      it("records SemanticError.MissingArgument when by-name argument is missing") {
        val res = typeCheck(
          """{
            |  def logIf(level: Int, msg: => String): Unit = ();
            |  logIf(1)
            |}""".stripMargin
        )
        res should haveErrorOfType[SemanticError.MissingArgument]
      }
    }

    describe("diagnostic precision and error recovery fallback nodes") {
      def sliceSpan(code: String, pos: software.kes.scaletta.internal.reporting.Pos[_]): String =
        code.slice(pos.begin.value, pos.end.value + 1)

      def findError[E <: SemanticError](res: TypeCheckingResult)(extract: SemanticError => Option[E]): software.kes.scaletta.internal.reporting.Pos[E] =
        res.errors.foldLeft(Option.empty[software.kes.scaletta.internal.reporting.Pos[E]]) { (found, p) =>
          found.orElse(extract(p.value).map(e => software.kes.scaletta.internal.reporting.Pos(e, p.begin, p.end)))
        }.getOrElse(fail(s"Expected matching SemanticError, found: ${res.errors}"))

      describe("failed receiver recovery") {
        it("checks failed method receiver arguments without adding a dependent lookup error") {
          val code = "missingReceiver.missingMethod(missingFirst)(missingSecond, missingSplat: _*)"
          val results = Vector(typeCheck(code), typeCheckDesugared(code))

          results.foreach { res =>
            res.errors.map(_.value).collect { case SemanticError.UnknownIdentifier(name) => name } shouldBe Vector("missingReceiver", "missingFirst", "missingSecond", "missingSplat")
            res.errors.map(pos => sliceSpan(code, pos)) shouldBe Vector("missingReceiver", "missingFirst", "missingSecond", "missingSplat")
            res.attributed.value match {
              case TypedPhase.Call.Standard(target, _, argGroups) =>
                target.value match {
                  case TypedPhase.Select(qualifier, name) =>
                    qualifier.properType shouldBe CoreTypes.NothingT
                    name.value shouldBe TypedInfo.Error(SemanticError.UnknownIdentifier("missingReceiver"))
                  case other => fail(s"Expected Select target, got $other")
                }
                argGroups.size shouldBe 2
                argGroups.head.value.arguments.head.properType shouldBe CoreTypes.NothingT
                argGroups(1).value.arguments.head.properType shouldBe CoreTypes.NothingT
                argGroups(1).value.splat shouldBe defined
              case other => fail(s"Expected Call.Standard recovery node, got $other")
            }
          }
        }

        it("propagates a failed method marker through chained calls") {
          val code = "missingReceiver.missingMethod(43).anotherMissingMethod(missingArgument)"
          val res = typeCheck(code)
          res.errors.map(_.value).collect { case SemanticError.UnknownIdentifier(name) => name } shouldBe Vector("missingReceiver", "missingArgument")
          res.errors.map(pos => sliceSpan(code, pos)) shouldBe Vector("missingReceiver", "missingArgument")
          res.attributed.value match {
            case TypedPhase.Call.Standard(target, _, argGroups) =>
              target.value match {
                case TypedPhase.Select(qualifier, name) =>
                  qualifier.value match {
                    case TypedPhase.Call.Standard(_, _, _) => qualifier.properType shouldBe CoreTypes.NothingT
                    case other => fail(s"Expected failed inner call, got $other")
                  }
                  name.value shouldBe TypedInfo.Error(SemanticError.UnknownIdentifier("missingReceiver"))
                case other => fail(s"Expected Select target, got $other")
              }
              argGroups.head.value.arguments.head.properType shouldBe CoreTypes.NothingT
            case other => fail(s"Expected Call.Standard recovery node, got $other")
          }
        }

        it("checks arguments to a failed local callable without adding NotCallable") {
          val code = "{ val failed = missingFunction; failed(missingArgument) }"
          val results = Vector(typeCheck(code), typeCheckDesugared(code))

          results.foreach { res =>
            res.errors.map(_.value) shouldBe Vector(
              SemanticError.UnknownIdentifier("missingFunction"),
              SemanticError.UnknownIdentifier("missingArgument")
            )
            res.errors.map(pos => sliceSpan(code, pos)) shouldBe Vector("missingFunction", "missingArgument")
            res.attributed.value match {
              case TypedPhase.Block(_, result) =>
                result.value match {
                  case TypedPhase.Call.Standard(target, _, argGroups) =>
                    target.value match {
                      case TypedPhase.Reference(id) =>
                        id.value shouldBe TypedInfo.Error(SemanticError.UnknownIdentifier("missingFunction"))
                      case other => fail(s"Expected failed callable reference, got $other")
                    }
                    argGroups.head.value.arguments.head.properType shouldBe CoreTypes.NothingT
                  case other => fail(s"Expected Call.Standard recovery node, got $other")
                }
              case other => fail(s"Expected Block, got $other")
            }
          }
        }

        it("propagates failed receiver provenance through a local binding") {
          val code = "{ val failed = missingReceiver; failed.missingMethod(missingArgument) }"
          val results = Vector(typeCheck(code), typeCheckDesugared(code))

          results.foreach { res =>
            res.errors.map(_.value).collect { case SemanticError.UnknownIdentifier(name) => name } shouldBe Vector("missingReceiver", "missingArgument")
            res.errors.map(pos => sliceSpan(code, pos)) shouldBe Vector("missingReceiver", "missingArgument")
            res.attributed.value match {
              case TypedPhase.Block(_, result) =>
                result.value match {
                  case TypedPhase.Call.Standard(target, _, _) =>
                    target.value match {
                      case TypedPhase.Select(qualifier, name) =>
                        qualifier.value match {
                          case TypedPhase.Reference(id) => id.value shouldBe TypedInfo.Error(SemanticError.UnknownIdentifier("missingReceiver"))
                          case other => fail(s"Expected failed local reference, got $other")
                        }
                        name.value shouldBe TypedInfo.Error(SemanticError.UnknownIdentifier("missingReceiver"))
                      case other => fail(s"Expected Select target, got $other")
                    }
                  case other => fail(s"Expected Call.Standard recovery node, got $other")
                }
              case other => fail(s"Expected Block, got $other")
            }
          }
        }

        it("suppresses dependent resolution errors for failed left and right infix receivers") {
          val leftCode = "missingLeft + 43"
          val leftRes = typeCheck(leftCode)
          leftRes.errors.map(_.value) shouldBe Vector(SemanticError.UnknownIdentifier("missingLeft"))
          leftRes.errors.map(pos => sliceSpan(leftCode, pos)) shouldBe Vector("missingLeft")
          leftRes.attributed.value match {
            case TypedPhase.Call.Infix(_, operation, _, _) =>
              operation.value shouldBe TypedInfo.Error(SemanticError.UnknownIdentifier("missingLeft"))
            case other => fail(s"Expected Infix recovery node, got $other")
          }

          val rightCode = "43 :: missingRight"
          val rightRes = typeCheck(rightCode)
          rightRes.errors.map(_.value) shouldBe Vector(SemanticError.UnknownIdentifier("missingRight"))
          rightRes.errors.map(pos => sliceSpan(rightCode, pos)) shouldBe Vector("missingRight")
          rightRes.attributed.value match {
            case TypedPhase.Call.Infix(_, operation, _, right) =>
              operation.value shouldBe TypedInfo.Error(SemanticError.UnknownIdentifier("missingRight"))
              right.properType shouldBe CoreTypes.NothingT
            case other => fail(s"Expected Infix recovery node, got $other")
          }
        }
      }

      describe("method and function lookup diagnostics") {
        it("reports NoSuchMethod with identifier span and error fallback AST for non-existent method on literal receiver") {
          val code = "41.nonExistentMethod(43)"
          val res = typeCheck(code)
          val errPos = findError(res) {
            case e: SemanticError.NoSuchMethod => Some(e)
            case _ => None
          }
          errPos.value shouldBe SemanticError.NoSuchMethod(CoreTypes.IntT, "nonExistentMethod", Vector(CoreTypes.IntT))
          sliceSpan(code, errPos) shouldBe "nonExistentMethod"

          res.attributed.properType shouldBe CoreTypes.NothingT
          res.attributed.value match {
            case TypedPhase.Call.Standard(target, _, argGroups) =>
              target.value match {
                case TypedPhase.Select(qual, name) =>
                  qual.properType shouldBe CoreTypes.IntT
                  name.value shouldBe TypedInfo.Error(errPos.value)
                case other => fail(s"Expected Select target, got $other")
              }
              argGroups.head.value.arguments.head.properType shouldBe CoreTypes.IntT
            case other => fail(s"Expected Call.Standard fallback, got $other")
          }
        }

        it("reports NoSuchMethod with evaluated receiver and argument types for non-existent method on expression receiver") {
          val code = "sampleVectorInt().nonExistentMethod(43)"
          val res = typeCheckHof(code)
          val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
          val errPos = findError(res) {
            case e: SemanticError.NoSuchMethod => Some(e)
            case _ => None
          }
          errPos.value shouldBe SemanticError.NoSuchMethod(expectedVecInt, "nonExistentMethod", Vector(CoreTypes.IntT))
          sliceSpan(code, errPos) shouldBe "nonExistentMethod"

          res.attributed.properType shouldBe CoreTypes.NothingT
          res.attributed.value match {
            case TypedPhase.Call.Standard(target, _, _) =>
              target.value match {
                case TypedPhase.Select(qual, name) =>
                  qual.properType shouldBe expectedVecInt
                  name.value shouldBe TypedInfo.Error(errPos.value)
                case other => fail(s"Expected Select target, got $other")
              }
            case other => fail(s"Expected Call.Standard fallback, got $other")
          }
        }

        it("reports NoSuchFunction with identifier span, evaluated arg types, and error fallback AST for unknown static function") {
          val code = "nonExistentFunction(41)"
          val res = typeCheck(code)
          val errPos = findError(res) {
            case e: SemanticError.NoSuchFunction => Some(e)
            case _ => None
          }
          errPos.value shouldBe SemanticError.NoSuchFunction("nonExistentFunction", Vector(CoreTypes.IntT))
          sliceSpan(code, errPos) shouldBe "nonExistentFunction"

          res.attributed.properType shouldBe CoreTypes.NothingT
          res.attributed.value match {
            case TypedPhase.Call.Standard(target, _, argGroups) =>
              target.value match {
                case TypedPhase.Reference(id) =>
                  id.value shouldBe TypedInfo.Error(errPos.value)
                case other => fail(s"Expected Reference target, got $other")
              }
              argGroups.head.value.arguments.head.properType shouldBe CoreTypes.IntT
            case other => fail(s"Expected Call.Standard fallback, got $other")
          }
        }

        it("reports a single NoSuchFunction without cascading NotCallable when static function arity does not match") {
          val code = "Some(41, 43)"
          val res = typeCheckHof(code)
          res.errors.size shouldBe 1
          val errPos = findError(res) {
            case e: SemanticError.NoSuchFunction => Some(e)
            case _ => None
          }
          errPos.value shouldBe SemanticError.NoSuchFunction("Some", Vector(CoreTypes.IntT, CoreTypes.IntT))
          sliceSpan(code, errPos) shouldBe "Some"

          res.attributed.properType shouldBe CoreTypes.NothingT
          res.attributed.value match {
            case TypedPhase.Call.Standard(target, _, _) =>
              target.value match {
                case TypedPhase.Reference(id) =>
                  id.value shouldBe TypedInfo.Error(errPos.value)
                case other => fail(s"Expected Reference target, got $other")
              }
            case other => fail(s"Expected Call.Standard fallback, got $other")
          }
        }

        it("reports NotCallable with call span and fallback Call.Standard AST for non-callable expression") {
          val code = "{ val x = 41; x(43) }"
          val res = typeCheck(code)
          val errPos = findError(res) {
            case e: SemanticError.NotCallable => Some(e)
            case _ => None
          }
          errPos.value shouldBe SemanticError.NotCallable(CoreTypes.IntT)
          sliceSpan(code, errPos) shouldBe "x(43)"

          res.attributed.value match {
            case TypedPhase.Block(_, result) =>
              result.properType shouldBe CoreTypes.NothingT
              result.value match {
                case TypedPhase.Call.Standard(target, _, argGroups) =>
                  target.properType shouldBe CoreTypes.IntT
                  argGroups.head.value.arguments.head.properType shouldBe CoreTypes.IntT
                case other => fail(s"Expected Call.Standard fallback, got $other")
              }
            case other => fail(s"Expected Block, got $other")
          }
        }
      }

      describe("overload ambiguity diagnostics") {
        it("reports a single AmbiguousCall targeting the function identifier with TypedInfo.Error fallback") {
          val code = "hoDivergent(x => x.toString)"
          val res = typeCheckHof(code)
          res.errors.size shouldBe 1
          val errPos = findError(res) {
            case e: SemanticError.AmbiguousCall => Some(e)
            case _ => None
          }
          errPos.value.name shouldBe "hoDivergent"
          errPos.value.candidateCount shouldBe 2
          sliceSpan(code, errPos) shouldBe "hoDivergent"

          res.attributed.properType shouldBe CoreTypes.NothingT
          res.attributed.value match {
            case TypedPhase.Call.Standard(target, _, _) =>
              target.value match {
                case TypedPhase.Reference(id) =>
                  id.value shouldBe TypedInfo.Error(errPos.value)
                case other => fail(s"Expected Reference target, got $other")
              }
            case other => fail(s"Expected Call.Standard fallback, got $other")
          }
        }

        it("reports a single AmbiguousCall targeting the method identifier on ambiguous method overload") {
          val code = "41.hoMethodDivergent(x => x.toString)"
          val res = typeCheckHof(code)
          res.errors.size shouldBe 1
          val errPos = findError(res) {
            case e: SemanticError.AmbiguousCall => Some(e)
            case _ => None
          }
          errPos.value.name shouldBe "hoMethodDivergent"
          sliceSpan(code, errPos) shouldBe "hoMethodDivergent"

          res.attributed.properType shouldBe CoreTypes.NothingT
          res.attributed.value match {
            case TypedPhase.Call.Standard(target, _, _) =>
              target.value match {
                case TypedPhase.Select(_, name) =>
                  name.value shouldBe TypedInfo.Error(errPos.value)
                case other => fail(s"Expected Select target, got $other")
              }
            case other => fail(s"Expected Call.Standard fallback, got $other")
          }
        }
      }

      describe("type argument arity diagnostics") {
        it("reports TypeArgumentArityMismatch targeting the type argument list span with TypedInfo.Error fallback") {
          val code = "Vector.empty[Int, String]()"
          val res = typeCheckHof(code)
          val errPos = findError(res) {
            case e: SemanticError.TypeArgumentArityMismatch => Some(e)
            case _ => None
          }
          errPos.value shouldBe SemanticError.TypeArgumentArityMismatch(1, 2)
          sliceSpan(code, errPos) shouldBe "Int, String"

          res.attributed.properType shouldBe CoreTypes.NothingT
          res.attributed.value match {
            case TypedPhase.Call.Standard(target, attrTypeArgs, _) =>
              attrTypeArgs.size shouldBe 2
              target.value match {
                case TypedPhase.Select(_, name) =>
                  name.value shouldBe TypedInfo.Error(errPos.value)
                case other => fail(s"Expected Select target, got $other")
              }
            case other => fail(s"Expected Call.Standard fallback, got $other")
          }
        }

        it("reports TypeArgumentArityMismatch targeting the type argument list span when too few type arguments are given") {
          val code = "invariantFactory[String]()"
          val res = typeCheckHof(code)
          val errPos = findError(res) {
            case e: SemanticError.TypeArgumentArityMismatch => Some(e)
            case _ => None
          }
          errPos.value shouldBe SemanticError.TypeArgumentArityMismatch(2, 1)
          sliceSpan(code, errPos) shouldBe "String"
        }
      }

      describe("argument alignment, splat, and type mismatch positional spans") {
        it("spans the misplaced positional argument for PositionalAfterNamed") {
          val code = "{ def f(a: Int, b: Int): Int = a + b; f(a = 41, 43) }"
          val res = typeCheck(code)
          val errPos = findError(res) {
            case e: SemanticError.PositionalAfterNamed => Some(e)
            case _ => None
          }
          sliceSpan(code, errPos) shouldBe "43"
        }

        it("spans the complete named argument for UnknownParameterName") {
          val code = "{ def f(a: Int): Int = a; f(bogus = 41) }"
          val res = typeCheck(code)
          val errPos = findError(res) {
            case e: SemanticError.UnknownParameterName => Some(e)
            case _ => None
          }
          errPos.value shouldBe SemanticError.UnknownParameterName("bogus", "f")
          sliceSpan(code, errPos) shouldBe "bogus = 41"

          val publicErrors = defaultScaletta.compile(code).errors.filter(_.message == "Unknown parameter 'bogus' for 'f'")
          publicErrors should have size 1
          publicErrors.head.begin shouldBe Position.of(1, 29)
          publicErrors.head.end shouldBe Position.of(1, 38)
        }

        it("spans the complete named argument for a signatureless function value") {
          val code = "{ val f = (a: Int) => a; f(bogus = 43) }"
          val res = typeCheck(code)
          val errPos = findError(res) {
            case e: SemanticError.UnknownParameterName => Some(e)
            case _ => None
          }
          errPos.value shouldBe SemanticError.UnknownParameterName("bogus", "f")
          sliceSpan(code, errPos) shouldBe "bogus = 43"
        }

        it("spans the duplicated argument for DuplicateArgument") {
          val code = "{ def f(a: Int, b: Int): Int = a + b; f(41, a = 43) }"
          val res = typeCheck(code)
          val errPos = findError(res) {
            case e: SemanticError.DuplicateArgument => Some(e)
            case _ => None
          }
          errPos.value shouldBe SemanticError.DuplicateArgument("a")
          sliceSpan(code, errPos) shouldBe "a = 43"
        }

        it("spans the call envelope for MissingArgument") {
          val code = "{ def f(a: Int, b: Int): Int = a + b; f(41) }"
          val res = typeCheck(code)
          val errPos = findError(res) {
            case e: SemanticError.MissingArgument => Some(e)
            case _ => None
          }
          errPos.value shouldBe SemanticError.MissingArgument("b", "f")
          sliceSpan(code, errPos) shouldBe "f(41)"
        }

        it("spans the first superfluous argument for TooManyArguments") {
          val code = "{ def f(a: Int): Int = a; f(41, 43, 47) }"
          val res = typeCheck(code)
          val errPos = findError(res) {
            case e: SemanticError.TooManyArguments => Some(e)
            case _ => None
          }
          errPos.value shouldBe SemanticError.TooManyArguments("f", 1, 3)
          sliceSpan(code, errPos) shouldBe "43"
        }

        it("spans the splat token and expression for SplatNonCollection") {
          val code = "variadicVector(41: _*)"
          val res = typeCheckHof(code)
          val errPos = findError(res) {
            case e: SemanticError.SplatNonCollection => Some(e)
            case _ => None
          }
          errPos.value shouldBe SemanticError.SplatNonCollection(CoreTypes.IntT)
          sliceSpan(code, errPos) shouldBe "41: _*"
        }

        it("spans the non-conforming argument expression for TypeMismatch in signature and signatureless calls") {
          val codeSig = "{ def f(a: Int, b: String): Int = a; f(41, 43) }"
          val resSig = typeCheck(codeSig)
          val errSig = findError(resSig) {
            case e: SemanticError.TypeMismatch => Some(e)
            case _ => None
          }
          errSig.value shouldBe SemanticError.TypeMismatch(CoreTypes.StringT, CoreTypes.IntT)
          sliceSpan(codeSig, errSig) shouldBe "43"

          val codeNamed = "{ def f(a: Int, b: String): Int = a; f(a = 41, b = 47) }"
          val resNamed = typeCheck(codeNamed)
          val errNamed = findError(resNamed) {
            case e: SemanticError.TypeMismatch => Some(e)
            case _ => None
          }
          errNamed.value shouldBe SemanticError.TypeMismatch(CoreTypes.StringT, CoreTypes.IntT)
          sliceSpan(codeNamed, errNamed) shouldBe "47"

          val codeFnVal = "{ val fn: (Int, String) => Int = (x, s) => x; fn(41, 53) }"
          val resFnVal = typeCheck(codeFnVal)
          val errFnVal = findError(resFnVal) {
            case e: SemanticError.TypeMismatch => Some(e)
            case _ => None
          }
          errFnVal.value shouldBe SemanticError.TypeMismatch(CoreTypes.StringT, CoreTypes.IntT)
          sliceSpan(codeFnVal, errFnVal) shouldBe "53"
        }
      }

      describe("infix operator failure diagnostics") {
        it("reports NoSuchMethod spanning the operator token with fallback Call.Infix for missing left-associative operator") {
          val code = "sampleVectorInt() +++ 43"
          val res = typeCheckHof(code)
          val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
          val errPos = findError(res) {
            case e: SemanticError.NoSuchMethod => Some(e)
            case _ => None
          }
          errPos.value shouldBe SemanticError.NoSuchMethod(expectedVecInt, "+++", Vector(CoreTypes.IntT))
          sliceSpan(code, errPos) shouldBe "+++"

          res.attributed.properType shouldBe CoreTypes.NothingT
          res.attributed.value match {
            case TypedPhase.Call.Infix(left, op, _, right) =>
              left.properType shouldBe expectedVecInt
              right.properType shouldBe CoreTypes.IntT
              op.value shouldBe TypedInfo.Error(errPos.value)
            case other => fail(s"Expected Call.Infix fallback, got $other")
          }
        }

        it("reports NoSuchMethod spanning the operator token with right receiver for missing right-associative operator") {
          val code = "41 +++: sampleVectorInt()"
          val res = typeCheckHof(code)
          val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
          val errPos = findError(res) {
            case e: SemanticError.NoSuchMethod => Some(e)
            case _ => None
          }
          errPos.value shouldBe SemanticError.NoSuchMethod(expectedVecInt, "+++:", Vector(CoreTypes.IntT))
          sliceSpan(code, errPos) shouldBe "+++:"

          res.attributed.properType shouldBe CoreTypes.NothingT
          res.attributed.value match {
            case TypedPhase.Call.Infix(left, op, _, right) =>
              left.properType shouldBe CoreTypes.IntT
              right.properType shouldBe expectedVecInt
              op.value shouldBe TypedInfo.Error(errPos.value)
            case other => fail(s"Expected Call.Infix fallback, got $other")
          }
        }

        it("reports NoSuchMethod spanning the operator token for incompatible operand on existing infix operator") {
          val code = "41 + \"invalid\""
          val res = typeCheck(code)
          val errPos = findError(res) {
            case e: SemanticError.NoSuchMethod => Some(e)
            case _ => None
          }
          errPos.value shouldBe SemanticError.NoSuchMethod(CoreTypes.IntT, "+", Vector(CoreTypes.StringT))
          sliceSpan(code, errPos) shouldBe "+"

          res.attributed.properType shouldBe CoreTypes.NothingT
          res.attributed.value match {
            case TypedPhase.Call.Infix(left, op, _, right) =>
              left.properType shouldBe CoreTypes.IntT
              right.properType shouldBe CoreTypes.StringT
              op.value shouldBe TypedInfo.Error(errPos.value)
            case other => fail(s"Expected Call.Infix fallback, got $other")
          }
        }
      }

      describe("recovery and multi-error accumulation") {
        it("accumulates type argument resolution errors alongside method lookup and argument errors") {
          val code = "41.nonExistent[UnknownType](missingArg)"
          val res = typeCheck(code)
          res should haveErrorOfType[SemanticError.TypeResolution]
          res should haveErrorOfType[SemanticError.UnknownIdentifier]
          res should haveErrorOfType[SemanticError.NoSuchMethod]
        }

        it("accumulates operand errors alongside missing infix operator error") {
          val code = "missingLeft +++ missingRight"
          val results = Vector(typeCheck(code), typeCheckDesugared(code))

          results.foreach { res =>
            res.errors.map(_.value) shouldBe Vector(
              SemanticError.UnknownIdentifier("missingLeft"),
              SemanticError.UnknownIdentifier("missingRight")
            )
            res.errors.map(pos => sliceSpan(code, pos)) shouldBe Vector("missingLeft", "missingRight")

            res.attributed.properType shouldBe CoreTypes.NothingT
            res.attributed.value match {
              case TypedPhase.Call.Infix(left, op, _, right) =>
                left.value match {
                  case TypedPhase.Reference(id) =>
                    id.value shouldBe TypedInfo.Error(SemanticError.UnknownIdentifier("missingLeft"))
                  case other => fail(s"Expected failed left operand reference, got $other")
                }
                op.value shouldBe TypedInfo.Error(SemanticError.UnknownIdentifier("missingLeft"))
                right.value match {
                  case TypedPhase.Reference(id) =>
                    id.value shouldBe TypedInfo.Error(SemanticError.UnknownIdentifier("missingRight"))
                  case other => fail(s"Expected failed right operand reference, got $other")
                }
              case other => fail(s"Expected Call.Infix recovery node, got $other")
            }
          }
        }

        it("accumulates TypeArgumentArityMismatch alongside nested argument errors") {
          val code = "sampleVectorInt().map[Int, String](missingArg)"
          val res = typeCheckHof(code)
          res should haveErrorOfType[SemanticError.TypeArgumentArityMismatch]
          res should haveErrorOfType[SemanticError.UnknownIdentifier]
        }

        it("continues type checking surrounding block statements after erroneous calls") {
          val code =
            """{
              |  val badCall = 41.nonExistentMethod(missingArg);
              |  val okVal = 43 + 47;
              |  val badType: String = okVal;
              |  okVal
              |}""".stripMargin
          val res = typeCheck(code)
          res should haveErrorOfType[SemanticError.NoSuchMethod]
          res should haveErrorOfType[SemanticError.UnknownIdentifier]
          res should haveErrorOfType[SemanticError.TypeMismatch]

          res.attributed.properType shouldBe CoreTypes.IntT
          res.attributed.value match {
            case TypedPhase.Block(decls, result) =>
              decls.size shouldBe 3
              result.properType shouldBe CoreTypes.IntT
            case other => fail(s"Expected Block, got $other")
          }
        }
      }
    }
  }
}
