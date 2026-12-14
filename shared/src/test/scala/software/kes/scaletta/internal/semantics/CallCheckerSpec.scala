package software.kes.scaletta.internal.semantics

import org.scalatest.funspec.AnyFunSpec
import org.scalatest.matchers.should.Matchers
import software.kes.scaletta.api._
import software.kes.scaletta.internal.ast._
import software.kes.scaletta.internal.runtime.CoreTypes

final class CallCheckerSpec extends AnyFunSpec with Matchers with SemanticsTestFixture {

  describe("CallChecker") {
    describe("arithmetic and method overloads") {
      it("resolves infix arithmetic operators to MethodCall") {
        val res = typeCheck("41 + 43")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.IntT
        res.attributed.value match {
          case TypedPhase.Call.Infix(left, op, _, right) =>
            left.properType shouldBe CoreTypes.IntT
            right.properType shouldBe CoreTypes.IntT
            op.value shouldBe a[TypedInfo.MethodCall]
          case other => fail(s"Expected Infix Call, got $other")
        }
      }

      it("resolves comparison operators returning Boolean") {
        val res = typeCheck("41 < 43")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.BooleanT
      }

      it("records SemanticError on incompatible method arguments") {
        val res = typeCheck("41 + \"invalid\"")
        res.hasErrors shouldBe true
        res.errors.exists(_.value.isInstanceOf[SemanticError.NoSuchMethod]) shouldBe true
      }
    }

    describe("right-associative and left-associative sequence infix operators") {
      it("resolves right-associative infix operator +: with right receiver and left argument") {
        val res = typeCheckHof("41 +: sampleVectorInt()")
        res.hasErrors shouldBe false
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        res.attributed.properType shouldBe expectedVecInt
        res.attributed.value match {
          case TypedPhase.Call.Infix(left, op, _, right) =>
            left.properType shouldBe CoreTypes.IntT
            right.properType shouldBe expectedVecInt
            op.value shouldBe a[TypedInfo.MethodCall]
          case other => fail(s"Expected Infix Call, got $other")
        }
      }

      it("resolves right-associative infix operator :: with right receiver and left argument") {
        val res = typeCheckHof("41 :: sampleListInt()")
        res.hasErrors shouldBe false
        val expectedListInt = TypeApplier.fromNode(hofFixture.listT).applyAll(CoreTypes.IntT)
        res.attributed.properType shouldBe expectedListInt
      }

      it("resolves right-associative infix operator :: on Nil receiver") {
        val res = typeCheckHof("41 :: Nil")
        res.hasErrors shouldBe false
        val expectedListInt = TypeApplier.fromNode(hofFixture.listT).applyAll(CoreTypes.IntT)
        res.attributed.properType shouldBe expectedListInt
      }

      it("resolves chained right-associative infix operator :: on Nil") {
        val res = typeCheckHof("41 :: 43 :: Nil")
        res.hasErrors shouldBe false
        val expectedListInt = TypeApplier.fromNode(hofFixture.listT).applyAll(CoreTypes.IntT)
        res.attributed.properType shouldBe expectedListInt
      }

      it("resolves right-associative infix operator ::: with right receiver and left argument") {
        val res = typeCheckHof("sampleListInt() ::: sampleListInt()")
        res.hasErrors shouldBe false
        val expectedListInt = TypeApplier.fromNode(hofFixture.listT).applyAll(CoreTypes.IntT)
        res.attributed.properType shouldBe expectedListInt
      }

      it("resolves right-associative infix operator ::: on Nil receiver") {
        val res = typeCheckHof("sampleListInt() ::: Nil")
        res.hasErrors shouldBe false
        val expectedListInt = TypeApplier.fromNode(hofFixture.listT).applyAll(CoreTypes.IntT)
        res.attributed.properType shouldBe expectedListInt
      }

      it("resolves explicit :: method call on Nil") {
        val res = typeCheckHof("Nil.::(41)")
        res.hasErrors shouldBe false
        val expectedListInt = TypeApplier.fromNode(hofFixture.listT).applyAll(CoreTypes.IntT)
        res.attributed.properType shouldBe expectedListInt
      }

      it("resolves explicit ::: method call on Nil") {
        val res = typeCheckHof("Nil.:::(sampleListInt())")
        res.hasErrors shouldBe false
        val expectedListInt = TypeApplier.fromNode(hofFixture.listT).applyAll(CoreTypes.IntT)
        res.attributed.properType shouldBe expectedListInt
      }

      it("resolves left-associative infix operator :+ with left receiver and right argument") {
        val res = typeCheckHof("sampleVectorInt() :+ 41")
        res.hasErrors shouldBe false
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        res.attributed.properType shouldBe expectedVecInt
      }

      it("resolves infix operator ++ with left receiver and right argument") {
        val res = typeCheckHof("sampleVectorInt() ++ sampleVectorInt()")
        res.hasErrors shouldBe false
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        res.attributed.properType shouldBe expectedVecInt
      }
    }

    describe("bidirectional type flow for closures") {
      it("infers parameter and return types for unannotated receiver lambda (Some(41).map(x => x + 2))") {
        val res = typeCheckHof("Some(41).map(x => x + 2)")
        res.hasErrors shouldBe false
        val expectedOptInt = TypeApplier.fromNode(hofFixture.optionT).applyAll(CoreTypes.IntT)
        res.attributed.properType shouldBe expectedOptInt
        assertNoTypeVariables(res.attributed)
      }

      it("infers chained higher-order invocations (Vector(\"41\", \"43\").map(s => s.length).filter(n => n > 1))") {
        val res = typeCheckHof("Vector(\"41\", \"43\").map(s => s.length).filter(n => n > 1)")
        res.hasErrors shouldBe false
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        res.attributed.properType shouldBe expectedVecInt
        assertNoTypeVariables(res.attributed)
      }

      it("infers multi-parameter closures in curried methods (Vector(41, 43).foldLeft(0)((acc, el) => acc + el))") {
        val res = typeCheckHof("Vector(41, 43).foldLeft(0)((acc, el) => acc + el)")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.IntT
        assertNoTypeVariables(res.attributed)
      }

      it("supports explicit parameter ascriptions aligning with expected types (Some(41).map((x: Int) => x.toString))") {
        val res = typeCheckHof("Some(41).map((x: Int) => x.toString)")
        res.hasErrors shouldBe false
        val expectedOptStr = TypeApplier.fromNode(hofFixture.optionT).applyAll(CoreTypes.StringT)
        res.attributed.properType shouldBe expectedOptStr
        assertNoTypeVariables(res.attributed)
      }

      it("records SemanticError.TypeMismatch when closure return type does not match expected result type") {
        val res = typeCheckHof("Vector(41, 43).filter(x => \"invalid\")")
        res.hasErrors shouldBe true
        res.errors.exists(_.value.isInstanceOf[SemanticError.TypeMismatch]) shouldBe true
      }

      it("preserves monomorphic fast-path and standard diagnostic behavior for ground call sites") {
        val rAdd = typeCheckHof("41 + 43")
        rAdd.hasErrors shouldBe false
        rAdd.attributed.properType shouldBe CoreTypes.IntT
        assertNoTypeVariables(rAdd.attributed)

        val rComp = typeCheckHof("41 < 43")
        rComp.hasErrors shouldBe false
        rComp.attributed.properType shouldBe CoreTypes.BooleanT
        assertNoTypeVariables(rComp.attributed)

        val rErr = typeCheckHof("41 + \"invalid\"")
        rErr.hasErrors shouldBe true
        rErr.errors.exists(_.value.isInstanceOf[SemanticError.NoSuchMethod]) shouldBe true
      }

      it("infers single generator comprehension with map") {
        val res = typeCheckHof("for { x <- Some(41) } yield x + 41")
        res.hasErrors shouldBe false
        val expectedOptInt = TypeApplier.fromNode(hofFixture.optionT).applyAll(CoreTypes.IntT)
        res.attributed.properType shouldBe expectedOptInt
        assertNoTypeVariables(res.attributed)
      }

      it("infers multi-generator Option comprehension with flatMap and map") {
        val res = typeCheckHof("for { a <- Some(41); b <- Some(43) } yield a + b")
        res.hasErrors shouldBe false
        val expectedOptInt = TypeApplier.fromNode(hofFixture.optionT).applyAll(CoreTypes.IntT)
        res.attributed.properType shouldBe expectedOptInt
        assertNoTypeVariables(res.attributed)
      }

      it("infers multi-stage Option pipeline with filter map and getOrElse") {
        val res = typeCheckHof("Some(41).filter(x => x > 0).map(x => x.toString).getOrElse(\"fallback\")")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.StringT
        assertNoTypeVariables(res.attributed)
      }

      it("infers multi-stage Vector pipeline with map filter and foldLeft") {
        val res = typeCheckHof("Vector(\"41\", \"43\", \"47\").map(s => s.length).filter(len => len > 1).foldLeft(0)((acc, n) => acc + n)")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.IntT
        assertNoTypeVariables(res.attributed)
      }

      it("infers Map get and transformation pipeline") {
        val res = typeCheckHof("sampleMap().get(\"key\").map(v => v + 1)")
        res.hasErrors shouldBe false
        val expectedOptInt = TypeApplier.fromNode(hofFixture.optionT).applyAll(CoreTypes.IntT)
        res.attributed.properType shouldBe expectedOptInt
        assertNoTypeVariables(res.attributed)
      }

      it("infers multi-generator Vector comprehension with filter guards") {
        val res = typeCheckHof(
          """for {
            |  x <- Vector(41, 43, 47)
            |  if x > 41
            |  y <- Vector(53, 59)
            |  if y > x
            |} yield (x, y)""".stripMargin
        )
        res.hasErrors shouldBe false
        val tupleT = Type.tuple(CoreTypes.IntT, CoreTypes.IntT)
        val expectedVecTuple = TypeApplier.fromNode(hofFixture.vectorT).applyAll(tupleT)
        res.attributed.properType shouldBe expectedVecTuple
        assertNoTypeVariables(res.attributed)
      }
    }

    describe("explicit type arguments on native calls") {
      it("resolves static factory with explicit type arguments (Vector.empty[Int]())") {
        val res = typeCheckHof("Vector.empty[Int]()")
        res.hasErrors shouldBe false
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        res.attributed.properType shouldBe expectedVecInt
        assertNoTypeVariables(res.attributed)
      }

      it("resolves static factory with explicit type arguments without parens (Vector.empty[Int])") {
        val res = typeCheckHof("Vector.empty[Int]")
        res.hasErrors shouldBe false
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        res.attributed.properType shouldBe expectedVecInt
        assertNoTypeVariables(res.attributed)
      }

      it("resolves root function with explicit type arguments (emptyVector[String]())") {
        val res = typeCheckHof("emptyVector[String]()")
        res.hasErrors shouldBe false
        val expectedVecStr = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.StringT)
        res.attributed.properType shouldBe expectedVecStr
        assertNoTypeVariables(res.attributed)
      }

      it("resolves root function with explicit type arguments without parens (emptyVector[String])") {
        val res = typeCheckHof("emptyVector[String]")
        res.hasErrors shouldBe false
        val expectedVecStr = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.StringT)
        res.attributed.properType shouldBe expectedVecStr
        assertNoTypeVariables(res.attributed)
      }

      it("resolves multiple explicit type arguments (invariantFactory[String, Int]())") {
        val res = typeCheckHof("invariantFactory[String, Int]()")
        res.hasErrors shouldBe false
        val expectedMap = TypeApplier.fromNode(hofFixture.mapT).applyAll(CoreTypes.StringT, CoreTypes.IntT)
        res.attributed.properType shouldBe expectedMap
        assertNoTypeVariables(res.attributed)
      }

      it("resolves multiple explicit type arguments without parens (invariantFactory[String, Int])") {
        val res = typeCheckHof("invariantFactory[String, Int]")
        res.hasErrors shouldBe false
        val expectedMap = TypeApplier.fromNode(hofFixture.mapT).applyAll(CoreTypes.StringT, CoreTypes.IntT)
        res.attributed.properType shouldBe expectedMap
        assertNoTypeVariables(res.attributed)
      }

      it("resolves complex applied types as arguments (emptyVector[Option[Int]]())") {
        val res = typeCheckHof("emptyVector[Option[Int]]()")
        res.hasErrors shouldBe false
        val expectedOptInt = TypeApplier.fromNode(hofFixture.optionT).applyAll(CoreTypes.IntT)
        val expectedVecOptInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(expectedOptInt)
        res.attributed.properType shouldBe expectedVecOptInt
        assertNoTypeVariables(res.attributed)
      }

      it("resolves instance method with explicit type arguments (opt.getOrElseWidened[Any](43))") {
        val res = typeCheckHof("Some(41).getOrElseWidened[Any](\"fallback\")")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.AnyT
        assertNoTypeVariables(res.attributed)
      }

      it("resolves multi-parameter-group methods with explicit type arguments (Vector(41, 43).foldLeft[Int]...)") {
        val res = typeCheckHof("Vector(41, 43).foldLeft[Int](0)((acc, el) => acc + el)")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.IntT
        assertNoTypeVariables(res.attributed)
      }

      ignore("propagates widened accumulator type in multi-parameter-group method (Vector(41, 43).foldLeft[String]... )") {
        val res = typeCheckHof("Vector(41, 43).foldLeft[String](\"\")((acc, el) => acc + el.toString)")
        res.hasErrors shouldBe false
        res.attributed.properType shouldBe CoreTypes.StringT
        assertNoTypeVariables(res.attributed)
      }

      it("infers unconstrained type variable from contextual expected return type (val v: Vector[Int] = Vector.empty())") {
        val res = typeCheckHof("{ val v: Vector[Int] = Vector.empty(); v }")
        res.hasErrors shouldBe false
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        res.attributed.properType shouldBe expectedVecInt
        assertNoTypeVariables(res.attributed)
      }

      it("infers unconstrained type variable from contextual expected type for root functions") {
        val res = typeCheckHof("{ val v: Vector[String] = emptyVector(); v }")
        res.hasErrors shouldBe false
        val expectedVecStr = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.StringT)
        res.attributed.properType shouldBe expectedVecStr
        assertNoTypeVariables(res.attributed)
      }

      it("infers invariant type parameters when contextual expected type is available") {
        val res = typeCheckHof("{ val m: Map[String, Int] = invariantFactory(); m }")
        res.hasErrors shouldBe false
        val expectedMap = TypeApplier.fromNode(hofFixture.mapT).applyAll(CoreTypes.StringT, CoreTypes.IntT)
        res.attributed.properType shouldBe expectedMap
        assertNoTypeVariables(res.attributed)
      }

      it("grounds unconstrained covariant type parameter to Nothing when no context is provided") {
        val res = typeCheckHof("{ val v = Vector.empty(); v }")
        res.hasErrors shouldBe false
        val expectedVecNothing = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.NothingT)
        res.attributed.properType shouldBe expectedVecNothing
        assertNoTypeVariables(res.attributed)
      }

      it("reports TypeArgumentArityMismatch when supplied type argument count exceeds candidate") {
        val res = typeCheckHof("Vector.empty[Int, String]()")
        res.hasErrors shouldBe true
        res.errors.exists { err =>
          err.value match {
            case SemanticError.TypeArgumentArityMismatch(expected, actual) =>
              expected == 1 && actual == 2
            case _ => false
          }
        } shouldBe true
      }

      it("reports TypeArgumentArityMismatch when supplied type argument count is fewer than candidate") {
        val res = typeCheckHof("invariantFactory[String]()")
        res.hasErrors shouldBe true
        res.errors.exists { err =>
          err.value match {
            case SemanticError.TypeArgumentArityMismatch(expected, actual) =>
              expected == 2 && actual == 1
            case _ => false
          }
        } shouldBe true
      }

      it("reports TypeResolution error for unresolvable type in type argument") {
        val res = typeCheckHof("Vector.empty[NonExistentType]()")
        res.hasErrors shouldBe true
        res.errors.exists(_.value.isInstanceOf[SemanticError.TypeResolution]) shouldBe true
      }

      it("reports error when value arguments conflict with explicit type argument") {
        val res = typeCheckHof("Vector(41, 43).foldLeft[Int](\"invalid\")((acc, el) => acc + el)")
        res.hasErrors shouldBe true
        res.errors.exists { err =>
          err.value match {
            case _: SemanticError.TypeMismatch | _: SemanticError.NoSuchMethod => true
            case _ => false
          }
        } shouldBe true
      }

      it("reports UnresolvedTypeParameter when an invariant type parameter cannot be inferred without context") {
        val res = typeCheckHof("{ val m = invariantFactory(); m }")
        res.hasErrors shouldBe true
        res.errors.exists(_.value.isInstanceOf[SemanticError.UnresolvedTypeParameter]) shouldBe true
      }
    }

    describe("polymorphic variadics and splat unification") {
      it("infers least upper bound with numeric widening for heterogeneous arguments") {
        val res = typeCheckHof("variadicVector(41, 2.5, 43)")
        res.hasErrors shouldBe false
        val expectedVecDouble = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.DoubleT)
        res.attributed.properType shouldBe expectedVecDouble
        assertNoTypeVariables(res.attributed)
      }

      it("infers common supertype Any for heterogeneous mixed types") {
        val res = typeCheckHof("variadicVector(\"scaletta\", 41)")
        res.hasErrors shouldBe false
        val expectedVecAny = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.AnyT)
        res.attributed.properType shouldBe expectedVecAny
        assertNoTypeVariables(res.attributed)
      }

      it("infers exact element type for homogeneous variadic calls") {
        val res = typeCheckHof("variadicVector(41, 43, 47)")
        res.hasErrors shouldBe false
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        res.attributed.properType shouldBe expectedVecInt
        assertNoTypeVariables(res.attributed)
      }

      it("grounds empty variadic calls via contextual type") {
        val res = typeCheckHof("{ val v: Vector[Int] = variadicVector(); v }")
        res.hasErrors shouldBe false
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        res.attributed.properType shouldBe expectedVecInt
        assertNoTypeVariables(res.attributed)
      }

      it("grounds empty variadic calls to Nothing without contextual type") {
        val res = typeCheckHof("{ val v = variadicVector(); v }")
        res.hasErrors shouldBe false
        val expectedVecNothing = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.NothingT)
        res.attributed.properType shouldBe expectedVecNothing
        assertNoTypeVariables(res.attributed)
      }

      it("deconstructs splatted collection argument to match variadic parameter") {
        val res = typeCheckHof("{ val xs = sampleVectorInt(); variadicVector(xs: _*) }")
        res.hasErrors shouldBe false
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        res.attributed.properType shouldBe expectedVecInt
        assertNoTypeVariables(res.attributed)
      }

      it("deconstructs splatted List and Seq arguments to match variadic parameter") {
        val resList = typeCheckHof("{ val xs = sampleListInt(); variadicVector(xs: _*) }")
        resList.hasErrors shouldBe false
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        resList.attributed.properType shouldBe expectedVecInt
        assertNoTypeVariables(resList.attributed)
      }

      it("deconstructs splatted Nil argument to match variadic parameter") {
        val res = typeCheckHof("{ val xs = sampleNil(); variadicVector(xs: _*) }")
        res.hasErrors shouldBe false
        val expectedVecNothing = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.NothingT)
        res.attributed.properType shouldBe expectedVecNothing
        assertNoTypeVariables(res.attributed)
      }

      it("deconstructs splatted collection in multi-argument variadic functions") {
        val res = typeCheckHof("{ val list1 = sampleVectorInt(); val list2 = sampleVectorInt(); concat(list1, list2: _*) }")
        res.hasErrors shouldBe false
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        res.attributed.properType shouldBe expectedVecInt
        assertNoTypeVariables(res.attributed)
      }

      it("reports SplatNonCollection diagnostic when splatting non-collection types") {
        val res = typeCheckHof("{ val x = 41; variadicVector(x: _*) }")
        res.hasErrors shouldBe true
        res.errors.exists { err =>
          err.value match {
            case SemanticError.SplatNonCollection(actual) => actual == CoreTypes.IntT
            case _ => false
          }
        } shouldBe true
      }

      it("reports SplatNonCollection diagnostic when splatting non-Seq types such as Option, Map, or Set") {
        val resOpt = typeCheckHof("{ val opt = Some(41); variadicVector(opt: _*) }")
        resOpt.hasErrors shouldBe true
        resOpt.errors.exists { err =>
          err.value match {
            case SemanticError.SplatNonCollection(_) => true
            case _ => false
          }
        } shouldBe true

        val resMap = typeCheckHof("{ val m = sampleMap(); variadicVector(m: _*) }")
        resMap.hasErrors shouldBe true
        resMap.errors.exists { err =>
          err.value match {
            case SemanticError.SplatNonCollection(_) => true
            case _ => false
          }
        } shouldBe true

        val resSet = typeCheckHof("{ val s = sampleSetInt(); variadicVector(s: _*) }")
        resSet.hasErrors shouldBe true
        resSet.errors.exists { err =>
          err.value match {
            case SemanticError.SplatNonCollection(_) => true
            case _ => false
          }
        } shouldBe true
      }

      it("reports NoSuchFunction when splat is applied to non-variadic function parameter") {
        val res = typeCheckHof("{ val xs = sampleVectorInt(); fixedFunc(xs: _*) }")
        res.hasErrors shouldBe true
        res.errors.exists(_.value.isInstanceOf[SemanticError.NoSuchFunction]) shouldBe true
      }
    }

    describe("higher-order overload disambiguation") {
      describe("compatible higher-order overloads") {
        it("infers lambda parameter type and resolves to Int => String overload") {
          val res = typeCheckHof("hoMatching(x => x.toString)")
          res.hasErrors shouldBe false
          res.attributed.properType shouldBe CoreTypes.StringT
          assertNoTypeVariables(res.attributed)
        }

        it("infers lambda parameter type and resolves to Int => Int overload") {
          val res = typeCheckHof("hoMatching(x => x + 1)")
          res.hasErrors shouldBe false
          res.attributed.properType shouldBe CoreTypes.IntT
          assertNoTypeVariables(res.attributed)
        }

        it("resolves instance method call with matching higher-order overloads") {
          val res1 = typeCheckHof("41.hoMethodMatching(x => x.toString)")
          res1.hasErrors shouldBe false
          res1.attributed.properType shouldBe CoreTypes.StringT
          assertNoTypeVariables(res1.attributed)

          val res2 = typeCheckHof("41.hoMethodMatching(x => x + 1)")
          res2.hasErrors shouldBe false
          res2.attributed.properType shouldBe CoreTypes.IntT
          assertNoTypeVariables(res2.attributed)
        }
      }

      describe("conflicting higher-order overloads") {
        it("reports AmbiguousCall when unascribed lambda is passed to divergent parameter overloads") {
          val res = typeCheckHof("hoDivergent(x => x.toString)")
          res.hasErrors shouldBe true
          res.errors.exists { err =>
            err.value match {
              case SemanticError.AmbiguousCall("hoDivergent", 2) => true
              case _ => false
            }
          } shouldBe true
        }

        it("reports AmbiguousCall when unascribed lambda with body operations is passed to divergent parameter overloads") {
          val res = typeCheckHof("hoDivergent(x => x + 1)")
          res.hasErrors shouldBe true
          res.errors.exists { err =>
            err.value match {
              case SemanticError.AmbiguousCall("hoDivergent", 2) => true
              case _ => false
            }
          } shouldBe true
        }

        it("reports AmbiguousCall on method call when unascribed lambda is passed to divergent parameter overloads") {
          val res = typeCheckHof("41.hoMethodDivergent(x => x.toString)")
          res.hasErrors shouldBe true
          res.errors.exists { err =>
            err.value match {
              case SemanticError.AmbiguousCall("hoMethodDivergent", 2) => true
              case _ => false
            }
          } shouldBe true
        }

        it("successfully disambiguates when explicit parameter type ascription matches Double") {
          val res = typeCheckHof("hoDivergent((x: Double) => x.toString)")
          res.hasErrors shouldBe false
          res.attributed.properType shouldBe CoreTypes.DoubleT
          assertNoTypeVariables(res.attributed)
        }

        it("successfully disambiguates when explicit parameter type ascription matches Int") {
          val res = typeCheckHof("hoDivergent((x: Int) => x.toString)")
          res.hasErrors shouldBe false
          res.attributed.properType shouldBe CoreTypes.StringT
          assertNoTypeVariables(res.attributed)
        }

        it("successfully disambiguates method call when explicit parameter type ascription is provided") {
          val res = typeCheckHof("41.hoMethodDivergent((x: Double) => x.toString)")
          res.hasErrors shouldBe false
          res.attributed.properType shouldBe CoreTypes.DoubleT
          assertNoTypeVariables(res.attributed)
        }
      }
    }

    describe("Runtime Context Propagation") {
      it("accumulates required runtime context from a single polymorphic function call") {
        val res = typeCheckHof("contextualIdentity(41)")
        res.hasErrors shouldBe false
        res.requiredContexts shouldBe Set(RuntimeContextId(1))
        assertGroundTree(res.attributed)
      }

      it("accumulates required runtime context from curried polymorphic function call") {
        val res = typeCheckHof("contextualCurried(41)(\"hello\")")
        res.hasErrors shouldBe false
        res.requiredContexts shouldBe Set(RuntimeContextId(3))
        assertGroundTree(res.attributed)
      }

      it("accumulates required runtime context from infix polymorphic call") {
        val res = typeCheckHof("contextualInfix(41, 43)")
        res.hasErrors shouldBe false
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
        res.hasErrors shouldBe false
        res.requiredContexts shouldBe Set(RuntimeContextId(1), RuntimeContextId(2), RuntimeContextId(3))
        assertGroundTree(res.attributed)
      }

      it("accumulates required runtime contexts from contextual calls inside lambda bodies") {
        val res = typeCheckHof("sampleVectorInt.foldLeft(0)((acc, el) => acc + contextualIdentity(el))")
        res.hasErrors shouldBe false
        res.requiredContexts shouldBe Set(RuntimeContextId(1))
        assertGroundTree(res.attributed)
      }
    }

    describe("named arguments and default parameter values") {
      describe("success cases") {
        it("aligns mixed positional and named arguments in declaration order") {
          val res = typeCheck("{ def greet(prefix: String, name: String): String = prefix; greet(\"Hello\", name = \"World\") }")
          res.hasErrors shouldBe false
          res.errors shouldBe empty
          res.attributed.properType shouldBe CoreTypes.StringT
          val emittedArgs = res.attributed.value match {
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
          val res = typeCheck("{ def configure(host: String, port: Int, ssl: Boolean): String = host; configure(ssl = true, host = \"localhost\", port = 8080) }")
          res.hasErrors shouldBe false
          res.errors shouldBe empty
          res.attributed.properType shouldBe CoreTypes.StringT
          val emittedArgs = res.attributed.value match {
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
          val res = typeCheck("{ def connect(host: String, port: Int = 4141, timeout: Int = 5000): String = host; connect(\"127.0.0.1\") }")
          res.hasErrors shouldBe false
          res.errors shouldBe empty
          res.attributed.properType shouldBe CoreTypes.StringT
          val emittedArgs = res.attributed.value match {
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
          val res = typeCheck("{ def query(sql: String, limit: Int = 10, offset: Int = 0, timeout: Int = 30): String = sql; query(\"SELECT 1\", offset = 20) }")
          res.hasErrors shouldBe false
          res.errors shouldBe empty
          res.attributed.properType shouldBe CoreTypes.StringT
          val emittedArgs = res.attributed.value match {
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
          val res = typeCheck("{ def transform(fallback: Int, fn: Int => Int): Int = fn(fallback); transform(fn = x => x + 1, fallback = 41) }")
          res.hasErrors shouldBe false
          res.errors shouldBe empty
          res.attributed.properType shouldBe CoreTypes.IntT
          val emittedArgs = res.attributed.value match {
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
      }

      describe("failure cases") {
        it("reports PositionalAfterNamed and MissingArgument on trailing unnamed arguments") {
          val res = typeCheck("{ def configure(host: String, port: Int, ssl: Boolean): String = host; configure(host = \"localhost\", 8080, true) }")
          res.hasErrors shouldBe true
          res.errors.count(_.value.isInstanceOf[SemanticError.PositionalAfterNamed]) shouldBe 2
          res.errors.exists(_.value == SemanticError.MissingArgument("port", "configure")) shouldBe true
          res.errors.exists(_.value == SemanticError.MissingArgument("ssl", "configure")) shouldBe true
        }

        it("reports UnknownParameterName when named argument is absent from formals") {
          val res = typeCheck("{ def greet(prefix: String, name: String): String = prefix; greet(title = \"Dr\", name = \"Alice\") }")
          res.hasErrors shouldBe true
          res.errors.exists(_.value == SemanticError.UnknownParameterName("title", "greet")) shouldBe true
        }

        it("reports DuplicateArgument when a formal parameter is bound more than once") {
          val res1 = typeCheck("{ def greet(prefix: String, name: String): String = prefix; greet(\"Hello\", prefix = \"Hi\") }")
          res1.hasErrors shouldBe true
          res1.errors.exists(_.value == SemanticError.DuplicateArgument("prefix")) shouldBe true

          val res2 = typeCheck("{ def greet(prefix: String, name: String): String = prefix; greet(name = \"A\", name = \"B\") }")
          res2.hasErrors shouldBe true
          res2.errors.exists(_.value == SemanticError.DuplicateArgument("name")) shouldBe true
        }

        it("reports MissingArgument when required parameter without default is omitted") {
          val res = typeCheck("{ def configure(host: String, port: Int, ssl: Boolean): String = host; configure(host = \"localhost\", ssl = true) }")
          res.hasErrors shouldBe true
          res.errors.exists(_.value == SemanticError.MissingArgument("port", "configure")) shouldBe true
        }
      }

      describe("behavioral locks") {
        it("reports NoSuchFunction when group count differs, not defaulting, and splices when empty group is supplied") {
          val res1 = typeCheck("{ def f(a: Int)(b: Int = 1): Int = a; f(1) }")
          res1.hasErrors shouldBe true
          res1.errors.exists(_.value.isInstanceOf[SemanticError.NoSuchFunction]) shouldBe true
          res1.errors.exists(_.value.isInstanceOf[SemanticError.MissingArgument]) shouldBe false

          val res2 = typeCheck("{ def f(a: Int)(b: Int = 1): Int = a; f(1)() }")
          res2.hasErrors shouldBe false
          res2.errors shouldBe empty
          res2.attributed.properType shouldBe CoreTypes.IntT
          val args2 = res2.attributed.value match {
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
          val resExtra = typeCheck("{ val fn: Int => Int = x => x; fn(1, 43) }")
          resExtra.hasErrors shouldBe true
          resExtra.errors.exists { e =>
            e.value match {
              case SemanticError.TooManyArguments("fn", 1, 2) => true
              case _ => false
            }
          } shouldBe true
          resExtra.errors.exists(_.value.isInstanceOf[SemanticError.NoSuchFunction]) shouldBe false

          val resNamed = typeCheck("{ val fn: Int => Int = x => x; fn(x = 1) }")
          resNamed.hasErrors shouldBe true
          resNamed.errors.exists { e =>
            e.value match {
              case SemanticError.UnknownParameterName("x", "fn") => true
              case _ => false
            }
          } shouldBe true

          val resShort = typeCheck("{ val fn: (Int, Int) => Int = (a, b) => a + b; fn(1) }")
          resShort.hasErrors shouldBe true
          resShort.errors.exists { e =>
            e.value match {
              case SemanticError.NoSuchFunction("fn", _) => true
              case _ => false
            }
          } shouldBe true
          resShort.errors.exists(_.value.isInstanceOf[SemanticError.MissingArgument]) shouldBe false
        }
      }

      describe("apply method delegation on objects") {
        it("resolves direct call on local object variable to apply method") {
          val res = typeCheckHof("{ val m = sampleMap(); m(\"key\") }")
          res.hasErrors shouldBe false
          res.errors shouldBe empty
          res.attributed.properType shouldBe CoreTypes.IntT
          res.attributed.value match {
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
          val res = typeCheckHof("sampleMap()(\"key\")")
          res.hasErrors shouldBe false
          res.errors shouldBe empty
          res.attributed.properType shouldBe CoreTypes.IntT
          res.attributed.value match {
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
          val res = typeCheckHof("{ val m = sampleMap(); m(key = \"key\") }")
          res.hasErrors shouldBe false
          res.errors shouldBe empty
          res.attributed.properType shouldBe CoreTypes.IntT
        }

        it("reports NotCallable when calling an object whose type does not have an apply method") {
          val res = typeCheckHof("{ val x = 41; x(43) }")
          res.hasErrors shouldBe true
          res.errors.exists { e =>
            e.value match {
              case SemanticError.NotCallable(tpe) => tpe == CoreTypes.IntT
              case _ => false
            }
          } shouldBe true
        }

        it("reports NoSuchMethod when calling an object with apply with incompatible argument types") {
          val res = typeCheckHof("{ val m = sampleMap(); m(41) }")
          res.hasErrors shouldBe true
          res.errors.exists { e =>
            e.value match {
              case SemanticError.NoSuchMethod(_, "apply", _) => true
              case _ => false
            }
          } shouldBe true
        }

        it("reports error when calling an object with apply with too many arguments") {
          val res = typeCheckHof("{ val m = sampleMap(); m(\"key\", 41) }")
          res.hasErrors shouldBe true
        }
      }
    }
  }
}
