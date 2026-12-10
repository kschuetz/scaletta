package software.kes.scaletta.internal.semantics

import org.scalatest.funspec.AnyFunSpec
import org.scalatest.matchers.should.Matchers
import software.kes.scaletta.api._
import software.kes.scaletta.internal.ScalettaFacade
import software.kes.scaletta.internal.ast._
import software.kes.scaletta.internal.desugar.Desugarer
import software.kes.scaletta.internal.parser.Parser
import software.kes.scaletta.internal.reader.SourceReader
import software.kes.scaletta.internal.reporting.{LineMap, LineMapBuilder, Pos}
import software.kes.scaletta.internal.runtime.CoreTypes
import software.kes.scaletta.internal.scanner.{IdentifierPolicy, Scanner}

final class CallCheckerSpec extends AnyFunSpec with Matchers with SemanticsTestFixture {
  private val scaletta: ScalettaFacade = Scaletta.create().asInstanceOf[ScalettaFacade]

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

      // TODO: fix this
      ignore("infers Map get and transformation pipeline") {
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
  }

  private def typeCheck(source: String): TypeCheckingResult = {
    val reader = SourceReader.create(source.iterator, LineMapBuilder.create(LineMap.create()))
    val scanner = Scanner.create(reader, IdentifierPolicy.Default)
    val parsed = Parser.create().parse(scanner).value.getOrElse(fail(s"Failed to parse: $source"))
    val desugared = Desugarer.create().desugar(parsed.value)
    val linker = Linker.create(scaletta.universe, ImportScope.default)
    val linked = linker.link(desugared)
    val typeChecker = TypeChecker.create(scaletta.universe)
    typeChecker.typeCheck(Pos(linked, parsed.begin, parsed.end))
  }
}
