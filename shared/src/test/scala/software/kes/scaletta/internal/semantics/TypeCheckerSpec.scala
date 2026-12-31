package software.kes.scaletta.internal.semantics

import org.scalatest.funspec.AnyFunSpec
import org.scalatest.matchers.should.Matchers
import software.kes.scaletta.api._
import software.kes.scaletta.internal.ScalettaFacade
import software.kes.scaletta.internal.ast._
import software.kes.scaletta.internal.interpolators._
import software.kes.scaletta.internal.runtime.CoreTypes

final class TypeCheckerSpec extends AnyFunSpec with Matchers with SemanticsTestFixture {

  describe("TypeChecker") {
    describe("literals and references") {
      it("attributes literal primitives with their exact types") {
        val rInt = typeCheck("41").shouldSucceed
        rInt.properType shouldBe CoreTypes.IntT

        val rStr = typeCheck("\"scaletta\"").shouldSucceed
        rStr.properType shouldBe CoreTypes.StringT

        val rBool = typeCheck("true").shouldSucceed
        rBool.properType shouldBe CoreTypes.BooleanT

        val rNull = typeCheck("null").shouldSucceed
        rNull.properType shouldBe CoreTypes.NullT

        val rUnit = typeCheck("()").shouldSucceed
        rUnit.properType shouldBe CoreTypes.UnitT
      }

      it("attributes tuples and single elements") {
        val rTup = typeCheck("(41, \"scaletta\")").shouldSucceed
        rTup.properType shouldBe Type.tuple(CoreTypes.IntT, CoreTypes.StringT)
      }
    }


    describe("type ascription") {
      it("validates successful ascription") {
        val res = typeCheck("41: Any").shouldSucceed
        res.properType shouldBe CoreTypes.AnyT
      }

      it("reports TypeMismatch on invalid ascription") {
        typeCheck("41: String") should haveErrorOfType[SemanticError.TypeMismatch]
      }

      it("reports TypeResolution error on unknown type ascription") {
        typeCheck("41: NonExistentType") should haveErrorOfType[SemanticError.TypeResolution]
      }
    }

    describe("conditional expressions and branch unification") {
      it("unifies identical branch types") {
        val res = typeCheck("if (true) 41 else 43").shouldSucceed
        res.properType shouldBe CoreTypes.IntT
      }

      it("computes least upper bound for diverse branch types") {
        val res = typeCheck("if (true) 41 else \"scaletta\"").shouldSucceed
        val lub = defaultScaletta.universe.typeUniverse.hierarchy.leastUpperBound(CoreTypes.IntT, CoreTypes.StringT)
        res.properType shouldBe lub
      }

      it("reports ConditionNotBoolean when condition is not boolean") {
        typeCheck("if (41) \"yes\" else \"no\"") should haveErrorOfType[SemanticError.ConditionNotBoolean]
      }
    }

    describe("lambda expressions") {
      it("types lambda parameters and body") {
        val res = typeCheck("(x: Int) => x + 1").shouldSucceed
        res.properType shouldBe Type.Function(Vector(CoreTypes.IntT), CoreTypes.IntT)
      }

      it("infers unannotated lambda parameter type from expected function type") {
        val res = typeCheck("(x => x + 1): (Int => Int)").shouldSucceed
        res.properType shouldBe Type.Function(Vector(CoreTypes.IntT), CoreTypes.IntT)
        res.value match {
          case TypedPhase.Typed(lambdaAttr, _) =>
            lambdaAttr.properType shouldBe Type.Function(Vector(CoreTypes.IntT), CoreTypes.IntT)
            lambdaAttr.value match {
              case TypedPhase.Lambda(params, body) =>
                params.size shouldBe 1
                params.head.properType shouldBe CoreTypes.IntT
                params.head.value.name.properType shouldBe CoreTypes.IntT
                params.head.value.name.value match {
                  case TypedInfo.Local(_, _, name, kind, tpe) =>
                    name shouldBe "x"
                    kind shouldBe LocalBindingKind.Parameter
                    tpe shouldBe CoreTypes.IntT
                  case other => fail(s"Expected TypedInfo.Local, got $other")
                }
                body.properType shouldBe CoreTypes.IntT
              case other => fail(s"Expected Lambda, got $other")
            }
          case other => fail(s"Expected Typed, got $other")
        }
      }

      it("infers unannotated multi-parameter lambda types from expected function type") {
        val res = typeCheck("((a, b) => a + b): ((Int, Int) => Int)").shouldSucceed
        res.properType shouldBe Type.Function(Vector(CoreTypes.IntT, CoreTypes.IntT), CoreTypes.IntT)
        res.value match {
          case TypedPhase.Typed(lambdaAttr, _) =>
            lambdaAttr.properType shouldBe Type.Function(Vector(CoreTypes.IntT, CoreTypes.IntT), CoreTypes.IntT)
            lambdaAttr.value match {
              case TypedPhase.Lambda(params, _) =>
                params.size shouldBe 2
                params(0).properType shouldBe CoreTypes.IntT
                params(1).properType shouldBe CoreTypes.IntT
              case other => fail(s"Expected Lambda, got $other")
            }
          case other => fail(s"Expected Typed, got $other")
        }
      }

      it("defaults unannotated lambda parameter to Any when no expected function type is present") {
        val res = typeCheck("x => x").shouldSucceed
        res.properType shouldBe Type.Function(Vector(CoreTypes.AnyT), CoreTypes.AnyT)
      }

      it("reports LambdaArityMismatch when parameter count differs from expected function type") {
        typeCheck("((x, y) => x + y): (Int => Int)") should haveErrorOfType[SemanticError.LambdaArityMismatch]
        typeCheck("(x => x): ((Int, Int) => Int)") should haveErrorOfType[SemanticError.LambdaArityMismatch]
      }

      it("reports TypeMismatch when lambda body return type does not match expected return type") {
        typeCheck("((x: Int) => \"scaletta\"): (Int => Int)") should haveErrorOfType[SemanticError.TypeMismatch]
      }

      it("reports TypeMismatch when explicit lambda parameter type is incompatible with expected parameter type") {
        typeCheck("((x: String) => 41): (Int => Int)") should haveErrorOfType[SemanticError.TypeMismatch]
      }

      it("reports TypeResolution error on unknown lambda parameter type") {
        typeCheck("(x: UnknownType) => 41") should haveErrorOfType[SemanticError.TypeResolution]
      }

      it("propagates expected function type through if/else conditional branches") {
        val res = typeCheck("(if (true) x => x + 1 else x => x + 2): (Int => Int)").shouldSucceed
        res.properType shouldBe Type.Function(Vector(CoreTypes.IntT), CoreTypes.IntT)
      }

      it("propagates expected function type through match expression case bodies") {
        val res = typeCheck(
          """(41 match {
            |  case 41 => x => x + 1
            |  case _ => x => x + 2
            |}): (Int => Int)""".stripMargin
        ).shouldSucceed
        res.properType shouldBe Type.Function(Vector(CoreTypes.IntT), CoreTypes.IntT)
      }

      it("propagates expected function type through block trailing result expressions") {
        val res = typeCheck(
          """({
            |  val offset = 41
            |  x => x + offset
            |}): (Int => Int)""".stripMargin
        ).shouldSucceed
        res.properType shouldBe Type.Function(Vector(CoreTypes.IntT), CoreTypes.IntT)
      }

      it("propagates expected tuple of function types into tuple elements") {
        val res = typeCheck("((x => x + 1, y => y + 2)): ((Int => Int, Int => Int))").shouldSucceed
        res.properType shouldBe Type.tuple(Type.Function(Vector(CoreTypes.IntT), CoreTypes.IntT), Type.Function(Vector(CoreTypes.IntT), CoreTypes.IntT))
      }
    }

    describe("interpolated strings") {
      it("attributes standard s interpolator and preserves segment source bounds") {
        val res = typeCheck("s\"value is ${41} rest\"").shouldSucceed
        res.properType shouldBe CoreTypes.StringT
        res.value match {
          case TypedPhase.InterpolatedString(interpolator, leading, segments) =>
            interpolator shouldBe LinkedInterpolator.S
            leading.isDefined shouldBe true
            leading.foreach { l =>
              l.value shouldBe "value is "
              l.properType shouldBe CoreTypes.StringT
            }
            segments.size shouldBe 1
            segments.head.expression.properType shouldBe CoreTypes.IntT
            segments.head.trailing.isDefined shouldBe true
            segments.head.trailing.foreach { t =>
              t.value shouldBe " rest"
              t.properType shouldBe CoreTypes.StringT
            }
            segments.head.format shouldBe None
          case other => fail(s"Expected InterpolatedString, got $other")
        }
      }

      it("attributes f interpolator with format specifier preservation") {
        val res = typeCheck("f\"num: ${41}%04d done\"").shouldSucceed
        res.properType shouldBe CoreTypes.StringT
        res.value match {
          case TypedPhase.InterpolatedString(interpolator, leading, segments) =>
            interpolator shouldBe LinkedInterpolator.F
            leading.isDefined shouldBe true
            leading.foreach { l =>
              l.value shouldBe "num: "
              l.properType shouldBe CoreTypes.StringT
            }
            segments.size shouldBe 1
            segments.head.expression.properType shouldBe CoreTypes.IntT
            segments.head.format.isDefined shouldBe true
            segments.head.format.foreach { fmt =>
              fmt.properType shouldBe CoreTypes.StringT
            }
            segments.head.trailing.isDefined shouldBe true
            segments.head.trailing.foreach { t =>
              t.value shouldBe " done"
              t.properType shouldBe CoreTypes.StringT
            }
          case other => fail(s"Expected InterpolatedString, got $other")
        }
      }

      it("attributes custom interpolator with custom return type") {
        val customDefinition = CustomInterpolator(
          CoreTypes.IntT,
          FunctionImpl.intResult(_ => 41)
        )
        val customModule: ScalettaModule[Unit] =
          ScalettaModule.interpolatorsOnly { registry =>
            registry.registerInterpolator(Name("customCount"), customDefinition)
          }
        val customScaletta = Scaletta.builder
          .addModule(customModule)
          .build
          .asInstanceOf[ScalettaFacade]

        val res = typeCheck("customCount\"items: ${43}\"", customScaletta.universe).shouldSucceed
        res.properType shouldBe CoreTypes.IntT
      }

      it("records semantic error on unknown interpolator") {
        typeCheck("unknown\"val: ${41}\"") should haveErrorOfType[SemanticError.NoSuchInterpolator]
      }
    }

    describe("match expressions") {
      it("unifies case body types in exhaustive matches") {
        val res = typeCheck(
          """(41, "test") match {
            |  case (x, y) => x
            |}""".stripMargin
        ).shouldSucceed
        res.properType shouldBe CoreTypes.IntT
      }

      it("reports InexhaustiveMatch when match is not exhaustive") {
        typeCheck(
          """41 match {
            |  case 43 => "forty-three"
            |}""".stripMargin
        ) should haveErrorOfType[SemanticError.InexhaustiveMatch]
      }

      it("locates inexhaustive matches on the scrutinee in both semantic paths") {
        val source = "{\n  val value = 41;\n  true match {\n    case true => value;\n    case false if true => 43\n  }\n}"
        val result = typeCheck(source)
        val errors = result.errors.filter(_.value match {
          case _: SemanticError.InexhaustiveMatch => true
          case _ => false
        })

        errors.map(_.positionTuple) shouldBe Vector((22, 25))
        errors.head.value shouldBe SemanticError.InexhaustiveMatch("missing: false")

        val desugaredResult = typeCheckDesugared(source)
        desugaredResult.errors.filter(_.value match {
          case _: SemanticError.InexhaustiveMatch => true
          case _ => false
        }).map(_.positionTuple) shouldBe Vector((22, 25))

        val publicErrors = defaultScaletta.compile(source).errors
        publicErrors should have size 1
        publicErrors.head.message shouldBe "Match expression is not exhaustive: missing: false"
        publicErrors.head.begin shouldBe Position.of(3, 3)
        publicErrors.head.end shouldBe Position.of(3, 6)
      }

      it("locates an inexhaustive empty match on its scrutinee") {
        val source = "41 match {}"
        val result = typeCheck(source)
        val errors = result.errors.filter(_.value match {
          case _: SemanticError.InexhaustiveMatch => true
          case _ => false
        })

        errors.map(_.positionTuple) shouldBe Vector((0, 1))

        val publicErrors = defaultScaletta.compile(source).errors
        publicErrors should have size 1
        publicErrors.head.begin shouldBe Position.of(1, 1)
        publicErrors.head.end shouldBe Position.of(1, 2)
      }

      it("locates typed-expression mismatches on the offending expression") {
        val source = "{\n  41: String\n}"
        val results = Vector(typeCheck(source), typeCheckDesugared(source))

        results.foreach { result =>
          val errors = result.errors.filter(_.value == SemanticError.TypeMismatch(CoreTypes.StringT, CoreTypes.IntT))
          errors.map(_.positionTuple) shouldBe Vector((4, 5))
        }

        val publicErrors = defaultScaletta.compile(source).errors
        publicErrors should have size 1
        publicErrors.head.begin shouldBe Position.of(2, 3)
        publicErrors.head.end shouldBe Position.of(2, 4)
      }

      it("locates a lambda result mismatch on the body expression") {
        val source = "{ def accept(f: Int => String): Unit = (); accept((x: Int) => 41) }"
        val results = Vector(typeCheck(source), typeCheckDesugared(source))

        results.foreach { result =>
          val errors = result.errors.filter(_.value == SemanticError.TypeMismatch(CoreTypes.StringT, CoreTypes.IntT))
          errors.map(_.positionTuple) shouldBe Vector((62, 63))
        }
      }

      it("reports UnreachableCase when a case is redundant") {
        typeCheck(
          """41 match {
            |  case _ => "first"
            |  case x => "second"
            |}""".stripMargin
        ) should haveErrorOfType[SemanticError.UnreachableCase]
      }

      it("binds pattern variables into scope for both guard and body expressions") {
        val res = typeCheck(
          """41 match {
            |  case x if x > 0 => x + 1
            |  case _ => 0
            |}""".stripMargin
        ).shouldSucceed
        res.properType shouldBe CoreTypes.IntT
      }

      it("reports ConditionNotBoolean when a pattern guard is not Boolean") {
        typeCheck(
          """41 match {
            |  case x if 43 => x
            |  case _ => 0
            |}""".stripMargin
        ) should haveErrorOfType[SemanticError.ConditionNotBoolean]
      }

      it("does not let guarded cases shadow subsequent cases or satisfy exhaustiveness") {
        val res = typeCheck(
          """41 match {
            |  case _ if true => "guarded"
            |  case _ => "fallback"
            |}""".stripMargin
        ).shouldSucceed
        res.properType shouldBe CoreTypes.StringT

        typeCheck(
          """true match {
            |  case true if true => 1
            |  case false => 2
            |}""".stripMargin
        ) should haveErrorOfType[SemanticError.InexhaustiveMatch]
      }

      it("reports a guarded case as unreachable after an unguarded total case") {
        typeCheck(
          """41 match {
            |  case _ => "first"
            |  case x if true => "second"
            |}""".stripMargin
        ) should haveErrorOfType[SemanticError.UnreachableCase]
      }

      it("computes least upper bound of diverse case body types") {
        val res = typeCheck(
          """41 match {
            |  case 41 => 43
            |  case _ => "scaletta"
            |}""".stripMargin
        ).shouldSucceed
        val lub = defaultScaletta.universe.typeUniverse.hierarchy.leastUpperBound(CoreTypes.IntT, CoreTypes.StringT)
        res.properType shouldBe lub
      }

      it("propagates expected type into case bodies") {
        val res = typeCheck(
          """(41 match {
            |  case 41 => (x => x + 1)
            |  case _ => (x => x + 2)
            |}): (Int => Int)""".stripMargin
        ).shouldSucceed
        res.properType shouldBe Type.Function(Vector(CoreTypes.IntT), CoreTypes.IntT)
      }
    }

    describe("bidirectional type flow for closures") {
      it("infers parameter and return types for unannotated receiver lambda (Some(41).map(x => x + 2))") {
        val res = typeCheckHof("Some(41).map(x => x + 2)").shouldSucceed
        val expectedOptInt = TypeApplier.fromNode(hofFixture.optionT).applyAll(CoreTypes.IntT)
        res.properType shouldBe expectedOptInt
        assertNoTypeVariables(res)
      }

      it("infers chained higher-order invocations (Vector(\"41\", \"43\").map(s => s.length).filter(n => n > 1))") {
        val res = typeCheckHof("Vector(\"41\", \"43\").map(s => s.length).filter(n => n > 1)").shouldSucceed
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        res.properType shouldBe expectedVecInt
        assertNoTypeVariables(res)
      }

      it("infers multi-parameter closures in curried methods (Vector(41, 43).foldLeft(0)((acc, el) => acc + el))") {
        val res = typeCheckHof("Vector(41, 43).foldLeft(0)((acc, el) => acc + el)").shouldSucceed
        res.properType shouldBe CoreTypes.IntT
        assertNoTypeVariables(res)
      }

      it("supports explicit parameter ascriptions aligning with expected types (Some(41).map((x: Int) => x.toString))") {
        val res = typeCheckHof("Some(41).map((x: Int) => x.toString)").shouldSucceed
        val expectedOptStr = TypeApplier.fromNode(hofFixture.optionT).applyAll(CoreTypes.StringT)
        res.properType shouldBe expectedOptStr
        assertNoTypeVariables(res)
      }

      it("records SemanticError.TypeMismatch when closure return type does not match expected result type") {
        typeCheckHof("Vector(41, 43).filter(x => \"invalid\")") should haveErrorOfType[SemanticError.TypeMismatch]
      }

      it("preserves monomorphic fast-path and standard diagnostic behavior for ground call sites") {
        val rAdd = typeCheckHof("41 + 43").shouldSucceed
        rAdd.properType shouldBe CoreTypes.IntT
        assertNoTypeVariables(rAdd)

        val rComp = typeCheckHof("41 < 43").shouldSucceed
        rComp.properType shouldBe CoreTypes.BooleanT
        assertNoTypeVariables(rComp)

        typeCheckHof("41 + \"invalid\"") should haveErrorOfType[SemanticError.NoSuchMethod]
      }

      it("infers single generator comprehension with map") {
        val res = typeCheckHof("for { x <- Some(41) } yield x + 41").shouldSucceed
        val expectedOptInt = TypeApplier.fromNode(hofFixture.optionT).applyAll(CoreTypes.IntT)
        res.properType shouldBe expectedOptInt
        assertNoTypeVariables(res)
      }

      it("infers multi-generator Option comprehension with flatMap and map") {
        val res = typeCheckHof("for { a <- Some(41); b <- Some(43) } yield a + b").shouldSucceed
        val expectedOptInt = TypeApplier.fromNode(hofFixture.optionT).applyAll(CoreTypes.IntT)
        res.properType shouldBe expectedOptInt
        assertNoTypeVariables(res)
      }

      it("infers multi-stage Option pipeline with filter map and getOrElse") {
        val res = typeCheckHof("Some(41).filter(x => x > 0).map(x => x.toString).getOrElse(\"fallback\")").shouldSucceed
        res.properType shouldBe CoreTypes.StringT
        assertNoTypeVariables(res)
      }

      it("infers multi-stage Vector pipeline with map filter and foldLeft") {
        val res = typeCheckHof("Vector(\"41\", \"43\", \"47\").map(s => s.length).filter(len => len > 1).foldLeft(0)((acc, n) => acc + n)").shouldSucceed
        res.properType shouldBe CoreTypes.IntT
        assertNoTypeVariables(res)
      }

      it("infers Map get and transformation pipeline") {
        val res = typeCheckHof("sampleMap().get(\"key\").map(v => v + 1)").shouldSucceed
        val expectedOptInt = TypeApplier.fromNode(hofFixture.optionT).applyAll(CoreTypes.IntT)
        res.properType shouldBe expectedOptInt
        assertNoTypeVariables(res)
      }

      it("infers multi-generator Vector comprehension with filter guards") {
        val res = typeCheckHof(
          """for {
            |  x <- Vector(41, 43, 47)
            |  if x > 41
            |  y <- Vector(53, 59)
            |  if y > x
            |} yield (x, y)""".stripMargin
        ).shouldSucceed
        val tupleT = Type.tuple(CoreTypes.IntT, CoreTypes.IntT)
        val expectedVecTuple = TypeApplier.fromNode(hofFixture.vectorT).applyAll(tupleT)
        res.properType shouldBe expectedVecTuple
        assertNoTypeVariables(res)
      }
    }

    describe("explicit type arguments on native calls") {
      it("resolves static factory with explicit type arguments (Vector.empty[Int]())") {
        val res = typeCheckHof("Vector.empty[Int]()").shouldSucceed
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        res.properType shouldBe expectedVecInt
        assertNoTypeVariables(res)
      }

      it("resolves static factory with explicit type arguments without parens (Vector.empty[Int])") {
        val res = typeCheckHof("Vector.empty[Int]").shouldSucceed
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        res.properType shouldBe expectedVecInt
        assertNoTypeVariables(res)
      }

      it("resolves root function with explicit type arguments (emptyVector[String]())") {
        val res = typeCheckHof("emptyVector[String]()").shouldSucceed
        val expectedVecStr = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.StringT)
        res.properType shouldBe expectedVecStr
        assertNoTypeVariables(res)
      }

      it("resolves root function with explicit type arguments without parens (emptyVector[String])") {
        val res = typeCheckHof("emptyVector[String]").shouldSucceed
        val expectedVecStr = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.StringT)
        res.properType shouldBe expectedVecStr
        assertNoTypeVariables(res)
      }

      it("resolves multiple explicit type arguments (invariantFactory[String, Int]())") {
        val res = typeCheckHof("invariantFactory[String, Int]()").shouldSucceed
        val expectedMap = TypeApplier.fromNode(hofFixture.mapT).applyAll(CoreTypes.StringT, CoreTypes.IntT)
        res.properType shouldBe expectedMap
        assertNoTypeVariables(res)
      }

      it("resolves multiple explicit type arguments without parens (invariantFactory[String, Int])") {
        val res = typeCheckHof("invariantFactory[String, Int]").shouldSucceed
        val expectedMap = TypeApplier.fromNode(hofFixture.mapT).applyAll(CoreTypes.StringT, CoreTypes.IntT)
        res.properType shouldBe expectedMap
        assertNoTypeVariables(res)
      }

      it("resolves complex applied types as arguments (emptyVector[Option[Int]]())") {
        val res = typeCheckHof("emptyVector[Option[Int]]()").shouldSucceed
        val expectedOptInt = TypeApplier.fromNode(hofFixture.optionT).applyAll(CoreTypes.IntT)
        val expectedVecOptInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(expectedOptInt)
        res.properType shouldBe expectedVecOptInt
        assertNoTypeVariables(res)
      }

      it("resolves instance method with explicit type arguments (opt.getOrElseWidened[Any](43))") {
        val res = typeCheckHof("Some(41).getOrElseWidened[Any](\"fallback\")").shouldSucceed
        res.properType shouldBe CoreTypes.AnyT
        assertNoTypeVariables(res)
      }

      it("resolves multi-parameter-group methods with explicit type arguments (Vector(41, 43).foldLeft[Int]...)") {
        val res = typeCheckHof("Vector(41, 43).foldLeft[Int](0)((acc, el) => acc + el)").shouldSucceed
        res.properType shouldBe CoreTypes.IntT
        assertNoTypeVariables(res)
      }

      it("propagates widened accumulator type in multi-parameter-group method (Vector(41, 43).foldLeft[String]... )") {
        val res = typeCheckHof("Vector(41, 43).foldLeft[String](\"\")((acc, el) => acc + el.toString)").shouldSucceed
        res.properType shouldBe CoreTypes.StringT
        assertNoTypeVariables(res)
      }

      it("infers unconstrained type variable from contextual expected return type (val v: Vector[Int] = Vector.empty())") {
        val res = typeCheckHof("{ val v: Vector[Int] = Vector.empty(); v }").shouldSucceed
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        res.properType shouldBe expectedVecInt
        assertNoTypeVariables(res)
      }

      it("infers unconstrained type variable from contextual expected type for root functions") {
        val res = typeCheckHof("{ val v: Vector[String] = emptyVector(); v }").shouldSucceed
        val expectedVecStr = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.StringT)
        res.properType shouldBe expectedVecStr
        assertNoTypeVariables(res)
      }

      it("infers invariant type parameters when contextual expected type is available") {
        val res = typeCheckHof("{ val m: Map[String, Int] = invariantFactory(); m }").shouldSucceed
        val expectedMap = TypeApplier.fromNode(hofFixture.mapT).applyAll(CoreTypes.StringT, CoreTypes.IntT)
        res.properType shouldBe expectedMap
        assertNoTypeVariables(res)
      }

      it("grounds unconstrained covariant type parameter to Nothing when no context is provided") {
        val res = typeCheckHof("{ val v = Vector.empty(); v }").shouldSucceed
        val expectedVecNothing = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.NothingT)
        res.properType shouldBe expectedVecNothing
        assertNoTypeVariables(res)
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
        val res = typeCheckHof("variadicVector(41, 2.5, 43)").shouldSucceed
        val expectedVecDouble = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.DoubleT)
        res.properType shouldBe expectedVecDouble
        assertNoTypeVariables(res)
      }

      it("infers common supertype Any for heterogeneous mixed types") {
        val res = typeCheckHof("variadicVector(\"scaletta\", 41)").shouldSucceed
        val expectedVecAny = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.AnyT)
        res.properType shouldBe expectedVecAny
        assertNoTypeVariables(res)
      }

      it("infers exact element type for homogeneous variadic calls") {
        val res = typeCheckHof("variadicVector(41, 43, 47)").shouldSucceed
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        res.properType shouldBe expectedVecInt
        assertNoTypeVariables(res)
      }

      it("grounds empty variadic calls via contextual type") {
        val res = typeCheckHof("{ val v: Vector[Int] = variadicVector(); v }").shouldSucceed
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        res.properType shouldBe expectedVecInt
        assertNoTypeVariables(res)
      }

      it("grounds empty variadic calls to Nothing without contextual type") {
        val res = typeCheckHof("{ val v = variadicVector(); v }").shouldSucceed
        val expectedVecNothing = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.NothingT)
        res.properType shouldBe expectedVecNothing
        assertNoTypeVariables(res)
      }

      it("deconstructs splatted collection argument to match variadic parameter") {
        val res = typeCheckHof("{ val xs = sampleVectorInt(); variadicVector(xs: _*) }").shouldSucceed
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        res.properType shouldBe expectedVecInt
        assertNoTypeVariables(res)
      }

      it("deconstructs splatted List and Seq arguments to match variadic parameter") {
        val resList = typeCheckHof("{ val xs = sampleListInt(); variadicVector(xs: _*) }").shouldSucceed
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        resList.properType shouldBe expectedVecInt
        assertNoTypeVariables(resList)

        val resSeq = typeCheckHof("{ val xs = sampleSeqInt(); variadicVector(xs: _*) }").shouldSucceed
        resSeq.properType shouldBe expectedVecInt
        assertNoTypeVariables(resSeq)
      }

      it("deconstructs splatted Nil argument to match variadic parameter") {
        val res = typeCheckHof("{ val xs = sampleNil(); variadicVector(xs: _*) }").shouldSucceed
        val expectedVecNothing = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.NothingT)
        res.properType shouldBe expectedVecNothing
        assertNoTypeVariables(res)
      }

      it("deconstructs splatted collection in multi-argument variadic functions") {
        val res = typeCheckHof("{ val list1 = sampleVectorInt(); val list2 = sampleVectorInt(); concat(list1, list2: _*) }").shouldSucceed
        val expectedVecInt = TypeApplier.fromNode(hofFixture.vectorT).applyAll(CoreTypes.IntT)
        res.properType shouldBe expectedVecInt
        assertNoTypeVariables(res)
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

    describe("higher-order overload disambiguation") {
      describe("compatible higher-order overloads") {
        it("infers lambda parameter type and resolves to Int => String overload") {
          val res = typeCheckHof("hoMatching(x => x.toString)").shouldSucceed
          res.properType shouldBe CoreTypes.StringT
          assertNoTypeVariables(res)
        }

        it("infers lambda parameter type and resolves to Int => Int overload") {
          val res = typeCheckHof("hoMatching(x => x + 1)").shouldSucceed
          res.properType shouldBe CoreTypes.IntT
          assertNoTypeVariables(res)
        }

        it("resolves instance method call with matching higher-order overloads") {
          val res1 = typeCheckHof("41.hoMethodMatching(x => x.toString)").shouldSucceed
          res1.properType shouldBe CoreTypes.StringT
          assertNoTypeVariables(res1)

          val res2 = typeCheckHof("41.hoMethodMatching(x => x + 1)").shouldSucceed
          res2.properType shouldBe CoreTypes.IntT
          assertNoTypeVariables(res2)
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
          val res = typeCheckHof("hoDivergent((x: Double) => x.toString)").shouldSucceed
          res.properType shouldBe CoreTypes.DoubleT
          assertNoTypeVariables(res)
        }

        it("successfully disambiguates when explicit parameter type ascription matches Int") {
          val res = typeCheckHof("hoDivergent((x: Int) => x.toString)").shouldSucceed
          res.properType shouldBe CoreTypes.StringT
          assertNoTypeVariables(res)
        }

        it("successfully disambiguates method call when explicit parameter type ascription is provided") {
          val res = typeCheckHof("41.hoMethodDivergent((x: Double) => x.toString)").shouldSucceed
          res.properType shouldBe CoreTypes.DoubleT
          assertNoTypeVariables(res)
        }
      }

      describe("overload resolution with inferred local variable types") {
        it("resolves overload when unannotated local val function is passed as argument") {
          val resStr = typeCheckHof("{ val fn = (x: Int) => x.toString; hoMatching(fn) }").shouldSucceed
          resStr.properType shouldBe CoreTypes.StringT
          assertNoTypeVariables(resStr)

          val resInt = typeCheckHof("{ val fn = (x: Int) => x + 1; hoMatching(fn) }").shouldSucceed
          resInt.properType shouldBe CoreTypes.IntT
          assertNoTypeVariables(resInt)
        }

        it("resolves method overload on local receiver with unannotated local val function argument") {
          val res = typeCheckHof("{ val num = 41; val fn = (x: Int) => x.toString; num.hoMethodMatching(fn) }").shouldSucceed
          res.properType shouldBe CoreTypes.StringT
          assertNoTypeVariables(res)
        }

        it("resolves fixed vs variadic overload with unannotated local val and lazy val strings") {
          val resVal = typeCheckHof("{ val msg = \"scaletta\"; fixedAndVarOverload(msg) }").shouldSucceed
          resVal.properType shouldBe CoreTypes.StringT
          assertNoTypeVariables(resVal)

          val resLazy = typeCheckHof("{ lazy val msg = \"scaletta\"; fixedAndVarOverload(msg) }").shouldSucceed
          resLazy.properType shouldBe CoreTypes.StringT
          assertNoTypeVariables(resLazy)
        }

        it("resolves divergent overload when local val has explicit parameter type") {
          val res = typeCheckHof("{ val fn = (x: Double) => x.toString; hoDivergent(fn) }").shouldSucceed
          res.properType shouldBe CoreTypes.DoubleT
          assertNoTypeVariables(res)
        }
      }
    }

    describe("Ground Attributed AST Invariants") {
      it("guarantees strictly ground types across all AST nodes in generic collection operations") {
        val res = typeCheckHof("sampleVectorInt.foldLeft(0)((acc, el) => acc + el)").shouldSucceed
        res.properType shouldBe CoreTypes.IntT
        assertGroundTree(res)
      }

      it("guarantees strictly ground types across all AST nodes in Option getOrElse expressions") {
        val res = typeCheckHof("Some(41).getOrElse(43)").shouldSucceed
        res.properType shouldBe CoreTypes.IntT
        assertGroundTree(res)
      }

      it("guarantees strictly ground types across Map lookup and fallback expressions") {
        val res = typeCheckHof("sampleMap.get(\"key\").getOrElse(41)").shouldSucceed
        res.properType shouldBe CoreTypes.IntT
        assertGroundTree(res)
      }

      it("guarantees strictly ground types in infix polymorphic calls") {
        val res = typeCheckHof("concat(sampleVectorInt, 43)").shouldSucceed
        assertGroundTree(res)
      }

      it("guarantees strictly ground types for unconstrained fallback types (empty collections)") {
        val res = typeCheckHof("emptyVector()").shouldSucceed
        assertGroundTree(res)
      }

      it("guarantees strictly ground types in blocks with def and val bindings") {
        val res = typeCheckHof(
          """{
            |  val v = sampleVectorInt
            |  def doubleFirst(vec: Vector[Int]): Int = 41
            |  doubleFirst(v)
            |}""".stripMargin
        ).shouldSucceed
        assertGroundTree(res)
      }

      it("guarantees strictly ground types in match expressions with typed patterns and ascriptions") {
        val res = typeCheckHof(
          """(Some(41): Option[Int]) match {
            |  case Some(n: Int) => n
            |  case None => 0
            |}""".stripMargin
        ).shouldSucceed
        assertGroundTree(res)
      }

      it("guarantees strictly ground types in As alias pattern bindings") {
        val res = typeCheckHof(
          """{
            |  val v @ (x, y) = (41, 43)
            |  v
            |}""".stripMargin
        ).shouldSucceed
        assertGroundTree(res)
      }

      it("guarantees strictly ground types across higher-order function overload calls") {
        val res = typeCheckHof("hoMatching((x: Int) => \"res\")").shouldSucceed
        assertGroundTree(res)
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

    describe("end-to-end combinators, desugared pipelines, and complex resolution") {
      it("infers multi-generator Vector comprehension desugared into flatMap and map") {
        val res = typeCheckHof(
          """for {
            |  x <- Vector(1, 2, 3)
            |  y <- Vector("a", "b")
            |} yield (x, y)""".stripMargin
        ).shouldSucceed
        val tupleT = Type.tuple(CoreTypes.IntT, CoreTypes.StringT)
        val expectedVecTuple = TypeApplier.fromNode(hofFixture.vectorT).applyAll(tupleT)
        res.properType shouldBe expectedVecTuple
        assertGroundTree(res)
      }

      it("infers generators with if guards and intermediate val bindings") {
        val res = typeCheckHof(
          """for {
            |  x <- Vector(1, 2, 3)
            |  if x > 1
            |  y = x * 2
            |  z <- Vector("a", "b")
            |} yield (y, z)""".stripMargin
        ).shouldSucceed
        val tupleT = Type.tuple(CoreTypes.IntT, CoreTypes.StringT)
        val expectedVecTuple = TypeApplier.fromNode(hofFixture.vectorT).applyAll(tupleT)
        res.properType shouldBe expectedVecTuple
        assertGroundTree(res)
      }

      it("infers fluent method pipelines across chained transformations and tuple folds") {
        val res = typeCheckHof(
          """sampleVectorInt
            |  .filter(x => x > 0)
            |  .map(x => (x, x.toString))
            |  .foldLeft(0)((acc, pair) => acc + pair._1)""".stripMargin
        ).shouldSucceed
        res.properType shouldBe CoreTypes.IntT
        assertGroundTree(res)
      }

      it("infers multi-type-parameter curried method calls propagating type parameters across parameter groups") {
        val res = typeCheckHof("map2(Some(41), Some(\"scaletta\"))((a, b) => a + b.length)").shouldSucceed
        val expectedOptInt = TypeApplier.fromNode(hofFixture.optionT).applyAll(CoreTypes.IntT)
        res.properType shouldBe expectedOptInt
        assertGroundTree(res)
      }

      it("reports TypeMismatch when lambda return type does not match expected predicate type") {
        typeCheckHof("sampleVectorInt.filter(x => \"invalid\")") should haveErrorOfType[SemanticError.TypeMismatch]
      }

      it("reports NoSuchFunction or NoSuchMethod on mismatched argument arity in curried calls") {
        typeCheckHof("map2(Some(41))") should haveErrorOfType[SemanticError.NoSuchFunction]
      }

      it("reports AmbiguousCall when overloaded method receives ambiguous unascribed lambda") {
        typeCheckHof("hoDivergent(x => x)") should haveErrorOfType[SemanticError.AmbiguousCall]
      }
    }

    describe("currying and multi-parameter group invocations") {
      it("types multi-parameter group local def declarations and full invocations") {
        val res = typeCheck(
          """{
            |  def multiply(a: Int)(b: Int): Int = a * b;
            |  multiply(41)(43)
            |}""".stripMargin
        ).shouldSucceed
        res.properType shouldBe CoreTypes.IntT
        assertGroundTree(res)
      }

      it("types partial application of local def with remaining curried function type") {
        val res = typeCheck(
          """{
            |  def multiply(a: Int)(b: Int): Int = a * b;
            |  val times41 = multiply(41);
            |  times41(43)
            |}""".stripMargin
        ).shouldSucceed
        res.properType shouldBe CoreTypes.IntT
        assertGroundTree(res)
      }

      it("attributes unapplied local def reference with full curried function type") {
        val res = typeCheck(
          """{
            |  def format3(prefix: String)(value: Int)(suffix: String): String = prefix + value + suffix;
            |  val f = format3;
            |  f(">>")(47)("<<")
            |}""".stripMargin
        ).shouldSucceed
        res.properType shouldBe CoreTypes.StringT
        assertGroundTree(res)
      }

      it("supports passing curried local def to higher-order functions") {
        val res = typeCheck(
          """{
            |  def applyCurried(f: Int => Int => Int, x: Int, y: Int): Int = f(x)(y);
            |  def add(a: Int)(b: Int): Int = a + b;
            |  applyCurried(add, 41, 43)
            |}""".stripMargin
        ).shouldSucceed
        res.properType shouldBe CoreTypes.IntT
        assertGroundTree(res)
      }

      it("supports chained invocations on nested lambda values") {
        val res = typeCheck(
          """{
            |  val add3 = (a: Int) => (b: Int) => (c: Int) => a + b + c;
            |  add3(41)(43)(47)
            |}""".stripMargin
        ).shouldSucceed
        res.properType shouldBe CoreTypes.IntT
        assertGroundTree(res)
      }
    }
  }
}
