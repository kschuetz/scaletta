package software.kes.scaletta.internal.semantics

import org.scalatest.funspec.AnyFunSpec
import org.scalatest.matchers.should.Matchers
import software.kes.scaletta.api._
import software.kes.scaletta.internal.ast._
import software.kes.scaletta.internal.parser.ParseError
import software.kes.scaletta.internal.reporting.{CharIndex, Pos}
import software.kes.scaletta.internal.runtime.CoreTypes

final class BlockCheckerSpec extends AnyFunSpec with Matchers with SemanticsTestFixture {

  private val checkingPaths: Vector[String => TypeCheckingResult] = Vector(
    source => typeCheck(source),
    source => typeCheckDesugared(source)
  )

  private def assertRecoveredBlock(result: TypeCheckingResult, declarationCount: Int): Unit = {
    result.attributed.value match {
      case TypedPhase.Block(declarations, blockResult) =>
        declarations should have size declarationCount
        declarations.foreach(_.properType shouldBe CoreTypes.UnitT)
        blockResult.properType shouldBe CoreTypes.IntT
      case other => fail(s"Expected typed block, got $other")
    }
  }

  describe("BlockChecker") {
    describe("block declarations and lexical scoping") {
      it("propagates inferred types sequentially across val declarations") {
        val attributed = typeCheck("{ val a = 41; val b = a + 2; b }").shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("binds variables from tuple destructuring in val declarations") {
        val attributed = typeCheck("{ val (x, y) = (41, \"hello\"); x }").shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("reports RefutableValPattern when val pattern is not irrefutable") {
        val res = typeCheck("{ val (x, 41) = (43, 47); x }")
        res should haveErrorOfType[SemanticError.RefutableValPattern]
      }

      it("supports local def declarations with explicit return types") {
        val attributed = typeCheck("{ def add(x: Int, y: Int): Int = x + y; add(41, 43) }").shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("reports TypeMismatch when def body does not match declared return type") {
        val res = typeCheck("{ def bad(): String = 41; bad() }")
        res should haveErrorOfType[SemanticError.TypeMismatch]
      }

      it("reports TypeResolution error on unknown def return type") {
        val res = typeCheck("{ def bad(): UnknownType = 41; bad() }")
        res should haveErrorOfType[SemanticError.TypeResolution]
      }

      it("reports TypeResolution error on unknown def parameter type") {
        val res = typeCheck("{ def bad(x: UnknownType): Int = 41; bad(43) }")
        res should haveErrorOfType[SemanticError.TypeResolution]
      }

      it("propagates expected function type into val rhs with explicit type ascription") {
        val attributed = typeCheck("{ val f: Int => Int = x => x + 1; f(41) }").shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("propagates expected function type into lazy val rhs with explicit type ascription") {
        val attributed = typeCheck("{ lazy val f: Int => Int = x => x + 1; f(41) }").shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("propagates expected function type into local def body with explicit return type") {
        val attributed = typeCheck("{ def getF(): Int => Int = x => x + 1; val f = getF(); f(41) }").shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("propagates expected function type into parameter default value") {
        val attributed = typeCheck("{ def applyF(x: Int, f: Int => Int = y => y + 1): Int = f(x); applyF(41) }").shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }
    }

    describe("declaration error recovery") {
      it("keeps val and lazy val bindings usable after an unresolved rhs") {
        val sources = Vector(
          ("{ val failed: Int = missingVal; val downstream = failed; val valid = 43; valid }", "missingVal", false),
          ("{ lazy val failed: Int = missingLazyVal; val downstream = failed; val valid = 47; valid }", "missingLazyVal", true)
        )

        checkingPaths.foreach { check =>
          sources.foreach { case (source, missingName, isLazy) =>
            val result = check(source)
            val errors = result.shouldFail
            errors.map(_.value) shouldBe Vector(SemanticError.UnknownIdentifier(missingName))
            errors.head.begin shouldBe CharIndex(source.indexOf(missingName))
            errors.head.end shouldBe CharIndex(source.indexOf(missingName) + missingName.length - 1)
            assertRecoveredBlock(result, declarationCount = 3)
            result.attributed.value match {
              case TypedPhase.Block(declarations, _) =>
                declarations.head.value match {
                  case TypedPhase.Declaration.Val(_, _) if !isLazy => isLazy shouldBe false
                  case TypedPhase.Declaration.LazyVal(_, _) if isLazy => isLazy shouldBe true
                  case other => fail(s"Unexpected failed declaration: $other")
                }
                declarations(1).value match {
                  case TypedPhase.Declaration.Val(_, rhs) => rhs.properType shouldBe CoreTypes.IntT
                  case other => fail(s"Expected downstream val, got $other")
                }
                declarations(2).value shouldBe a[TypedPhase.Declaration.Val[Attributed]]
              case other => fail(s"Expected typed block, got $other")
            }
          }
        }
      }

      it("keeps val and lazy val declarations recoverable after incompatible annotations") {
        val sources = Vector(
          "{ val broken: Int = \"wrongVal\"; val downstream = broken; val valid = 41; valid }",
          "{ lazy val broken: Int = \"wrongLazyVal\"; val downstream = broken; val valid = 43; valid }"
        )

        checkingPaths.foreach { check =>
          sources.foreach { source =>
            val result = check(source)
            val errors = result.shouldFail
            errors should have size 1
            errors.head.value shouldBe a[SemanticError.TypeMismatch]
            val patternBegin = source.indexOf("broken: Int")
            errors.head.begin shouldBe CharIndex(patternBegin)
            errors.head.end shouldBe CharIndex(patternBegin + "broken: Int".length - 1)
            assertRecoveredBlock(result, declarationCount = 3)
            result.attributed.value match {
              case TypedPhase.Block(declarations, _) =>
                declarations(1).value match {
                  case TypedPhase.Declaration.Val(_, rhs) => rhs.properType shouldBe CoreTypes.IntT
                  case other => fail(s"Expected downstream val, got $other")
                }
                declarations(2).value shouldBe a[TypedPhase.Declaration.Val[Attributed]]
              case other => fail(s"Expected typed block, got $other")
            }
          }
        }
      }

      it("reports three independent declaration errors and continues to the block result") {
        val source = "{ val first = missingFirst; val mismatch: Int = \"wrong\"; val third = missingThird; val valid = 47; valid }"
        val firstName = "missingFirst"
        val thirdName = "missingThird"
        val mismatchPattern = "mismatch: Int"

        checkingPaths.foreach { check =>
          val result = check(source)
          val errors = result.shouldFail
          errors should have size 3
          errors(0).value shouldBe SemanticError.UnknownIdentifier(firstName)
          errors(0).begin shouldBe CharIndex(source.indexOf(firstName))
          errors(0).end shouldBe CharIndex(source.indexOf(firstName) + firstName.length - 1)
          errors(1).value shouldBe a[SemanticError.TypeMismatch]
          errors(1).begin shouldBe CharIndex(source.indexOf(mismatchPattern))
          errors(1).end shouldBe CharIndex(source.indexOf(mismatchPattern) + mismatchPattern.length - 1)
          errors(2).value shouldBe SemanticError.UnknownIdentifier(thirdName)
          errors(2).begin shouldBe CharIndex(source.indexOf(thirdName))
          errors(2).end shouldBe CharIndex(source.indexOf(thirdName) + thirdName.length - 1)
          assertRecoveredBlock(result, declarationCount = 4)
        }
      }

      it("continues after a def body error and attributes the following declaration") {
        val source = "{ def broken(): Int = missingInDef; val valid = 41; valid }"

        checkingPaths.foreach { check =>
          val result = check(source)
          val errors = result.shouldFail
          errors.map(_.value) shouldBe Vector(SemanticError.UnknownIdentifier("missingInDef"))
          errors.head.begin shouldBe CharIndex(source.indexOf("missingInDef"))
          errors.head.end shouldBe CharIndex(source.indexOf("missingInDef") + "missingInDef".length - 1)
          assertRecoveredBlock(result, declarationCount = 2)
          result.attributed.value match {
            case TypedPhase.Block(declarations, _) =>
              declarations.head.value shouldBe a[TypedPhase.Declaration.Def[Attributed]]
              declarations(1).value shouldBe a[TypedPhase.Declaration.Val[Attributed]]
            case other => fail(s"Expected typed block, got $other")
          }
        }
      }
    }

    describe("interleaved block resolution") {
      it("resolves infix operators on unannotated local val bindings") {
        val attributed = typeCheck("{ val a = 41; val b = a + 43; b }").shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
        attributed.value match {
          case TypedPhase.Block(decls, result) =>
            decls.size shouldBe 2
            decls(1).value match {
              case TypedPhase.Declaration.Val(_, rhs) =>
                rhs.value match {
                  case TypedPhase.Call.Infix(left, op, _, right) =>
                    left.properType shouldBe CoreTypes.IntT
                    right.properType shouldBe CoreTypes.IntT
                    op.value shouldBe a[TypedInfo.MethodCall]
                  case other => fail(s"Expected Infix Call, got $other")
                }
              case other => fail(s"Expected Val, got $other")
            }
          case other => fail(s"Expected Block, got $other")
        }
      }

      it("resolves multi-step sequential dependencies across local val bindings") {
        val attributed = typeCheck("{ val x = 41; val y = x + 43; val z = y + 47; z }").shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("resolves comparison operators on unannotated local variables") {
        val attributed = typeCheck("{ val a = 41; val b = 43; val cmp = a < b; cmp }").shouldSucceed
        attributed.properType shouldBe CoreTypes.BooleanT
      }

      it("resolves equality operators on unannotated local variables") {
        val attributed = typeCheck("{ val a = 41; val b = 43; val eq = a == b; eq }").shouldSucceed
        attributed.properType shouldBe CoreTypes.BooleanT
      }

      it("resolves string comparisons on unannotated local variables") {
        val attributed = typeCheck("{ val s1 = \"scaletta\"; val s2 = \"rocks\"; val cmp = s1 < s2; cmp }").shouldSucceed
        attributed.properType shouldBe CoreTypes.BooleanT
      }
    }

    describe("destructuring, tuples, and lazy val declarations") {
      it("propagates individual element types from tuple pattern destructuring to subsequent expressions") {
        val attributed = typeCheck("{ val (a, b) = (41, \"scaletta\"); val next = a + 43; next }").shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("infers distinct heterogeneous types in tuple destructuring") {
        val attrA = typeCheck("{ val (a, b) = (41, \"scaletta\"); a }").shouldSucceed
        attrA.properType shouldBe CoreTypes.IntT

        val attrB = typeCheck("{ val (a, b) = (41, \"scaletta\"); b }").shouldSucceed
        attrB.properType shouldBe CoreTypes.StringT

        val attrLazyA = typeCheck("{ lazy val (a, b) = (41, \"scaletta\"); a }").shouldSucceed
        attrLazyA.properType shouldBe CoreTypes.IntT

        val attrLazyB = typeCheck("{ lazy val (a, b) = (41, \"scaletta\"); b }").shouldSucceed
        attrLazyB.properType shouldBe CoreTypes.StringT
      }

      it("attributes typed pattern ascriptions in val and lazy val declarations") {
        val attrVal = typeCheck("{ val (x: Int, y: String) = (43, \"verified\"); x }").shouldSucceed
        attrVal.properType shouldBe CoreTypes.IntT

        val attrValY = typeCheck("{ val (x: Int, y: String) = (43, \"verified\"); y }").shouldSucceed
        attrValY.properType shouldBe CoreTypes.StringT

        val attrLazy = typeCheck("{ lazy val (x: Int, y: String) = (43, \"verified\"); x }").shouldSucceed
        attrLazy.properType shouldBe CoreTypes.IntT
      }

      it("infers compound and component types in As alias pattern bindings") {
        val attrPair = typeCheck("{ val pair @ (first, second) = (47, true); pair }").shouldSucceed
        attrPair.properType shouldBe Type.tuple(CoreTypes.IntT, CoreTypes.BooleanT)

        val attrFirst = typeCheck("{ val pair @ (first, second) = (47, true); first }").shouldSucceed
        attrFirst.properType shouldBe CoreTypes.IntT

        val attrSecond = typeCheck("{ val pair @ (first, second) = (47, true); second }").shouldSucceed
        attrSecond.properType shouldBe CoreTypes.BooleanT

        val attrLazyPair = typeCheck("{ lazy val pair @ (first, second) = (47, true); pair }").shouldSucceed
        attrLazyPair.properType shouldBe Type.tuple(CoreTypes.IntT, CoreTypes.BooleanT)
      }

      it("reports RefutableValPattern for refutable literal and compound patterns in val declarations") {
        val refutableVal = typeCheck("{ val 41 = 43; 47 }")
        refutableVal should haveErrorOfType[SemanticError.RefutableValPattern]
        val valPatternError = refutableVal.shouldFail.head
        valPatternError.begin shouldBe CharIndex(6)
        valPatternError.end shouldBe CharIndex(7)
        typeCheck("{ val (x, 41) = (43, 47); x }") should haveErrorOfType[SemanticError.RefutableValPattern]
        typeCheckHof("{ val Some(x) = Some(41); x }") should haveErrorOfType[SemanticError.RefutableValPattern]
        typeCheck("{ val x: Int = 41: Any; x }") should haveErrorOfType[SemanticError.RefutableValPattern]
        val refutableLazyVal = typeCheck("{ lazy val 41 = 43; 47 }")
        refutableLazyVal should haveErrorOfType[SemanticError.RefutableValPattern]
        val lazyPatternError = refutableLazyVal.shouldFail.head
        lazyPatternError.begin shouldBe CharIndex(11)
        lazyPatternError.end shouldBe CharIndex(12)
        typeCheck("{ lazy val (x, 41) = (43, 47); x }") should haveErrorOfType[SemanticError.RefutableValPattern]
        typeCheckHof("{ lazy val Some(x) = Some(41); x }") should haveErrorOfType[SemanticError.RefutableValPattern]
        typeCheck("{ lazy val x: Int = 41: Any; x }") should haveErrorOfType[SemanticError.RefutableValPattern]

        val incompatibleTypedVal = typeCheck("{ val value: Int = \"hello\"; value }")
        val incompatibleErrors = incompatibleTypedVal.shouldFail
        incompatibleErrors.exists(_.value.isInstanceOf[SemanticError.TypeMismatch]) shouldBe true
        incompatibleErrors.exists(_.value.isInstanceOf[SemanticError.RefutableValPattern]) shouldBe false
      }

      it("accepts total patterns in val and lazy val declarations") {
        val res1 = typeCheck("{ val (a, b) = (41, 43); a + b }").shouldSucceed
        res1.properType shouldBe CoreTypes.IntT

        val res2 = typeCheck("{ val x @ (a, b) = (41, 43); a + b }").shouldSucceed
        res2.properType shouldBe CoreTypes.IntT

        val res3 = typeCheck("{ val x: Any = 41; x }").shouldSucceed
        res3.properType shouldBe CoreTypes.IntT

        val res4 = typeCheck("{ lazy val (a, b) = (41, 43); a + b }").shouldSucceed
        res4.properType shouldBe CoreTypes.IntT

        val res5 = typeCheck("{ lazy val x @ (a, b) = (41, 43); a + b }").shouldSucceed
        res5.properType shouldBe CoreTypes.IntT

        val res6 = typeCheck("{ lazy val x: Any = 41; x }").shouldSucceed
        res6.properType shouldBe CoreTypes.IntT
      }

      it("reports DuplicateDefinition for duplicate bindings in pattern destructuring") {
        typeCheck("{ val (x, x) = (41, 43); x }") should haveErrorOfType[SemanticError.DuplicateDefinition]
        typeCheck("{ lazy val (x, x) = (41, 43); x }") should haveErrorOfType[SemanticError.DuplicateDefinition]
        typeCheckHof(
          """(Some((41, 43)): Option[(Int, Int)]) match {
            |  case Some((x, x)) => x
            |  case _ => 0
            |}""".stripMargin
        ) should haveErrorOfType[SemanticError.DuplicateDefinition]
      }

      it("resolves sequential method chaining on unannotated val bindings") {
        val attrVal = typeCheck("{ val s1 = \"scaletta\"; val s2 = \"rocks\"; val cmp = s1 < s2; cmp }").shouldSucceed
        attrVal.properType shouldBe CoreTypes.BooleanT

        val attrLazy = typeCheck("{ lazy val s1 = \"scaletta\"; lazy val s2 = \"rocks\"; lazy val cmp = s1 < s2; cmp }").shouldSucceed
        attrLazy.properType shouldBe CoreTypes.BooleanT

        val attrArith = typeCheck("{ val a = 41; val b = a + 43; val c = b + 47; c }").shouldSucceed
        attrArith.properType shouldBe CoreTypes.IntT
      }

      it("propagates types from nested tuple destructuring to subsequent expressions") {
        val attributed = typeCheck("{ val (a, (b, c)) = (41, (\"scaletta\", 47)); val sum = a + c; sum }").shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("propagates inferred types from lazy val declarations") {
        val attributed = typeCheck("{ lazy val x = 41; val y = x + 43; y }").shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("resolves sequential dependencies across multiple lazy val declarations") {
        val attributed = typeCheck("{ lazy val x = 41; lazy val y = x + 43; lazy val z = y + 47; z }").shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("destructures nested tuple patterns with heterogeneous inferred types") {
        val attrNested = typeCheck("{ val ((a, b), c) = ((41, \"alpha\"), 43); (a, b, c) }").shouldSucceed
        attrNested.properType shouldBe Type.tuple(CoreTypes.IntT, CoreTypes.StringT, CoreTypes.IntT)

        val attrDeep = typeCheck("{ val (a, (b, (c, d))) = (41, (\"beta\", (true, 47))); (d, c, b, a) }").shouldSucceed
        attrDeep.properType shouldBe Type.tuple(CoreTypes.IntT, CoreTypes.BooleanT, CoreTypes.StringT, CoreTypes.IntT)

        val attrLazyNested = typeCheck("{ lazy val ((x, y), z) = ((41, true), \"gamma\"); (y, x, z) }").shouldSucceed
        attrLazyNested.properType shouldBe Type.tuple(CoreTypes.BooleanT, CoreTypes.IntT, CoreTypes.StringT)
      }

      it("destructures tuple from inferred lazy val in subsequent val declaration") {
        val attributed = typeCheck("{ lazy val pair = (41, \"scaletta\"); val (a, b) = pair; (b, a) }").shouldSucceed
        attributed.properType shouldBe Type.tuple(CoreTypes.StringT, CoreTypes.IntT)
      }
    }

    describe("local def return type inference and overload disambiguation") {
      it("infers return type of local def and propagates function type to call sites") {
        val attributed = typeCheck("{ def inc(n: Int) = n + 1; val res = inc(41); res }").shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("supports local def referencing earlier local val bindings with explicit return type") {
        val attributed = typeCheck("{ val base = 41; def addBase(n: Int): Int = n + base; addBase(43) }").shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("supports local def referencing earlier local val bindings with inferred return type") {
        val attributed = typeCheck("{ val base = 41; def addBase(n: Int) = n + base; addBase(43) }").shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("supports multi-parameter local def with inferred return type") {
        val attributed = typeCheck("{ def add(x: Int, y: Int) = x + y; val res = add(41, 43); res }").shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("supports local def chaining where one def calls another") {
        val attributed = typeCheck("{ def double(x: Int): Int = x + x; def quad(x: Int) = double(double(x)); quad(41) }").shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("propagates inferred types across multi-step dependent chains with vals and defs") {
        val attributed = typeCheck(
          """{
            |  val a = 41;
            |  val b = a + 2;
            |  def format(v: Int) = "val-" + v;
            |  val c = format(b);
            |  c
            |}""".stripMargin
        ).shouldSucceed
        attributed.properType shouldBe CoreTypes.StringT
      }

      it("supports curried local def with inferred return type across multi-step propagation") {
        val attributed = typeCheck(
          """{
            |  val p = 41;
            |  val q = p + 2;
            |  def calc(x: Int)(y: Int) = x * y + q;
            |  val r = calc(p)(43);
            |  r
            |}""".stripMargin
        ).shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("supports local def returning destructured tuple types") {
        val attributed = typeCheck(
          """{
            |  def pair(a: Int, b: String) = (a, b);
            |  val (x, y) = pair(41, "scaletta");
            |  (y, x)
            |}""".stripMargin
        ).shouldSucceed
        attributed.properType shouldBe Type.tuple(CoreTypes.StringT, CoreTypes.IntT)
      }

      it("propagates inferred types from lazy val through unannotated def and downstream val") {
        val attributed = typeCheck(
          """{
            |  lazy val x = 41;
            |  lazy val y = x + 2;
            |  def format(v: Int) = "val-" + v;
            |  lazy val z = format(y);
            |  z
            |}""".stripMargin
        ).shouldSucceed
        attributed.properType shouldBe CoreTypes.StringT
      }
    }

    describe("nested lexical scopes and identifier shadowing") {
      it("correctly resolves outer variables with inferred types within nested blocks") {
        val attributed = typeCheck("{ val outer = 41; { val inner = outer + 43; inner } }").shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("handles variable shadowing with different types across nested scopes") {
        val attributed = typeCheck("{ val x = 41; val y = { val x = \"scaletta\"; x }; (x, y) }").shouldSucceed
        attributed.properType shouldBe Type.tuple(CoreTypes.IntT, CoreTypes.StringT)
      }

      it("preserves outer variable type after nested block scope exit") {
        val attributed = typeCheck("{ val x = 41; val _ = { val x = \"shadowed\"; x }; val res = x + 43; res }").shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }
    }

    describe("forward reference and illegal recursive reference errors") {
      it("reports ForwardReference when referring to a val declared later in the block") {
        val source = "{ val a = b; val b = 41; a }"
        checkingPaths.foreach { check =>
          val result = check(source)
          val errors = result.errors.filter(_.value match {
            case _: SemanticError.ForwardReference => true
            case _ => false
          })

          errors.map(_.positionTuple) shouldBe Vector((10, 10))
          source.slice(errors.head.begin.value, errors.head.end.value + 1) shouldBe "b"
        }

        val publicErrors = defaultScaletta.compile(source).errors
        publicErrors should have size 1
        publicErrors.head.begin shouldBe Position.of(1, 11)
        publicErrors.head.end shouldBe Position.of(1, 11)
      }

      it("reports ForwardReference in multi-statement chain referring to subsequent declarations") {
        typeCheck("{ val a = b; val b = c; val c = 41; a }") should haveErrorOfType[SemanticError.ForwardReference]
        typeCheckDesugared("{ val a = b; val b = c; val c = 41; a }") should haveErrorOfType[SemanticError.ForwardReference]
      }

      it("reports RecursiveReference when a val references itself in its own RHS") {
        val source = "{ val x = x + 1; x }"
        checkingPaths.foreach { check =>
          val result = check(source)
          val errors = result.errors.filter(_.value match {
            case _: SemanticError.RecursiveReference => true
            case _ => false
          })

          errors.map(_.positionTuple) shouldBe Vector((10, 10))
          source.slice(errors.head.begin.value, errors.head.end.value + 1) shouldBe "x"
        }

        val publicErrors = defaultScaletta.compile(source).errors
        publicErrors should have size 1
        publicErrors.head.begin shouldBe Position.of(1, 11)
        publicErrors.head.end shouldBe Position.of(1, 11)
      }

      it("reports RecursiveReference when a variable in a tuple pattern references itself in RHS") {
        typeCheck("{ val (x, y) = (x + 1, 41); y }") should haveErrorOfType[SemanticError.RecursiveReference]
        typeCheckDesugared("{ val (x, y) = (x + 1, 41); y }") should haveErrorOfType[SemanticError.RecursiveReference]
      }

      it("reports RecursiveReference when a lazy val references itself in its own RHS") {
        typeCheck("{ lazy val x: Int = x + 1; x }") should haveErrorOfType[SemanticError.RecursiveReference]
      }

      it("reports RecursiveReference when a def references itself in its own body") {
        typeCheck("{ def loop(n: Int): Int = loop(n); loop(41) }") should haveErrorOfType[SemanticError.RecursiveReference]
      }

      it("reports ForwardReference when lambda body references future declaration in block") {
        typeCheck("{ val f = (x: Int) => x + futureVal; val futureVal = 41; f(43) }") should haveErrorOfType[SemanticError.ForwardReference]
        typeCheckDesugared("{ val f = (x: Int) => x + futureVal; val futureVal = 41; f(43) }") should haveErrorOfType[SemanticError.ForwardReference]
      }

      it("reports ForwardReference when conditional branch references future declaration in block") {
        typeCheck("{ val res = if (true) futureVal else 41; val futureVal = 43; res }") should haveErrorOfType[SemanticError.ForwardReference]
        typeCheckDesugared("{ val res = if (true) futureVal else 41; val futureVal = 43; res }") should haveErrorOfType[SemanticError.ForwardReference]
      }

      it("reports ForwardReference when match guard references future declaration in block") {
        typeCheck(
          """{
            |  val res = 41 match {
            |    case x if x == futureVal => x
            |    case _ => 43
            |  };
            |  val futureVal = 41;
            |  res
            |}""".stripMargin
        ) should haveErrorOfType[SemanticError.ForwardReference]
        typeCheckDesugared(
          """{
            |  val res = 41 match {
            |    case x if x == futureVal => x
            |    case _ => 43
            |  };
            |  val futureVal = 41;
            |  res
            |}""".stripMargin
        ) should haveErrorOfType[SemanticError.ForwardReference]
      }

      it("reports ForwardReference when string interpolation references future declaration in block") {
        typeCheck("""{ val s = s"hello $futureVal"; val futureVal = 41; s }""") should haveErrorOfType[SemanticError.ForwardReference]
        typeCheckDesugared("""{ val s = s"hello $futureVal"; val futureVal = 41; s }""") should haveErrorOfType[SemanticError.ForwardReference]
      }

      it("reports ForwardReference when unbound expression references future declaration in block") {
        typeCheck("{ println(futureVal); val futureVal = 41; futureVal }") should haveErrorOfType[SemanticError.ForwardReference]
        typeCheckDesugared("{ println(futureVal); val futureVal = 41; futureVal }") should haveErrorOfType[SemanticError.ForwardReference]
      }

      it("reports ForwardReference when inner block references identifier declared later in inner block even if present in outer scope") {
        typeCheck(
          """{
            |  val x = 41;
            |  val res = {
            |    val a = x;
            |    val x = 43;
            |    a + x
            |  };
            |  res
            |}""".stripMargin
        ) should haveErrorOfType[SemanticError.ForwardReference]
        typeCheckDesugared(
          """{
            |  val x = 41;
            |  val res = {
            |    val a = x;
            |    val x = 43;
            |    a + x
            |  };
            |  res
            |}""".stripMargin
        ) should haveErrorOfType[SemanticError.ForwardReference]
      }

      it("reports DuplicateDefinition when declaring identical identifiers in the same scope") {
        typeCheck("{ val x = 41; val x = 43; x }") should haveErrorOfType[SemanticError.DuplicateDefinition]
      }

      it("reports DuplicateDefinition for duplicate def names in the same scope") {
        typeCheck("{ def foo(): Int = 41; def foo(): Int = 43; foo() }") should haveErrorOfType[SemanticError.DuplicateDefinition]
      }

      it("reports RefutableValPattern when val pattern is not irrefutable") {
        typeCheck("{ val (x, 41) = (43, 47); x }") should haveErrorOfType[SemanticError.RefutableValPattern]
      }

      it("reports TypeMismatch when def body does not match declared return type") {
        typeCheck("{ def bad(): String = 41; bad() }") should haveErrorOfType[SemanticError.TypeMismatch]
      }
    }

    describe("interleaved block traversal with typeCheckDesugared") {
      it("resolves overloads using inferred types of preceding val declarations") {
        val attributed = typeCheckDesugared("{ val x = 41; val y = x + 43; y }").shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("resolves overloads using inferred types of preceding lazy val declarations") {
        val attributed = typeCheckDesugared("{ lazy val x = 41; lazy val y = x + 43; y }").shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("resolves overloads using inferred return type of preceding def declarations") {
        val attributed = typeCheckDesugared("{ def getVal() = 41; val y = getVal() + 43; y }").shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("detects forward reference errors in desugared interleaved blocks") {
        typeCheckDesugared("{ val a = b; val b = 41; a }") should haveErrorOfType[SemanticError.ForwardReference]
      }

      it("detects disallowed self reference in recursive def body") {
        typeCheckDesugared("{ def loop(n: Int): Int = loop(n); loop(41) }") should haveErrorOfType[SemanticError.RecursiveReference]
      }
    }

    describe("local def function attribution and validation") {
      it("evaluates multi-parameter group definitions and calls") {
        val attr = typeCheck("{ def add(a: Int)(b: Int): Int = a + b; add(41)(43) }").shouldSucceed
        attr.properType shouldBe CoreTypes.IntT

        val attrDesugared = typeCheckDesugared("{ def add(a: Int)(b: Int): Int = a + b; add(41)(43) }").shouldSucceed
        attrDesugared.properType shouldBe CoreTypes.IntT
      }

      it("handles formal parameters shadowing outer block bindings without mutating outer scope") {
        val attrF = typeCheck("{ val x = 41; def f(x: String): String = x; f(\"scaletta\") }").shouldSucceed
        attrF.properType shouldBe CoreTypes.StringT

        val attrBoth = typeCheck("{ val x = 41; def f(x: String): String = x; val res = f(\"scaletta\"); (x, res) }").shouldSucceed
        attrBoth.properType shouldBe Type.tuple(CoreTypes.IntT, CoreTypes.StringT)

        val attrBothDesugared = typeCheckDesugared("{ val x = 41; def f(x: String): String = x; val res = f(\"scaletta\"); (x, res) }").shouldSucceed
        attrBothDesugared.properType shouldBe Type.tuple(CoreTypes.IntT, CoreTypes.StringT)
      }

      it("verifies explicit return type subtyping conformance and reports TypeMismatch on failure") {
        val attrOk = typeCheck("{ def f(n: Int): Any = n; f(41) }").shouldSucceed
        attrOk.properType shouldBe CoreTypes.AnyT

        val attrOkDesugared = typeCheckDesugared("{ def f(n: Int): Any = n; f(41) }").shouldSucceed
        attrOkDesugared.properType shouldBe CoreTypes.AnyT

        typeCheck("{ def f(n: Int): String = n; f(41) }") should haveErrorOfType[SemanticError.TypeMismatch]
        typeCheckDesugared("{ def f(n: Int): String = n; f(41) }") should haveErrorOfType[SemanticError.TypeMismatch]
      }

      it("disallows recursive calls inside local def bodies") {
        typeCheck("{ def f(n: Int): Int = f(n); f(41) }") should haveErrorOfType[SemanticError.RecursiveReference]
        typeCheckDesugared("{ def f(n: Int): Int = f(n); f(41) }") should haveErrorOfType[SemanticError.RecursiveReference]
      }

      it("reports DuplicateDefinition when def collides with existing val or def") {
        typeCheckDesugared("{ def f(): Int = 41; def f(): Int = 43; f() }") should haveErrorOfType[SemanticError.DuplicateDefinition]
        typeCheckDesugared("{ val f = 41; def f(): Int = 43; f() }") should haveErrorOfType[SemanticError.DuplicateDefinition]
        typeCheckDesugared("{ def f(): Int = 41; val f = 43; f }") should haveErrorOfType[SemanticError.DuplicateDefinition]
      }

      it("accumulates diagnostics in a single pass when def body contains semantic errors") {
        val res = typeCheckDesugared("{ def f(n: Int): String = n; val y = 43 + \"invalid\"; y }")
        res should haveErrorOfType[SemanticError.TypeMismatch]
        res should haveErrorOfType[SemanticError.NoSuchMethod]
      }
    }

    describe("single-pass error recovery and block integration suites") {
      it("accumulates multiple distinct diagnostics in a single pass across mixed declarations") {
        val res = typeCheckDesugared(
          """{
            |  val 41 = 43;
            |  def b(x: Int): String = x;
            |  val c = unknown;
            |  c
            |}""".stripMargin
        )
        res should haveErrorCount(3)
        res should haveErrorOfType[SemanticError.RefutableValPattern]
        res should haveErrorOfType[SemanticError.TypeMismatch]
        res should haveErrorOfType[SemanticError.UnknownIdentifier]
      }

      it("recovers and allows subsequent valid declarations and terminal expressions to resolve following errors") {
        val res = typeCheckDesugared(
          """{
            |  val bad = unknown;
            |  val valid = 47;
            |  valid + 53
            |}""".stripMargin
        )
        res should haveErrorCount(1)
        res should haveErrorOfType[SemanticError.UnknownIdentifier]
        res.attributed.properType shouldBe CoreTypes.IntT
      }

      it("recovers and binds variables from refutable patterns for downstream resolution") {
        val res = typeCheckDesugared(
          """{
            |  val (41, y) = (43, 47);
            |  y + 53
            |}""".stripMargin
        )
        res should haveErrorOfType[SemanticError.RefutableValPattern]
        res.attributed.properType shouldBe CoreTypes.IntT
      }

      it("recovers and preserves def bindings for downstream calls when def body has errors") {
        val res = typeCheckDesugared(
          """{
            |  def bad(x: Int): Int = unknown;
            |  val res = bad(41);
            |  res + 43
            |}""".stripMargin
        )
        res should haveErrorOfType[SemanticError.UnknownIdentifier]
        res.attributed.properType shouldBe CoreTypes.IntT
      }

      it("attributes syntax and semantic error declarations to TypedPhase.Declaration.Error with UnitT without breaking scope") {
        val errDecl = Pos[DesugaredPhase.Declaration[Pos]](
          DesugaredPhase.Declaration.Error(ParseError.UnexpectedToken(software.kes.scaletta.internal.scanner.Token.Semicolon)),
          CharIndex(0),
          CharIndex(5)
        )
        val validVal = Pos[DesugaredPhase.Declaration[Pos]](
          DesugaredPhase.Declaration.Val(
            Pos(DesugaredPhase.Pattern.Identifier(Pos(software.kes.scaletta.internal.ast.Identifier("x"), CharIndex(6), CharIndex(7))), CharIndex(6), CharIndex(7)),
            Pos(DesugaredPhase.Literal.int(41), CharIndex(10), CharIndex(12))
          ),
          CharIndex(6),
          CharIndex(12)
        )
        val resultExpr = Pos[DesugaredPhase.Expression[Pos]](
          DesugaredPhase.Reference(Pos(software.kes.scaletta.internal.ast.Identifier("x"), CharIndex(14), CharIndex(15))),
          CharIndex(14),
          CharIndex(15)
        )
        val block = Pos[DesugaredPhase.Expression[Pos]](
          DesugaredPhase.Block(Vector(errDecl, validVal), resultExpr),
          CharIndex(0),
          CharIndex(15)
        )
        val typeChecker = TypeChecker.create(defaultScaletta.universe)
        val res = typeChecker.typeCheckDesugared(block)
        res.attributed.properType shouldBe CoreTypes.IntT
        res.attributed.value match {
          case TypedPhase.Block(decls, _) =>
            decls.head.value match {
              case TypedPhase.Declaration.Error(err) =>
                err shouldBe ParseError.UnexpectedToken(software.kes.scaletta.internal.scanner.Token.Semicolon)
              case other => fail(s"Expected Declaration.Error, got $other")
            }
            decls.head.properType shouldBe CoreTypes.UnitT
          case other => fail(s"Expected Block, got $other")
        }
      }

      it("accumulates multiple distinct errors across separate lines and continues typechecking") {
        val res = typeCheck(
          """{
            |  val a = 41;
            |  val a = "duplicate";
            |  "unbound string";
            |  val b: Int = "not an int";
            |  a + 43
            |}""".stripMargin
        )
        res should haveErrorCount(3)
        res should haveErrorOfType[SemanticError.DuplicateDefinition]
        res should haveErrorOfType[SemanticError.UnboundExpressionNotUnit]
        res should haveErrorOfType[SemanticError.TypeMismatch]
        res.attributed.properType shouldBe CoreTypes.IntT
      }

      it("recovers from duplicate def declarations and resolves subsequent references to the original definition") {
        val res = typeCheck(
          """{
            |  def compute(x: Int): Int = x + 41;
            |  def compute(y: String): String = y;
            |  val res = compute(43);
            |  res + 47
            |}""".stripMargin
        )
        res should haveErrorCount(1)
        res should haveErrorOfType[SemanticError.DuplicateDefinition]
        res.attributed.properType shouldBe CoreTypes.IntT
      }

      it("preserves explicit type annotations on erroneous RHS for downstream typechecking") {
        val sources = Vector(
          "{ val a: Int = unknownIdentifier; val b = a + 43; b + 47 }",
          "{ lazy val a: Int = unknownIdentifier; val b = a + 43; b + 47 }"
        )

        checkingPaths.foreach { check =>
          sources.foreach { source =>
            val res = check(source)
            res should haveErrorCount(1)
            res should haveErrorOfType[SemanticError.UnknownIdentifier]
            res.attributed.properType shouldBe CoreTypes.IntT
          }
        }
      }

      it("keeps missing-method diagnostics for an explicitly typed binding with an erroneous RHS") {
        val source = "{ val a: Int = unknownIdentifier; a.missingMethod() }"

        checkingPaths.foreach { check =>
          val res = check(source)
          res should haveErrorCount(2)
          res should haveErrorOfType[SemanticError.UnknownIdentifier]
          res should haveErrorOfType[SemanticError.NoSuchMethod]
        }
      }

      it("keeps failed binding provenance when an explicit type annotation cannot be resolved") {
        val source = "{ val a: MissingType = unknownIdentifier; a.missingMethod() }"

        checkingPaths.foreach { check =>
          val res = check(source)
          res should haveErrorOfType[SemanticError.UnknownIdentifier]
          res should haveErrorOfType[SemanticError.TypeResolution]
          res.errors.map(_.value).exists {
            case _: SemanticError.NoSuchMethod => true
            case _ => false
          } shouldBe false
        }
      }

      it("records parameter default value type mismatch while keeping parameter binding active with declared type") {
        val res = typeCheck(
          """{
            |  def addWithDefault(x: Int, y: Int = "invalidDefault"): Int = x + y;
            |  val ans = addWithDefault(41, 43);
            |  ans + 47
            |}""".stripMargin
        )
        res should haveErrorCount(1)
        res should haveErrorOfType[SemanticError.TypeMismatch]
        res.attributed.properType shouldBe CoreTypes.IntT
      }

      it("attributes complex interleaved blocks with vals, lazy vals, curried defs, and pattern aliases") {
        val attributed = typeCheckDesugared(
          """{
            |  val (a, b) = (41, "scaletta");
            |  lazy val c = a + 43;
            |  def multiply(x: Int)(y: Int): Int = x * y;
            |  val pair @ (first, second) = (c, true);
            |  multiply(first)(47)
            |}""".stripMargin
        ).shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("guarantees full futureInBlock sentinel set eviction upon evaluating the terminal expression") {
        val attributed = typeCheckDesugared(
          """{
            |  val a = 41;
            |  val b = a + 43;
            |  val c = b + 47;
            |  a + b + c
            |}""".stripMargin
        ).shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }
    }

    describe("variadic def parameters and scope binding") {
      it("binds variadic parameter as Seq in scope and supports collection member access on Int*") {
        val attributed = typeCheck(
          """{
            |  def count(xs: Int*): Int = xs.size;
            |  val r0 = count();
            |  val r1 = count(41);
            |  val r3 = count(41, 43, 47);
            |  r0 + r1 + r3
            |}""".stripMargin
        ).shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("infers element type for collection member operations on String* variadic parameter") {
        val attributed = typeCheck(
          """{
            |  def notEmpty(xs: String*): Boolean = xs.nonEmpty;
            |  notEmpty("scaletta", "rocks")
            |}""".stripMargin
        ).shouldSucceed
        attributed.properType shouldBe CoreTypes.BooleanT
      }

      it("supports mixed positional parameters and variadic parameter in local def") {
        val attributed = typeCheck(
          """{
            |  def prefix(head: Int, tail: Int*): Int = head + tail.size;
            |  val r1 = prefix(41);
            |  val r2 = prefix(41, 43, 47);
            |  r1 + r2
            |}""".stripMargin
        ).shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("supports sequence splatting invocation on local variadic def") {
        val attributed = typeCheck(
          """{
            |  val nums = Vector(41, 43, 47);
            |  def sum(xs: Int*): Int = xs.size;
            |  sum(nums: _*)
            |}""".stripMargin
        ).shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("reports TypeMismatch when treating variadic parameter as scalar type instead of Seq") {
        val res = typeCheck(
          """{
            |  def bad(xs: Int*): Int = xs;
            |  bad(41)
            |}""".stripMargin
        )
        res should haveErrorOfType[SemanticError.TypeMismatch]
      }
    }

    describe("local def currying and partial application") {
      it("types multi-parameter group local def declarations and resolves full invocations") {
        val attributed1 = typeCheck(
          """{
            |  def multiply(a: Int)(b: Int): Int = a * b;
            |  multiply(41)(43)
            |}""".stripMargin
        ).shouldSucceed
        attributed1.properType shouldBe CoreTypes.IntT

        val attributed2 = typeCheck(
          """{
            |  def format3(prefix: String)(value: Int)(suffix: String): String = prefix + value + suffix;
            |  format3(">>")(47)("<<")
            |}""".stripMargin
        ).shouldSucceed
        attributed2.properType shouldBe CoreTypes.StringT
      }

      it("supports partial application of local def with remaining curried function type") {
        val attributed1 = typeCheck(
          """{
            |  def multiply(a: Int)(b: Int): Int = a * b;
            |  multiply(41)
            |}""".stripMargin
        ).shouldSucceed
        attributed1.properType shouldBe Type.Function(Vector(CoreTypes.IntT), CoreTypes.IntT)

        val attributed2 = typeCheck(
          """{
            |  def multiply(a: Int)(b: Int): Int = a * b;
            |  val times41 = multiply(41);
            |  times41(43)
            |}""".stripMargin
        ).shouldSucceed
        attributed2.properType shouldBe CoreTypes.IntT

        val attributed3 = typeCheck(
          """{
            |  def curried3(a: Int)(b: Int)(c: Int): Int = a + b + c;
            |  val step1 = curried3(41);
            |  val step2 = step1(43);
            |  step2(47)
            |}""".stripMargin
        ).shouldSucceed
        attributed3.properType shouldBe CoreTypes.IntT
      }

      it("attributes unapplied local def references with the full curried function type") {
        val attributed = typeCheck(
          """{
            |  def multiply(a: Int)(b: Int): Int = a * b;
            |  val f = multiply;
            |  f
            |}""".stripMargin
        ).shouldSucceed
        val expectedType = Type.Function(Vector(CoreTypes.IntT), Type.Function(Vector(CoreTypes.IntT), CoreTypes.IntT))
        attributed.properType shouldBe expectedType
      }

      it("allows passing unapplied curried local def to higher-order functions expecting curried function type") {
        val attributed = typeCheck(
          """{
            |  def applyHOF(g: Int => Int => Int): Int = g(41)(43);
            |  def multiply(a: Int)(b: Int): Int = a * b;
            |  applyHOF(multiply)
            |}""".stripMargin
        ).shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("types parameterless local def as base return type") {
        val attributed = typeCheck(
          """{
            |  def answer: Int = 41;
            |  answer
            |}""".stripMargin
        ).shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("reports NotCallable when excess argument groups are applied to a non-function return value") {
        val res = typeCheck(
          """{
            |  def multiply(a: Int)(b: Int): Int = a * b;
            |  multiply(41)(43)(47)
            |}""".stripMargin
        )
        res should haveErrorOfType[SemanticError.NotCallable]
      }

      it("reports TypeMismatch when arguments in any group do not match parameter types") {
        val res1 = typeCheck(
          """{
            |  def multiply(a: Int)(b: Int): Int = a * b;
            |  multiply("invalid")(43)
            |}""".stripMargin
        )
        res1 should haveErrorOfType[SemanticError.TypeMismatch]

        val res2 = typeCheck(
          """{
            |  def multiply(a: Int)(b: Int): Int = a * b;
            |  multiply(41)("invalid")
            |}""".stripMargin
        )
        res2 should haveErrorOfType[SemanticError.TypeMismatch]
      }

      it("reports arity errors when an argument group supplies wrong number of arguments") {
        val res1 = typeCheck(
          """{
            |  def f(a: Int)(b: Int): Int = a + b;
            |  f(41, 43)(47)
            |}""".stripMargin
        )
        res1 should haveErrorOfType[SemanticError.TooManyArguments]

        val res2 = typeCheck(
          """{
            |  def f(a: Int, b: Int)(c: Int): Int = a + b + c;
            |  f(41)(43)
            |}""".stripMargin
        )
        res2 should haveErrorOfType[SemanticError.MissingArgument]
      }
    }

    describe("unbound expressions in blocks") {
      it("allows unbound call returning Unit preceding a non-Unit result expression") {
        val attributed = typeCheck(
          """{
            |  def log(msg: String): Unit = ();
            |  log("debugging");
            |  41
            |}""".stripMargin
        ).shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("allows unbound Unit literal preceding a result expression") {
        val attributed = typeCheck("{ (); 41 }").shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("allows unbound block/conditional evaluating to Unit") {
        val attributed = typeCheck(
          """{
            |  def log(msg: String): Unit = ();
            |  if (true) log("then") else log("else");
            |  41
            |}""".stripMargin
        ).shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("allows interleaving multiple val declarations and unbound Unit expressions in varying orders") {
        val attributed = typeCheck(
          """{
            |  def log(msg: String): Unit = ();
            |  val a = 41;
            |  log("step 1");
            |  val b = a + 2;
            |  log("step 2");
            |  b
            |}""".stripMargin
        ).shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("reports UnboundExpressionNotUnit when unbound expression evaluates to Int") {
        val source = "{ 41 + 43; \"ok\" }"
        checkingPaths.foreach { check =>
          val result = check(source)
          val errors = result.errors.filter(_.value match {
            case _: SemanticError.UnboundExpressionNotUnit => true
            case _ => false
          })

          errors.map(_.positionTuple) shouldBe Vector((2, 8))
          errors.head.value shouldBe SemanticError.UnboundExpressionNotUnit(CoreTypes.IntT)
          source.slice(errors.head.begin.value, errors.head.end.value + 1) shouldBe "41 + 43"
        }

        val publicErrors = defaultScaletta.compile(source).errors
        publicErrors should have size 1
        publicErrors.head.begin shouldBe Position.of(1, 3)
        publicErrors.head.end shouldBe Position.of(1, 9)
      }

      it("reports UnboundExpressionNotUnit when unbound expression evaluates to String") {
        val res = typeCheck("{ \"ignored\"; 41 }")
        res should haveErrorOfType[SemanticError.UnboundExpressionNotUnit]
        val err = res.errors.collectFirst { case Pos(e: SemanticError.UnboundExpressionNotUnit, _, _) => e }
        err shouldBe Some(SemanticError.UnboundExpressionNotUnit(CoreTypes.StringT))
      }

      it("reports UnboundExpressionNotUnit when unbound expression evaluates to a lambda") {
        val res = typeCheck("{ (x: Int) => x + 1; 41 }")
        res should haveErrorOfType[SemanticError.UnboundExpressionNotUnit]
      }

      it("reports UnboundExpressionNotUnit in non-interleaved checkBlock") {
        val res = typeCheckDesugared("{ 41 + 43; \"ok\" }")
        res should haveErrorOfType[SemanticError.UnboundExpressionNotUnit]
      }

      it("allows multiple sequential unbound Unit statements in a block") {
        val attributed = typeCheck(
          """{
            |  def printMsg(msg: String): Unit = ();
            |  printMsg("hello");
            |  printMsg("world");
            |  ();
            |  41
            |}""".stripMargin
        ).shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("allows explicit wildcard discard val _ = expr with non-Unit expressions") {
        val attributed = typeCheck(
          """{
            |  val _ = 41 + 43;
            |  val _ = "discarded text";
            |  lazy val _ = (x: Int) => x + 1;
            |  47
            |}""".stripMargin
        ).shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("allows explicit wildcard tuple discard val (_, _) = tupleExpr with non-Unit expressions") {
        val attributed = typeCheck(
          """{
            |  val (_, _) = (41, "test");
            |  val (_, (_, _)) = ("outer", (43, true));
            |  47
            |}""".stripMargin
        ).shouldSucceed
        attributed.properType shouldBe CoreTypes.IntT
      }

      it("reports UnboundExpressionNotUnit when unbound method call returns non-Unit") {
        val res = typeCheck(
          """{
            |  def getCount(): Int = 41;
            |  getCount();
            |  "result"
            |}""".stripMargin
        )
        res should haveErrorOfType[SemanticError.UnboundExpressionNotUnit]
        val err = res.errors.collectFirst { case Pos(e: SemanticError.UnboundExpressionNotUnit, _, _) => e }
        err shouldBe Some(SemanticError.UnboundExpressionNotUnit(CoreTypes.IntT))
      }

      it("reports ForwardReference when unbound expression refers to a downstream declaration") {
        val res = typeCheck(
          """{
            |  def log(x: Int): Unit = ();
            |  log(nextVal);
            |  val nextVal = 41;
            |  nextVal
            |}""".stripMargin
        )
        res should haveErrorOfType[SemanticError.ForwardReference]
      }

      it("reports UnboundExpressionNotUnit for non-Unit unbound expressions inside nested match case blocks") {
        val res = typeCheck(
          """{
            |  val x = 41;
            |  x match {
            |    case 41 => {
            |      43 + 47;
            |      "match result"
            |    }
            |    case _ => "other"
            |  }
            |}""".stripMargin
        )
        res should haveErrorOfType[SemanticError.UnboundExpressionNotUnit]
      }

      it("reports UnboundExpressionNotUnit for non-Unit unbound expressions inside nested if branch blocks") {
        val res = typeCheck(
          """{
            |  if (true) {
            |    "not unit";
            |    41
            |  } else {
            |    43
            |  }
            |}""".stripMargin
        )
        res should haveErrorOfType[SemanticError.UnboundExpressionNotUnit]
      }

      it("accumulates UnboundExpressionNotUnit errors without preventing typechecking of downstream statements") {
        val res = typeCheck(
          """{
            |  41 + 43;
            |  "second error";
            |  val a: Int = "type mismatch";
            |  a
            |}""".stripMargin
        )
        val unboundErrors = res.errors.collect { case Pos(e: SemanticError.UnboundExpressionNotUnit, _, _) => e }
        unboundErrors.size shouldBe 2
        res should haveErrorOfType[SemanticError.TypeMismatch]
      }

      it("attributes exact source position span to UnboundExpressionNotUnit") {
        val code = "{ 41 + 43; \"ok\" }"
        val res = typeCheck(code)
        val errPos = res.errors.collectFirst { case p@Pos(_: SemanticError.UnboundExpressionNotUnit, _, _) => p }
        errPos.isDefined shouldBe true
        val pos = errPos.get
        code.slice(pos.begin.value, pos.end.value + 1) shouldBe "41 + 43"
      }
    }

    describe("nested lexical scopes and coordinate attribution") {
      it("correctly computes depth and slot for nested block references") {
        val attributed = typeCheck(
          """{
            |  val a = 41;
            |  val b = {
            |    val x = 43;
            |    a + x
            |  };
            |  b
            |}""".stripMargin
        ).shouldSucceed

        attributed.properType shouldBe CoreTypes.IntT
        attributed.value match {
          case TypedPhase.Block(decls, _) =>
            decls.size shouldBe 2
            decls(1).value match {
              case TypedPhase.Declaration.Val(_, rhs) =>
                rhs.value match {
                  case TypedPhase.Block(innerDecls, innerResult) =>
                    innerDecls.size shouldBe 1
                    innerResult.value match {
                      case TypedPhase.Call.Infix(left, _, _, right) =>
                        left.value match {
                          case TypedPhase.Reference(id) =>
                            id.value shouldBe TypedInfo.Local(depth = 1, slot = 0, "a", LocalBindingKind.Val, CoreTypes.IntT)
                          case other => fail(s"Expected reference for left, got $other")
                        }
                        right.value match {
                          case TypedPhase.Reference(id) =>
                            id.value shouldBe TypedInfo.Local(depth = 0, slot = 0, "x", LocalBindingKind.Val, CoreTypes.IntT)
                          case other => fail(s"Expected reference for right, got $other")
                        }
                      case other => fail(s"Expected infix call, got $other")
                    }
                  case other => fail(s"Expected block rhs, got $other")
                }
              case other => fail(s"Expected val decl, got $other")
            }
          case other => fail(s"Expected block, got $other")
        }
      }

      it("attributes coordinates across local def bodies with nested blocks") {
        val attributed = typeCheck(
          """{
            |  val outer = 41;
            |  def compute(p: Int): Int = {
            |    val local = 43;
            |    outer + p + local
            |  };
            |  compute(47)
            |}""".stripMargin
        ).shouldSucceed

        attributed.properType shouldBe CoreTypes.IntT
        attributed.value match {
          case TypedPhase.Block(decls, _) =>
            decls.head.value match {
              case TypedPhase.Declaration.Val(pat, _) =>
                pat.value match {
                  case TypedPhase.Pattern.Identifier(id) =>
                    id.value shouldBe TypedInfo.Local(depth = 0, slot = 0, "outer", LocalBindingKind.Val, CoreTypes.IntT)
                  case other => fail(s"Expected pattern identifier, got $other")
                }
              case other => fail(s"Expected val, got $other")
            }
            decls(1).value match {
              case TypedPhase.Declaration.Def(_, _, _, body) =>
                body.value match {
                  case TypedPhase.Block(bodyDecls, bodyResult) =>
                    bodyDecls.size shouldBe 1
                    bodyDecls.head.value match {
                      case TypedPhase.Declaration.Val(pat, _) =>
                        pat.value match {
                          case TypedPhase.Pattern.Identifier(id) =>
                            id.value shouldBe TypedInfo.Local(depth = 0, slot = 0, "local", LocalBindingKind.Val, CoreTypes.IntT)
                          case other => fail(s"Expected pattern identifier, got $other")
                        }
                      case other => fail(s"Expected local val, got $other")
                    }
                    bodyResult.value match {
                      case TypedPhase.Call.Infix(leftInfix, _, _, rightLocal) =>
                        rightLocal.value match {
                          case TypedPhase.Reference(id) =>
                            id.value shouldBe TypedInfo.Local(depth = 0, slot = 0, "local", LocalBindingKind.Val, CoreTypes.IntT)
                          case other => fail(s"Expected reference for local, got $other")
                        }
                        leftInfix.value match {
                          case TypedPhase.Call.Infix(leftOuter, _, _, rightParam) =>
                            leftOuter.value match {
                              case TypedPhase.Reference(id) =>
                                id.value shouldBe TypedInfo.Local(depth = 2, slot = 0, "outer", LocalBindingKind.Val, CoreTypes.IntT)
                              case other => fail(s"Expected reference for outer, got $other")
                            }
                            rightParam.value match {
                              case TypedPhase.Reference(id) =>
                                id.value shouldBe TypedInfo.Local(depth = 1, slot = 0, "p", LocalBindingKind.Parameter, CoreTypes.IntT)
                              case other => fail(s"Expected reference for p, got $other")
                            }
                          case other => fail(s"Expected inner infix call, got $other")
                        }
                      case other => fail(s"Expected outer infix call, got $other")
                    }
                  case other => fail(s"Expected block body for def, got $other")
                }
              case other => fail(s"Expected def decl, got $other")
            }
          case other => fail(s"Expected block, got $other")
        }
      }

      it("attributes coordinates for match case bindings inside nested blocks") {
        val attributed = typeCheck(
          """{
            |  val a = 41;
            |  val res = {
            |    val b = 43;
            |    47 match {
            |      case c => a + b + c
            |    }
            |  };
            |  res
            |}""".stripMargin
        ).shouldSucceed

        attributed.properType shouldBe CoreTypes.IntT
      }

      it("allows local bindings in inner block shadowing outer future names") {
        val attributed = typeCheck(
          """{
            |  val a = {
            |    val b = 41;
            |    b
            |  };
            |  val b = 43;
            |  a + b
            |}""".stripMargin
        ).shouldSucceed

        attributed.properType shouldBe CoreTypes.IntT
      }

      it("allows local bindings in lambdas shadowing outer definitions") {
        val attributed = typeCheck(
          """{
            |  val x = 41;
            |  val f = (x: Int) => {
            |    val localX = x + 2;
            |    localX
            |  };
            |  f(43) + x
            |}""".stripMargin
        ).shouldSucceed

        attributed.properType shouldBe CoreTypes.IntT
      }
    }
  }
}
