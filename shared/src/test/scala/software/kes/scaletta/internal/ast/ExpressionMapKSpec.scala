package software.kes.scaletta.internal.ast

import org.scalatest.funspec.AnyFunSpec
import org.scalatest.matchers.should.Matchers
import software.kes.scaletta.common.Interpolator
import software.kes.scaletta.internal.ast.ParsedPhase._
import software.kes.scaletta.util.functional.Id._
import software.kes.scaletta.util.functional.~>

final class ExpressionMapKSpec extends AnyFunSpec with Matchers {

  private val idToOption = new(Id ~> Option) {
    def apply[A](fa: Id[A]): Option[A] = Some(fa)
  }

  describe("Expression.mapK") {

    it("should transform Block") {
      val expr = Block[Id](
        Vector(Declaration.val_[Id](Pattern.Wildcard[Id](), Literal.IntLiteral[Id](1))),
        Literal.IntLiteral[Id](2)
      )
      val result = expr.mapK(idToOption)
      result shouldBe Block[Option](
        Vector(Some(Declaration.Val[Option](Some(Pattern.Wildcard[Option]()), Some(Literal.IntLiteral[Option](1))))),
        Some(Literal.IntLiteral[Option](2))
      )
    }

    it("should transform Reference") {
      val expr = Reference[Id](Identifier("a"))
      val result = expr.mapK(idToOption)
      result shouldBe Reference[Option](Some(Identifier("a")))
    }

    it("should transform Select") {
      val expr = Select[Id](Reference[Id](Identifier("a")), Identifier("b"))
      val result = expr.mapK(idToOption)
      result shouldBe Select[Option](Some(Reference[Option](Some(Identifier("a")))), Some(Identifier("b")))
    }

    it("should transform Typed") {
      val expr = Typed[Id](Literal.Null[Id](), TypeIdentifier.name[Id](Identifier("Int")))
      val result = expr.mapK(idToOption)
      result shouldBe Typed[Option](Some(Literal.Null[Option]()), Some(TypeIdentifier.name[Option](Some(Identifier("Int")))))
    }

    it("should transform all Literal types") {
      Literal.IntLiteral[Id](1).mapK(idToOption) shouldBe Literal.IntLiteral[Option](1)
      Literal.LongLiteral[Id](1L).mapK(idToOption) shouldBe Literal.LongLiteral[Option](1)
      Literal.FloatLiteral[Id](1.0f).mapK(idToOption) shouldBe Literal.FloatLiteral[Option](1.0f)
      Literal.DoubleLiteral[Id](1.0).mapK(idToOption) shouldBe Literal.DoubleLiteral[Option](1.0)
      Literal.True[Id]().mapK(idToOption) shouldBe Literal.True[Option]()
      Literal.False[Id]().mapK(idToOption) shouldBe Literal.False[Option]()
      Literal.Null[Id]().mapK(idToOption) shouldBe Literal.Null[Option]()
      Literal.CharLiteral[Id]('a').mapK(idToOption) shouldBe Literal.CharLiteral[Option]('a')
      Literal.StringLiteral[Id]("hi").mapK(idToOption) shouldBe Literal.StringLiteral[Option]("hi")
    }

    it("should transform Tuple") {
      val expr = Tuple[Id](Vector(Literal.IntLiteral[Id](1), Literal.StringLiteral[Id]("a")))
      val result = expr.mapK(idToOption)
      result shouldBe Tuple[Option](Vector(Some(Literal.IntLiteral[Option](1)), Some(Literal.StringLiteral[Option]("a"))))
    }

    it("should transform Conditional") {
      val expr = Conditional[Id](Literal.True[Id](), Literal.IntLiteral[Id](1), Literal.IntLiteral[Id](2))
      val result = expr.mapK(idToOption)
      result shouldBe Conditional[Option](
        Some(Literal.True[Option]()),
        Some(Literal.IntLiteral[Option](1)),
        Some(Literal.IntLiteral[Option](2))
      )
    }

    it("should transform Call.Standard") {
      val target = Reference[Id](Identifier("f"))
      val typeArg = TypeArgument[Id](TypeIdentifier.name[Id](Identifier("T")))
      val argGroup = ArgumentGroup[Id](Vector(Argument[Id](Literal.IntLiteral[Id](1))))
      val expr = Call.Standard[Id](target, Vector(typeArg), Vector(argGroup))

      val result = expr.mapK(idToOption)
      result shouldBe Call.Standard[Option](
        Some(target.mapK(idToOption)),
        Vector(Some(typeArg.mapK(idToOption))),
        Vector(Some(argGroup.mapK(idToOption)))
      )
    }

    it("should transform Call.Infix") {
      val left = Literal.IntLiteral[Id](1)
      val right = Literal.IntLiteral[Id](2)
      val op = Identifier("+")
      val expr = Call.Infix[Id](left, op, Vector.empty, right)

      val result = expr.mapK(idToOption)
      result shouldBe Call.Infix[Option](
        Some(left.mapK(idToOption)),
        Some(op),
        Vector.empty,
        Some(right.mapK(idToOption))
      )
    }

    it("should transform Lambda") {
      val param = LambdaParameter[Id](Identifier("x"), Some(TypeIdentifier.name[Id](Identifier("Int"))))
      val body = Reference[Id](Identifier("x"))
      val expr = Lambda[Id](Vector(param), body)

      val result = expr.mapK(idToOption)
      result shouldBe Lambda[Option](
        Vector(Some(param.mapK(idToOption))),
        Some(body.mapK(idToOption))
      )
    }

    it("should transform InterpolatedString") {
      val expr = InterpolatedString[Id](
        Interpolator.S,
        Some("pre"),
        Vector(InterpolatorSegment[Id](Literal.IntLiteral[Id](1), Some("post"), None))
      )
      val result = expr.mapK(idToOption)
      result shouldBe InterpolatedString[Option](
        Interpolator.S,
        Some(Some("pre")),
        Vector(InterpolatorSegment[Option](Some(Literal.IntLiteral[Option](1)), Some(Some("post")), None))
      )
    }

    it("should transform Match and Case") {
      val pattern = Pattern.Wildcard[Id]()
      val guard = Some(Literal.True[Id]())
      val body = Literal.IntLiteral[Id](1)
      val kase = Case[Id](pattern, guard, body)
      val expr = Match[Id](Literal.Null[Id](), Vector(kase))

      val result = expr.mapK(idToOption)
      result shouldBe Match[Option](
        Some(Literal.Null[Option]()),
        Vector(Some(Case[Option](
          Some(pattern.mapK(idToOption)),
          Some(Some(Literal.True[Option]())),
          Some(body.mapK(idToOption))
        )))
      )
    }
  }

  describe("Declaration.mapK") {
    it("should transform Val") {
      val expr = Declaration.val_[Id](Pattern.Wildcard[Id](), Literal.IntLiteral[Id](1))
      val result = expr.mapK(idToOption)
      result shouldBe Declaration.Val[Option](Some(Pattern.Wildcard[Option]()), Some(Literal.IntLiteral[Option](1)))
    }

    it("should transform Def") {
      val paramGroup = FormalParameterGroup[Id](Vector(
        FormalParameter[Id](Identifier("p"), TypeIdentifier.name[Id](Identifier("Int")), None),
        FormalParameter[Id](Identifier("q"), TypeIdentifier.name[Id](Identifier("String")), None, callByName = true)
      ))
      val expr = Declaration.def_[Id](Identifier("f"), Vector(paramGroup), None, Literal.Null[Id]())
      val result = expr.mapK(idToOption)
      result shouldBe Declaration.Def[Option](
        Some(Identifier("f")),
        Vector(Some(paramGroup.mapK(idToOption))),
        None,
        Some(Literal.Null[Option]())
      )
    }

    it("should transform FormalParameter preserving callByName") {
      val byValue = FormalParameter[Id](Identifier("a"), TypeIdentifier.name[Id](Identifier("Int")), None, callByName = false)
      val byName = FormalParameter[Id](Identifier("b"), TypeIdentifier.name[Id](Identifier("Boolean")), None, callByName = true)

      val byValRes = byValue.mapK(idToOption)
      byValRes shouldBe FormalParameter[Option](
        Some(Identifier("a")),
        Some(TypeIdentifier.name[Option](Some(Identifier("Int")))),
        None,
        callByName = false
      )

      val byNameRes = byName.mapK(idToOption)
      byNameRes shouldBe FormalParameter[Option](
        Some(Identifier("b")),
        Some(TypeIdentifier.name[Option](Some(Identifier("Boolean")))),
        None,
        callByName = true
      )
    }

    it("should transform LazyVal") {
      val expr = Declaration.lazyVal[Id](Pattern.Wildcard[Id](), Literal.IntLiteral[Id](1))
      val result = expr.mapK(idToOption)
      result shouldBe Declaration.LazyVal[Option](Some(Pattern.Wildcard[Option]()), Some(Literal.IntLiteral[Option](1)))
    }

    it("should transform UnboundExpression") {
      val expr = Declaration.unboundExpression[Id](Literal.IntLiteral[Id](43))
      val result = expr.mapK(idToOption)
      result shouldBe Declaration.UnboundExpression[Option](Some(Literal.IntLiteral[Option](43)))
    }
  }

  describe("Pattern.mapK") {
    it("should transform Identifier pattern") {
      val pat = Pattern.Identifier[Id](Identifier("x"))
      val result = pat.mapK(idToOption)
      result shouldBe Pattern.Identifier[Option](Some(Identifier("x")))
    }

    it("should transform Wildcard pattern") {
      val pat = Pattern.Wildcard[Id]()
      val result = pat.mapK(idToOption)
      result shouldBe Pattern.Wildcard[Option]()
    }

    it("should transform Literal pattern") {
      val lit = Literal.IntLiteral[Id](1)
      val pat = Pattern.Literal[Id](lit)
      val result = pat.mapK(idToOption)
      result shouldBe Pattern.Literal[Option](Some(Literal.IntLiteral[Option](1)))
    }

    it("should transform As pattern") {
      val pat = Pattern.As[Id](Identifier("x"), Pattern.Wildcard[Id]())
      val result = pat.mapK(idToOption)
      result shouldBe Pattern.As[Option](Some(Identifier("x")), Some(Pattern.Wildcard[Option]()))
    }

    it("should transform Typed pattern") {
      val pat = Pattern.Typed[Id](Pattern.Wildcard[Id](), TypeIdentifier.name[Id](Identifier("Int")))
      val result = pat.mapK(idToOption)
      result shouldBe Pattern.Typed[Option](Some(Pattern.Wildcard[Option]()), Some(TypeIdentifier.name[Option](Some(Identifier("Int")))))
    }

    it("should transform Tuple pattern") {
      val pat = Pattern.Tuple[Id](Vector(Pattern.Wildcard[Id](), Pattern.Identifier[Id](Identifier("y"))))
      val result = pat.mapK(idToOption)
      result shouldBe Pattern.Tuple[Option](Vector(Some(Pattern.Wildcard[Option]()), Some(Pattern.Identifier[Option](Some(Identifier("y"))))))
    }

    it("should transform Product pattern") {
      val pat = Pattern.Product[Id](TypeIdentifier.name[Id](Identifier("Some")), Vector(Pattern.Wildcard[Id]()))
      val result = pat.mapK(idToOption)
      result shouldBe Pattern.Product[Option](Some(TypeIdentifier.name[Option](Some(Identifier("Some")))), Vector(Some(Pattern.Wildcard[Option]())))
    }
  }
}
