package software.kes.scaletta.api

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import software.kes.scaletta.api.dsl._

class FormalParameterSpec extends AnyFunSuite with Matchers {
  test("FormalParameter.apply should allow String for name") {
    val typ = Type.Nominal(TypeId(41))
    val p = FormalParameter("x", typ)
    p.name.value shouldBe "x"
    p.typ shouldBe typ
    p.default shouldBe None
    p.callByName shouldBe false
  }

  test("FormalParameter.apply should allow default value") {
    val typ = Type.Nominal(TypeId(43))
    val p = FormalParameter("y", typ, Some(100))
    p.name.value shouldBe "y"
    p.typ shouldBe typ
    p.default shouldBe Some(100)
    p.callByName shouldBe false
  }

  test("FormalParameter.apply should allow explicit callByName flag") {
    val typ = Type.Nominal(TypeId(45))
    val p = FormalParameter("x", typ, None, callByName = true)
    p.name.value shouldBe "x"
    p.typ shouldBe typ
    p.default shouldBe None
    p.callByName shouldBe true
  }

  test("FormalParameter.byName should create callByName parameter with no default") {
    val typ = Type.Nominal(TypeId(46))
    val p = FormalParameter.byName("x", typ)
    p.name.value shouldBe "x"
    p.typ shouldBe typ
    p.default shouldBe None
    p.callByName shouldBe true

    val pWithDefault = FormalParameter.byName("y", typ, Some(10))
    pWithDefault.name.value shouldBe "y"
    pWithDefault.typ shouldBe typ
    pWithDefault.default shouldBe Some(10)
    pWithDefault.callByName shouldBe true
  }

  test("FormalParameter.byName fluent helper should return a copy with callByName = true") {
    val typ = Type.Nominal(TypeId(47))
    val p1 = FormalParameter("x", typ)
    p1.callByName shouldBe false

    val p2 = p1.byName
    p2.name shouldBe p1.name
    p2.typ shouldBe p1.typ
    p2.default shouldBe p1.default
    p2.callByName shouldBe true

    val p3 = FormalParameter("y", typ, Some(43)).byName
    p3.name.value shouldBe "y"
    p3.typ shouldBe typ
    p3.default shouldBe Some(43)
    p3.callByName shouldBe true
  }

  test("DSL should allow ofType operator for FormalParameter construction") {
    import software.kes.scaletta.api.dsl._
    val typ = Type.Nominal(TypeId(47))
    val p = "z" ofType typ
    p.name.value shouldBe "z"
    p.typ shouldBe typ
    p.default shouldBe None
    p.callByName shouldBe false
  }

  test("DSL should allow ofByNameType operator for by-name FormalParameter construction") {
    import software.kes.scaletta.api.dsl._
    val typ = Type.Nominal(TypeId(48))
    val p = "z" ofByNameType typ
    p.name.value shouldBe "z"
    p.typ shouldBe typ
    p.default shouldBe None
    p.callByName shouldBe true
  }

  test("DSL should allow implicit conversion from String to Name") {
    import software.kes.scaletta.api.dsl._
    val name: Name = "foo"
    name.value shouldBe "foo"
  }

  test("FormalParameter should provide constructors for primitive types") {
    import software.kes.scaletta.internal.runtime.CoreTypes

    FormalParameter.boolean("p2", Some(true)) shouldBe FormalParameter("p2", CoreTypes.BooleanT, Some(true))
    FormalParameter.byte("p3", Some(1.toByte)) shouldBe FormalParameter("p3", CoreTypes.ByteT, Some(1.toByte))
    FormalParameter.char("p4", Some('a')) shouldBe FormalParameter("p4", CoreTypes.CharT, Some('a'))
    FormalParameter.double("p5", Some(3.14)) shouldBe FormalParameter("p5", CoreTypes.DoubleT, Some(3.14))
    FormalParameter.float("p6", Some(1.23f)) shouldBe FormalParameter("p6", CoreTypes.FloatT, Some(1.23f))
    FormalParameter.int("p7", Some(41)) shouldBe FormalParameter("p7", CoreTypes.IntT, Some(41))
    FormalParameter.long("p8", Some(123L)) shouldBe FormalParameter("p8", CoreTypes.LongT, Some(123L))
    FormalParameter.short("p9", Some(2.toShort)) shouldBe FormalParameter("p9", CoreTypes.ShortT, Some(2.toShort))
    FormalParameter.string("p10", Some("hello")) shouldBe FormalParameter("p10", CoreTypes.StringT, Some("hello"))
  }

  test("VariadicParameter should support construction and byName helpers") {
    val typ = Type.Nominal(TypeId(47))
    val v1 = VariadicParameter("args", typ)
    v1.name.value shouldBe "args"
    v1.typ shouldBe typ
    v1.callByName shouldBe false

    val v2 = v1.byName
    v2.name.value shouldBe "args"
    v2.typ shouldBe typ
    v2.callByName shouldBe true

    val v3 = VariadicParameter.byName("rest", typ)
    v3.name.value shouldBe "rest"
    v3.typ shouldBe typ
    v3.callByName shouldBe true

    val v4 = "args" ofVariadicType typ
    v4.callByName shouldBe false

    val v5 = "rest" ofVariadicByNameType typ
    v5.callByName shouldBe true
  }
}
