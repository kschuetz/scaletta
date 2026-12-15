package software.kes.scaletta.internal.builtins

import org.scalatest.funspec.AnyFunSpec
import org.scalatest.matchers.should.Matchers
import software.kes.scaletta.api._
import software.kes.scaletta.internal.symbols.{SignatureQuery, SignatureQueryParameter}
import software.kes.scaletta.internal.types.{TypeRegistryImpl, TypeUniverse}
import software.kes.scaletta.util.NonEmptyVector

class OverloadTableSpec extends AnyFunSpec with Matchers {

  import Fixtures._

  describe("OverloadTable.findCandidates") {
    it("should find an exact match") {
      val query = SignatureQuery.of(intT)
      table.findCandidates(universe, query) should contain(fn1)
    }

    it("should find candidates based on subtyping") {
      // Int is a subtype of Number, so fn2 should be a candidate for Int input
      val query = SignatureQuery.of(intT)
      val candidates = table.findCandidates(universe, query)
      candidates should contain allOf(fn1, fn2)
    }

    it("should NOT find candidates if query type is a supertype of formal parameter") {
      // Number is a supertype of Int. fn1 expects Int.
      // A function expecting Int cannot take a general Number.
      val query = SignatureQuery.of(numberT)
      val candidates = table.findCandidates(universe, query)
      candidates should contain(fn2)
      candidates should not contain fn1
    }

    it("should support Unknown parameter in query") {
      val query = SignatureQuery.of(SignatureQueryParameter.Unknown)
      val candidates = table.findCandidates(universe, query)
      candidates should contain allOf(fn1, fn2)
      candidates should not contain fn3 // fn3 has different group structure
    }

    it("should match multiple parameter groups") {
      val query = SignatureQuery.ofGroups(
        SignatureQuery.Group(Vector(intT)),
        SignatureQuery.Group(Vector(stringT))
      )
      table.findCandidates(universe, query) should contain(fn3)
    }

    it("should return empty list if no variations match the number of groups") {
      val query = SignatureQuery.of(intT, stringT) // 1 group with 2 params
      table.findCandidates(universe, query) shouldBe empty
    }

    it("should return empty list if no variations match the number of parameters in a group") {
      val query = SignatureQuery.ofGroups(
        SignatureQuery.Group(Vector(intT, intT))
      )
      table.findCandidates(universe, query) shouldBe empty
    }

    it("should match when Unknown is used in one of multiple groups") {
      val query = SignatureQuery.ofGroups(
        SignatureQuery.Group(Vector(SignatureQueryParameter.Unknown)),
        SignatureQuery.Group(Vector(stringT))
      )
      table.findCandidates(universe, query) should contain(fn3)
    }

    it("should match variadic method with zero varargs") {
      val tableWithVar = OverloadTable(List(fnVar1))
      val query = SignatureQuery.of(intT)
      tableWithVar.findCandidates(universe, query) should contain(fnVar1)
    }

    it("should match variadic method with single vararg") {
      val tableWithVar = OverloadTable(List(fnVar1))
      val query = SignatureQuery.of(intT, stringT)
      tableWithVar.findCandidates(universe, query) should contain(fnVar1)
    }

    it("should match variadic method with multiple varargs") {
      val tableWithVar = OverloadTable(List(fnVar1))
      val query = SignatureQuery.of(intT, stringT, stringT)
      tableWithVar.findCandidates(universe, query) should contain(fnVar1)
    }

    it("should reject variadic method when fewer arguments than fixed parameters are provided") {
      val tableWithVar = OverloadTable(List(fnVarReject))
      val query = SignatureQuery.of(intT)
      tableWithVar.findCandidates(universe, query) shouldBe empty
    }

    it("should reject variadic method when varargs do not match element type") {
      val tableWithVar = OverloadTable(List(fnVar1))
      val query = SignatureQuery.of(intT, intT)
      tableWithVar.findCandidates(universe, query) shouldBe empty
    }

    it("should match single empty parameter group when query has zero groups") {
      val emptyTable = OverloadTable(List(fnEmpty))
      emptyTable.findCandidates(universe, SignatureQuery.empty) should contain(fnEmpty)
    }

    describe("default parameter values") {
      it("should find candidate when trailing parameter with default is omitted") {
        val fnWithDefault = NativeFunctionDefinition(
          paramGroups = ParameterGroup.single(
            FormalParameter(Name("a"), intT),
            FormalParameter(Name("b"), stringT, default = Some("hello"))
          ),
          returnType = intT,
          pure = true,
          nativeFunctionId = NativeFunctionId(151)
        )
        val table = OverloadTable(List(fnWithDefault))
        val query = SignatureQuery.of(intT)
        table.findCandidates(universe, query) should contain(fnWithDefault)
      }

      it("should find candidate when multiple trailing parameters with defaults are omitted") {
        val fnMultiDefaults = NativeFunctionDefinition(
          paramGroups = ParameterGroup.single(
            FormalParameter(Name("a"), intT),
            FormalParameter(Name("b"), stringT, default = Some("hello")),
            FormalParameter(Name("c"), numberT, default = Some(41))
          ),
          returnType = intT,
          pure = true,
          nativeFunctionId = NativeFunctionId(157)
        )
        val table = OverloadTable(List(fnMultiDefaults))
        val query = SignatureQuery.of(intT)
        table.findCandidates(universe, query) should contain(fnMultiDefaults)
      }

      it("should reject candidate when omitted parameter lacks a default value") {
        val fnRequired = NativeFunctionDefinition(
          paramGroups = ParameterGroup.single(
            FormalParameter(Name("a"), intT),
            FormalParameter(Name("b"), stringT)
          ),
          returnType = intT,
          pure = true,
          nativeFunctionId = NativeFunctionId(163)
        )
        val table = OverloadTable(List(fnRequired))
        val query = SignatureQuery.of(intT)
        table.findCandidates(universe, query) shouldBe empty
      }

      it("should match variadic candidate when fixed parameters have defaults and fewer arguments are provided") {
        val fnVarDefault = NativeFunctionDefinition(
          paramGroups = Vector(
            ParameterGroup.variadic(
              Vector(
                FormalParameter(Name("a"), intT),
                FormalParameter(Name("b"), stringT, default = Some("opt"))
              ),
              VariadicParameter(Name("rest"), numberT)
            )
          ),
          returnType = anyT,
          pure = true,
          nativeFunctionId = NativeFunctionId(167)
        )
        val table = OverloadTable(List(fnVarDefault))
        val query = SignatureQuery.of(intT)
        table.findCandidates(universe, query) should contain(fnVarDefault)
      }
    }
  }

  describe("OverloadTable.resolveBestMatch") {
    it("should return the single matching candidate") {
      val query = SignatureQuery.ofGroups(
        SignatureQuery.Group(Vector(intT)),
        SignatureQuery.Group(Vector(stringT))
      )
      table.resolveBestMatch(universe, query) shouldBe Right(fn3)
    }

    it("should return NotFound if no candidates match") {
      val query = SignatureQuery.of(stringT)
      table.resolveBestMatch(universe, query) shouldBe Left(ResolutionError.NotFound)
    }

    it("should resolve to the most specific candidate") {
      // Both fn1 (Int) and fn2 (Number) match for Int input, but fn1 is more specific
      val query = SignatureQuery.of(intT)
      table.resolveBestMatch(universe, query) shouldBe Right(fn1)
    }

    it("should return Ambiguous if multiple candidates match and none is more specific") {
      val fnAmb1 = NativeFunctionDefinition(
        paramGroups = ParameterGroup.single(FormalParameter(Name("a"), anyT)),
        returnType = intT,
        pure = true,
        nativeFunctionId = NativeFunctionId(43)
      )
      val fnAmb2 = NativeFunctionDefinition(
        paramGroups = ParameterGroup.single(FormalParameter(Name("a"), anyT)),
        returnType = stringT,
        pure = true,
        nativeFunctionId = NativeFunctionId(47)
      )
      val tableAmb = OverloadTable(List(fnAmb1, fnAmb2))
      val query = SignatureQuery.of(intT)
      tableAmb.resolveBestMatch(universe, query) shouldBe Left(ResolutionError.Ambiguous)
    }

    it("should resolve variadic method with zero varargs") {
      val tableWithVar = OverloadTable(List(fnVar1))
      val query = SignatureQuery.of(intT)
      tableWithVar.resolveBestMatch(universe, query) shouldBe Right(fnVar1)
    }

    it("should prefer exact fixed-arity overload over variadic overload") {
      val fnFixed = NativeFunctionDefinition(
        paramGroups = ParameterGroup.single(FormalParameter(Name("a"), intT)),
        returnType = intT,
        pure = true,
        nativeFunctionId = NativeFunctionId(61)
      )
      val fnVariadic = NativeFunctionDefinition(
        paramGroups = Vector(
          ParameterGroup.variadic(
            Vector(FormalParameter(Name("a"), intT)),
            VariadicParameter(Name("rest"), intT)
          )
        ),
        returnType = intT,
        pure = true,
        nativeFunctionId = NativeFunctionId(67)
      )
      val tableWithBoth = OverloadTable(List(fnFixed, fnVariadic))

      // 1 argument: both match, but fixed arity is strictly more specific
      val query1 = SignatureQuery.of(intT)
      tableWithBoth.resolveBestMatch(universe, query1) shouldBe Right(fnFixed)

      // 2 arguments: only variadic matches
      val query2 = SignatureQuery.of(intT, intT)
      tableWithBoth.resolveBestMatch(universe, query2) shouldBe Right(fnVariadic)
    }

    it("should disambiguate variadic overloads by element subtyping") {
      val fnVarInt = NativeFunctionDefinition(
        paramGroups = Vector(
          ParameterGroup.variadic(
            Vector.empty,
            VariadicParameter(Name("rest"), intT)
          )
        ),
        returnType = intT,
        pure = true,
        nativeFunctionId = NativeFunctionId(71)
      )
      val fnVarNumber = NativeFunctionDefinition(
        paramGroups = Vector(
          ParameterGroup.variadic(
            Vector.empty,
            VariadicParameter(Name("rest"), numberT)
          )
        ),
        returnType = numberT,
        pure = true,
        nativeFunctionId = NativeFunctionId(73)
      )
      val tableVar = OverloadTable(List(fnVarInt, fnVarNumber))

      // Int <: Number, so Int* is more specific than Number*
      val queryInt = SignatureQuery.of(intT, intT)
      tableVar.resolveBestMatch(universe, queryInt) shouldBe Right(fnVarInt)

      val queryNumber = SignatureQuery.of(numberT, intT)
      tableVar.resolveBestMatch(universe, queryNumber) shouldBe Right(fnVarNumber)
    }

    it("should resolve single empty parameter group when query has zero groups") {
      val emptyTable = OverloadTable(List(fnEmpty))
      emptyTable.resolveBestMatch(universe, SignatureQuery.empty) shouldBe Right(fnEmpty)
    }

    it("should score conversion costs across multiple trailing variadic arguments") {
      import software.kes.scaletta.internal.runtime.CoreTypes
      val fnVarLong = NativeFunctionDefinition(
        paramGroups = Vector(
          ParameterGroup.variadic(
            Vector.empty,
            VariadicParameter(Name("rest"), CoreTypes.LongT)
          )
        ),
        returnType = CoreTypes.StringT,
        pure = true,
        nativeFunctionId = NativeFunctionId(79)
      )
      val fnVarDouble = NativeFunctionDefinition(
        paramGroups = Vector(
          ParameterGroup.variadic(
            Vector.empty,
            VariadicParameter(Name("rest"), CoreTypes.DoubleT)
          )
        ),
        returnType = CoreTypes.StringT,
        pure = true,
        nativeFunctionId = NativeFunctionId(83)
      )
      // Int -> Long cost 1 each (total cost 2 for 2 args)
      // Int -> Double cost 3 each (total cost 6 for 2 args)
      val tableVarConversions = OverloadTable(List(fnVarLong, fnVarDouble))
      val query = SignatureQuery.of(CoreTypes.IntT, CoreTypes.IntT)
      tableVarConversions.resolveBestMatch(universe, query) shouldBe Right(fnVarLong)
    }

    it("should find a match via widening when no exact match is available") {
      import software.kes.scaletta.internal.runtime.CoreTypes
      val fnDouble = NativeFunctionDefinition(
        paramGroups = ParameterGroup.single(FormalParameter(Name("a"), CoreTypes.DoubleT)),
        returnType = CoreTypes.StringT,
        pure = true,
        nativeFunctionId = NativeFunctionId(101)
      )
      val tableOnlyDouble = OverloadTable(List(fnDouble))
      val query = SignatureQuery.of(CoreTypes.IntT)
      tableOnlyDouble.resolveBestMatch(universe, query) shouldBe Right(fnDouble)
    }

    it("should prefer subtyping match over widening match") {
      import software.kes.scaletta.internal.runtime.CoreTypes
      val fnDouble = NativeFunctionDefinition(
        paramGroups = ParameterGroup.single(FormalParameter(Name("a"), CoreTypes.DoubleT)),
        returnType = CoreTypes.StringT,
        pure = true,
        nativeFunctionId = NativeFunctionId(101)
      )
      // fn2 (Number) is a subtype match for Int input.
      // fnDouble is a widening match for Int input.
      val tableWithBoth = OverloadTable(List(fn2, fnDouble))
      val query = SignatureQuery.of(intT)
      tableWithBoth.resolveBestMatch(universe, query) shouldBe Right(fn2)
    }

    it("should prefer a widening match with lower cost") {
      import software.kes.scaletta.internal.runtime.CoreTypes
      val fnLong = NativeFunctionDefinition(
        paramGroups = ParameterGroup.single(FormalParameter(Name("a"), CoreTypes.LongT)),
        returnType = CoreTypes.StringT,
        pure = true,
        nativeFunctionId = NativeFunctionId(53)
      )
      val fnDouble = NativeFunctionDefinition(
        paramGroups = ParameterGroup.single(FormalParameter(Name("a"), CoreTypes.DoubleT)),
        returnType = CoreTypes.StringT,
        pure = true,
        nativeFunctionId = NativeFunctionId(59)
      )
      // Int -> Long cost 1
      // Int -> Double cost 3
      val table = OverloadTable(List(fnLong, fnDouble))
      val query = SignatureQuery.of(CoreTypes.IntT)
      table.resolveBestMatch(universe, query) shouldBe Right(fnLong)
    }

    it("should find conversion candidate when trailing parameter with default is omitted") {
      import software.kes.scaletta.internal.runtime.CoreTypes
      val fnConversionWithDefault = NativeFunctionDefinition(
        paramGroups = ParameterGroup.single(
          FormalParameter(Name("a"), CoreTypes.DoubleT),
          FormalParameter(Name("b"), stringT, default = Some("default"))
        ),
        returnType = stringT,
        pure = true,
        nativeFunctionId = NativeFunctionId(173)
      )
      val table = OverloadTable(List(fnConversionWithDefault))
      val query = SignatureQuery.of(CoreTypes.IntT)
      table.findCandidatesWithConversions(universe, query) should contain(fnConversionWithDefault)
      table.resolveBestMatch(universe, query) shouldBe Right(fnConversionWithDefault)
    }
  }

  describe("OverloadTable polymorphic resolution") {
    it("should resolve ground functions on fast-path without regression") {
      table.resolveFunctionCall(universe, Vector(Vector(intT))) shouldBe Right(fn1)
      table.resolveFunctionCall(universe, Vector(Vector(numberT))) shouldBe Right(fn2)
      table.resolveFunctionCall(universe, Vector(Vector(intT), Vector(stringT))) shouldBe Right(fn3)
      table.resolveFunctionCall(universe, Vector(Vector(stringT))) shouldBe Left(ResolutionError.NotFound)
    }

    it("should specialize receiver scope type variables (Option[A].get: A)") {
      val resInt = OverloadTable.resolveMethodCall(universe, Vector(fnOptionGet), optionOf(intT), Vector.empty)
      resInt shouldBe a[Right[_, _]]
      resInt.map(_.returnType) shouldBe Right(intT)
      resInt.map(_.paramGroups.head.params.head.typ) shouldBe Right(optionOf(intT))

      val resStr = OverloadTable.resolveMethodCall(universe, Vector(fnOptionGet), optionOf(stringT), Vector.empty)
      resStr shouldBe a[Right[_, _]]
      resStr.map(_.returnType) shouldBe Right(stringT)
      resStr.map(_.paramGroups.head.params.head.typ) shouldBe Right(optionOf(stringT))
    }

    it("should specialize multi-parameter receiver types (Map[K, V].get(key: K): Option[V])") {
      val res = OverloadTable.resolveMethodCall(
        universe,
        Vector(fnMapGet),
        mapOf(stringT, intT),
        Vector(Vector(stringT))
      )
      res shouldBe a[Right[_, _]]
      res.map(_.returnType) shouldBe Right(optionOf(intT))
      res.map(_.paramGroups.head.params(0).typ) shouldBe Right(mapOf(stringT, intT))
      res.map(_.paramGroups.head.params(1).typ) shouldBe Right(stringT)
    }

    it("should unify method-level type variables (Option[A].getOrElse(default: B): B)") {
      val res = OverloadTable.resolveMethodCall(
        universe,
        Vector(fnOptionGetOrElse),
        optionOf(intT),
        Vector(Vector(intT))
      )
      res shouldBe a[Right[_, _]]
      res.map(_.returnType) shouldBe Right(intT)
      res.map(_.paramGroups.head.params(0).typ) shouldBe Right(optionOf(intT))
      res.map(_.paramGroups.head.params(1).typ) shouldBe Right(intT)
    }

    it("should reject incompatible arguments for specialized polymorphic parameters") {
      // Map[String, Int].get expects String key, but Int argument is provided
      val resMismatchArg = OverloadTable.resolveMethodCall(
        universe,
        Vector(fnMapGet),
        mapOf(stringT, intT),
        Vector(Vector(intT))
      )
      resMismatchArg shouldBe Left(ResolutionError.NotFound)

      // Option[A].get expects Option receiver, but Int receiver is provided
      val resMismatchRecv = OverloadTable.resolveMethodCall(
        universe,
        Vector(fnOptionGet),
        intT,
        Vector.empty
      )
      resMismatchRecv shouldBe Left(ResolutionError.NotFound)
    }

    it("should prefer concrete overload over polymorphic overload") {
      val fnConcrete = NativeFunctionDefinition(
        paramGroups = ParameterGroup.single(FormalParameter(Name("x"), stringT)),
        returnType = stringT,
        pure = true,
        nativeFunctionId = NativeFunctionId(131)
      )
      val fnPoly = NativeFunctionDefinition(
        paramGroups = ParameterGroup.single(FormalParameter(Name("x"), Type.Variable(0, 0))),
        returnType = Type.Variable(0, 0),
        pure = true,
        nativeFunctionId = NativeFunctionId(137)
      )

      val res = OverloadTable.resolveFunctionCall(universe, Vector(fnConcrete, fnPoly), Vector(Vector(stringT)))
      res shouldBe Right(fnConcrete)
    }

    it("should prefer ground supertype overload over polymorphic overload") {
      val fnGround = NativeFunctionDefinition(
        paramGroups = ParameterGroup.single(FormalParameter(Name("x"), numberT)),
        returnType = stringT,
        pure = true,
        nativeFunctionId = NativeFunctionId(139)
      )
      val fnPoly = NativeFunctionDefinition(
        paramGroups = ParameterGroup.single(FormalParameter(Name("x"), Type.Variable(0, 0))),
        returnType = Type.Variable(0, 0),
        pure = true,
        nativeFunctionId = NativeFunctionId(149)
      )

      val res = OverloadTable.resolveFunctionCall(universe, Vector(fnPoly, fnGround), Vector(Vector(intT)))
      res shouldBe Right(fnGround)
    }

    it("should prefer fixed polymorphic overload over variadic polymorphic overload") {
      val fnFixed = NativeFunctionDefinition(
        paramGroups = ParameterGroup.single(FormalParameter(Name("elem"), Type.Variable(0, 0))),
        returnType = vectorOf(Type.Variable(0, 0)),
        pure = true,
        nativeFunctionId = NativeFunctionId(151)
      )
      val fnVariadic = NativeFunctionDefinition(
        paramGroups = Vector(
          ParameterGroup.variadic(
            Vector.empty,
            VariadicParameter(Name("elems"), Type.Variable(0, 0))
          )
        ),
        returnType = vectorOf(Type.Variable(0, 0)),
        pure = true,
        nativeFunctionId = NativeFunctionId(157)
      )

      val res = OverloadTable.resolveFunctionCall(universe, Vector(fnFixed, fnVariadic), Vector(Vector(intT)))
      res shouldBe Right(fnFixed.copy(
        paramGroups = ParameterGroup.single(FormalParameter(Name("elem"), intT)),
        returnType = vectorOf(intT)
      ))
    }

    it("should resolve multi-argument polymorphic variadics with unified type") {
      val fnVariadic = NativeFunctionDefinition(
        paramGroups = Vector(
          ParameterGroup.variadic(
            Vector.empty,
            VariadicParameter(Name("elems"), Type.Variable(0, 0))
          )
        ),
        returnType = vectorOf(Type.Variable(0, 0)),
        pure = true,
        nativeFunctionId = NativeFunctionId(163)
      )

      val res = OverloadTable.resolveFunctionCall(
        universe,
        Vector(fnVariadic),
        Vector(Vector(intT, intT, intT))
      )
      res shouldBe Right(fnVariadic.copy(
        paramGroups = Vector(
          ParameterGroup.variadic(
            Vector.empty,
            VariadicParameter(Name("elems"), intT)
          )
        ),
        returnType = vectorOf(intT)
      ))
    }

    it("should infer common supertype for heterogeneous variadic arguments in polymorphic function") {
      val fnVariadic = NativeFunctionDefinition(
        paramGroups = Vector(
          ParameterGroup.variadic(
            Vector.empty,
            VariadicParameter(Name("elems"), Type.Variable(0, 0))
          )
        ),
        returnType = vectorOf(Type.Variable(0, 0)),
        pure = true,
        nativeFunctionId = NativeFunctionId(167)
      )

      val res = OverloadTable.resolveFunctionCall(
        universe,
        Vector(fnVariadic),
        Vector(Vector(intT, stringT))
      )
      res shouldBe Right(fnVariadic.copy(
        paramGroups = Vector(
          ParameterGroup.variadic(
            Vector.empty,
            VariadicParameter(Name("elems"), anyT)
          )
        ),
        returnType = vectorOf(anyT)
      ))
    }

    it("should ground zero-argument polymorphic variadic call to Nothing without expected return type") {
      import software.kes.scaletta.internal.runtime.CoreTypes
      val fnVariadic = NativeFunctionDefinition(
        paramGroups = Vector(
          ParameterGroup.variadic(
            Vector.empty,
            VariadicParameter(Name("elems"), Type.Variable(0, 0))
          )
        ),
        returnType = vectorOf(Type.Variable(0, 0)),
        pure = true,
        nativeFunctionId = NativeFunctionId(169)
      )

      val res = OverloadTable.resolveFunctionCall(
        universe,
        Vector(fnVariadic),
        Vector(Vector.empty)
      )
      res shouldBe Right(fnVariadic.copy(
        paramGroups = Vector(
          ParameterGroup.variadic(
            Vector.empty,
            VariadicParameter(Name("elems"), CoreTypes.NothingT)
          )
        ),
        returnType = vectorOf(CoreTypes.NothingT)
      ))
    }

    it("should instantiate zero-argument polymorphic variadic call using expected return type") {
      val fnVariadic = NativeFunctionDefinition(
        paramGroups = Vector(
          ParameterGroup.variadic(
            Vector.empty,
            VariadicParameter(Name("elems"), Type.Variable(0, 0))
          )
        ),
        returnType = vectorOf(Type.Variable(0, 0)),
        pure = true,
        nativeFunctionId = NativeFunctionId(171)
      )

      val res = OverloadTable.resolveFunctionCall(
        universe,
        Vector(fnVariadic),
        Vector(Vector.empty),
        expectedReturnType = Some(vectorOf(intT))
      )
      res shouldBe Right(fnVariadic.copy(
        paramGroups = Vector(
          ParameterGroup.variadic(
            Vector.empty,
            VariadicParameter(Name("elems"), intT)
          )
        ),
        returnType = vectorOf(intT)
      ))
    }

    it("should detect symmetric ambiguity between polymorphic overloads") {
      val fnBar1 = NativeFunctionDefinition(
        paramGroups = ParameterGroup.single(
          FormalParameter(Name("x"), Type.Variable(0, 0)),
          FormalParameter(Name("y"), intT)
        ),
        returnType = intT,
        pure = true,
        nativeFunctionId = NativeFunctionId(173)
      )
      val fnBar2 = NativeFunctionDefinition(
        paramGroups = ParameterGroup.single(
          FormalParameter(Name("x"), intT),
          FormalParameter(Name("y"), Type.Variable(0, 0))
        ),
        returnType = intT,
        pure = true,
        nativeFunctionId = NativeFunctionId(179)
      )

      val res = OverloadTable.resolveFunctionCall(
        universe,
        Vector(fnBar1, fnBar2),
        Vector(Vector(intT, intT))
      )
      res shouldBe Left(ResolutionError.Ambiguous)
    }

    it("should report Ambiguous when multiple polymorphic overloads have identical specialized signatures") {
      val fnPoly1 = NativeFunctionDefinition(
        paramGroups = ParameterGroup.single(FormalParameter(Name("x"), Type.Variable(0, 0))),
        returnType = intT,
        pure = true,
        nativeFunctionId = NativeFunctionId(181)
      )
      val fnPoly2 = NativeFunctionDefinition(
        paramGroups = ParameterGroup.single(FormalParameter(Name("x"), Type.Variable(0, 0))),
        returnType = stringT,
        pure = true,
        nativeFunctionId = NativeFunctionId(191)
      )

      val res = OverloadTable.resolveFunctionCall(universe, Vector(fnPoly1, fnPoly2), Vector(Vector(intT)))
      res shouldBe Left(ResolutionError.Ambiguous)
    }

    it("should support conversion matching with polymorphic definitions") {
      import software.kes.scaletta.internal.runtime.CoreTypes
      val fnCompute = NativeFunctionDefinition(
        paramGroups = ParameterGroup.single(
          FormalParameter(Name("x"), Type.Variable(0, 0)),
          FormalParameter(Name("factor"), CoreTypes.DoubleT)
        ),
        returnType = Type.tuple(Type.Variable(0, 0), CoreTypes.DoubleT),
        pure = true,
        nativeFunctionId = NativeFunctionId(151)
      )

      val res = OverloadTable.resolveFunctionCall(
        universe,
        Vector(fnCompute),
        Vector(Vector(stringT, CoreTypes.IntT))
      )
      res shouldBe Right(fnCompute.copy(
        paramGroups = ParameterGroup.single(
          FormalParameter(Name("x"), stringT),
          FormalParameter(Name("factor"), CoreTypes.DoubleT)
        ),
        returnType = Type.tuple(stringT, CoreTypes.DoubleT)
      ))
    }

    it("should resolve parameterless polymorphic call with explicit type arguments (Vector.empty[Int])") {
      val res = OverloadTable.resolveFunctionCall(
        universe,
        Vector(fnEmpty),
        Vector.empty,
        initialSubs = Map(Type.Variable(0, 0) -> intT),
        expectedReturnType = None
      )
      res shouldBe Right(fnEmpty.copy(
        returnType = vectorOf(intT)
      ))
    }
  }

  object Fixtures {
    val ns: PackagePath.Absolute = Packages.scaletta
    val registry: TypeRegistryImpl = new TypeRegistryImpl()
    val anyT: Type.Nominal[TypeId] = registry.addRefType(ns.qualify(Name("Any")), RuntimeTypeInfo.any)
    val numberT: Type.Nominal[TypeId] = registry.addRefType(ns.qualify(Name("Number")), RuntimeTypeInfo.any)
    val intT: Type.Nominal[TypeId] = registry.addValueType(ns.qualify(Name("Int")), RuntimeTypeInfo.any)
    val stringT: Type.Nominal[TypeId] = registry.addRefType(ns.qualify(Name("String")), RuntimeTypeInfo.any)

    val optionParam: TypeParameter[TypeId] = TypeParameter.covariant[TypeId]
    val optionCtor: Type.Constructor[TypeId] = registry.addTypeConstructor(ns.qualify(Name("Option")), NonEmptyVector(optionParam), RuntimeTypeInfo.any)

    def optionOf(t: Type[TypeId]): ProperType[TypeId] =
      Type.applied(optionCtor, TypeArgument(optionParam, t))

    val vectorParam: TypeParameter[TypeId] = TypeParameter.covariant[TypeId]
    val vectorCtor: Type.Constructor[TypeId] = registry.addTypeConstructor(ns.qualify(Name("Vector")), NonEmptyVector(vectorParam), RuntimeTypeInfo.any)

    def vectorOf(t: Type[TypeId]): ProperType[TypeId] =
      Type.applied(vectorCtor, TypeArgument(vectorParam, t))

    val mapParamK: TypeParameter[TypeId] = TypeParameter.invariant[TypeId]
    val mapParamV: TypeParameter[TypeId] = TypeParameter.invariant[TypeId]
    val mapCtor: Type.Constructor[TypeId] = registry.addTypeConstructor(ns.qualify(Name("Map")), NonEmptyVector(mapParamK, mapParamV), RuntimeTypeInfo.any)

    def mapOf(k: Type[TypeId], v: Type[TypeId]): ProperType[TypeId] =
      Type.applied(mapCtor, TypeArgument(mapParamK, k), TypeArgument(mapParamV, v))

    registry.addRelationship(anyT, numberT)
    registry.addRelationship(numberT, intT)
    registry.addRelationship(anyT, stringT)

    val universe: TypeUniverse = registry.build()

    val fnOptionGet = NativeFunctionDefinition(
      paramGroups = ParameterGroup.single(FormalParameter(Name("this"), optionOf(Type.Variable(0, 0)))),
      returnType = Type.Variable(0, 0),
      pure = true,
      nativeFunctionId = NativeFunctionId(103)
    )

    val fnMapGet = NativeFunctionDefinition(
      paramGroups = ParameterGroup.single(
        FormalParameter(Name("this"), mapOf(Type.Variable(0, 0), Type.Variable(0, 1))),
        FormalParameter(Name("key"), Type.Variable(0, 0))
      ),
      returnType = optionOf(Type.Variable(0, 1)),
      pure = true,
      nativeFunctionId = NativeFunctionId(107)
    )

    val fnOptionGetOrElse = NativeFunctionDefinition(
      paramGroups = ParameterGroup.single(
        FormalParameter(Name("this"), optionOf(Type.Variable(0, 0))),
        FormalParameter(Name("default"), Type.Variable(1, 0))
      ),
      returnType = Type.Variable(1, 0),
      pure = true,
      nativeFunctionId = NativeFunctionId(109)
    )

    val fnEmpty = NativeFunctionDefinition(
      paramGroups = Vector(ParameterGroup(Vector.empty, None)),
      returnType = vectorOf(Type.Variable(0, 0)),
      pure = true,
      nativeFunctionId = NativeFunctionId(113)
    )

    val fn1 = NativeFunctionDefinition(
      paramGroups = ParameterGroup.single(FormalParameter(Name("a"), intT)),
      returnType = intT,
      pure = true,
      nativeFunctionId = NativeFunctionId(41)
    )

    val fn2 = NativeFunctionDefinition(
      paramGroups = ParameterGroup.single(FormalParameter(Name("a"), numberT)),
      returnType = stringT,
      pure = true,
      nativeFunctionId = NativeFunctionId(43)
    )

    val fn3 = NativeFunctionDefinition(
      paramGroups = Vector(
        ParameterGroup(Vector(FormalParameter(Name("a"), intT))),
        ParameterGroup(Vector(FormalParameter(Name("b"), stringT)))
      ),
      returnType = anyT,
      pure = true,
      nativeFunctionId = NativeFunctionId(47)
    )

    val fnVar1 = NativeFunctionDefinition(
      paramGroups = Vector(
        ParameterGroup.variadic(
          Vector(FormalParameter(Name("a"), intT)),
          VariadicParameter(Name("rest"), stringT)
        )
      ),
      returnType = anyT,
      pure = true,
      nativeFunctionId = NativeFunctionId(53)
    )

    val fnVarReject = NativeFunctionDefinition(
      paramGroups = Vector(
        ParameterGroup.variadic(
          Vector(
            FormalParameter(Name("a"), intT),
            FormalParameter(Name("b"), stringT)
          ),
          VariadicParameter(Name("rest"), numberT)
        )
      ),
      returnType = anyT,
      pure = true,
      nativeFunctionId = NativeFunctionId(89)
    )

    val table = OverloadTable(List(fn1, fn2, fn3))
  }
}
