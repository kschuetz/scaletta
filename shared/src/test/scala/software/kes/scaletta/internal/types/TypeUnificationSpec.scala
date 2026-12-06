package software.kes.scaletta.internal.types

import org.scalatest.funspec.AnyFunSpec
import org.scalatest.matchers.should.Matchers
import software.kes.scaletta.api._
import software.kes.scaletta.internal.ast.TermSymbolId
import software.kes.scaletta.util.NonEmptyVector

final class TypeUnificationSpec extends AnyFunSpec with Matchers {
  private val idInt = TypeId(41)
  private val idString = TypeId(43)
  private val idBoolean = TypeId(47)
  private val idDouble = TypeId(53)
  private val idOption = TypeId(59)
  private val idMap = TypeId(61)
  private val idList = TypeId(67)

  private val typeInt = Type.nominal(idInt)
  private val typeString = Type.nominal(idString)
  private val typeBoolean = Type.nominal(idBoolean)
  private val typeDouble = Type.nominal(idDouble)

  private val optionParam = TypeParameter.invariant[TypeId]
  private val optionCtor = Type.constructor(idOption, NonEmptyVector(optionParam))

  private val mapParamK = TypeParameter.invariant[TypeId]
  private val mapParamV = TypeParameter.invariant[TypeId]
  private val mapCtor = Type.constructor(idMap, NonEmptyVector(mapParamK, mapParamV))

  private val listParam = TypeParameter.invariant[TypeId]
  private val listCtor = Type.constructor(idList, NonEmptyVector(listParam))

  private def optionOf(t: Type[TypeId]): ProperType[TypeId] =
    Type.applied(optionCtor, TypeArgument(optionParam, t))

  private def mapOf(k: Type[TypeId], v: Type[TypeId]): ProperType[TypeId] =
    Type.applied(mapCtor, TypeArgument(mapParamK, k), TypeArgument(mapParamV, v))

  private def listOf(t: Type[TypeId]): ProperType[TypeId] =
    Type.applied(listCtor, TypeArgument(listParam, t))

  describe("TypeUnification") {
    describe("unify") {
      it("should return empty substitutions for identical ground nominal types") {
        TypeUnification.unify(typeInt, typeInt) shouldBe Some(Map.empty)
        TypeUnification.unify(typeString, typeString) shouldBe Some(Map.empty)
      }

      it("should return None for conflicting ground nominal types") {
        TypeUnification.unify(typeInt, typeString) shouldBe None
        TypeUnification.unify(typeString, typeBoolean) shouldBe None
      }

      it("should unify a first-order variable with a concrete type") {
        val v0 = Type.Variable(0, 0)
        TypeUnification.unify(v0, typeInt) shouldBe Some(Map(v0 -> typeInt))
      }

      it("should unify consistent re-bindings in tuple types") {
        val v0 = Type.Variable(0, 0)
        val pattern = Type.tuple(v0, v0)
        val concrete = Type.tuple(typeInt, typeInt)

        TypeUnification.unify(pattern, concrete) shouldBe Some(Map(v0 -> typeInt))
      }

      it("should fail when conflicting bindings are encountered in tuple types") {
        val v0 = Type.Variable(0, 0)
        val pattern = Type.tuple(v0, v0)
        val concrete = Type.tuple(typeInt, typeString)

        TypeUnification.unify(pattern, concrete) shouldBe None
      }

      it("should fail when tuple arities do not match") {
        val v0 = Type.Variable(0, 0)
        val v1 = Type.Variable(0, 1)
        val pattern = Type.tuple(v0, v1)
        val concrete = Type.tuple(typeInt, typeString, typeBoolean)

        TypeUnification.unify(pattern, concrete) shouldBe None
      }

      it("should deconstruct applied types and bind nested type variables") {
        val v0 = Type.Variable(0, 0)
        val pattern = optionOf(v0)
        val concrete = optionOf(typeString)

        TypeUnification.unify(pattern, concrete) shouldBe Some(Map(v0 -> typeString))
      }

      it("should fail applied type unification when constructors do not match") {
        val v0 = Type.Variable(0, 0)
        val pattern = optionOf(v0)
        val concrete = listOf(typeString)

        TypeUnification.unify(pattern, concrete) shouldBe None
      }

      it("should unify higher-order function signatures across parameter and return types") {
        val vRecv = Type.Variable(0, 0)
        val vMethod = Type.Variable(1, 0)
        val pattern = Type.function(vRecv)(vMethod)
        val concrete = Type.function(typeInt)(typeString)

        TypeUnification.unify(pattern, concrete) shouldBe Some(Map(
          vRecv -> typeInt,
          vMethod -> typeString
        ))
      }

      it("should fail function unification when parameter arities do not match") {
        val v0 = Type.Variable(0, 0)
        val pattern = Type.function(v0, v0)(typeBoolean)
        val concrete = Type.function(typeInt)(typeBoolean)

        TypeUnification.unify(pattern, concrete) shouldBe None
      }

      it("should distinguish receiver-scope and method-scope variables without collision") {
        val vRecv0 = Type.Variable(0, 0)
        val vMethod0 = Type.Variable(1, 0)
        val pattern = mapOf(vRecv0, vMethod0)
        val concrete = mapOf(typeInt, typeString)

        TypeUnification.unify(pattern, concrete) shouldBe Some(Map(
          vRecv0 -> typeInt,
          vMethod0 -> typeString
        ))
      }

      it("should respect initialSubstitutions and validate consistency") {
        val v0 = Type.Variable(0, 0)
        val initial = Map(v0 -> typeInt)

        TypeUnification.unify(v0, typeInt, initial) shouldBe Some(Map(v0 -> typeInt))
        TypeUnification.unify(v0, typeString, initial) shouldBe None
      }

      it("should unify union types of identical size") {
        val v0 = Type.Variable(0, 0)
        val pattern = Type.union(v0, typeString)
        val concrete = Type.union(typeInt, typeString)

        TypeUnification.unify(pattern, concrete) shouldBe Some(Map(v0 -> typeInt))
      }

      it("should unify intersection types of identical size") {
        val v0 = Type.Variable(0, 0)
        val pattern = Type.intersection(v0, typeString)
        val concrete = Type.intersection(typeInt, typeString)

        TypeUnification.unify(pattern, concrete) shouldBe Some(Map(v0 -> typeInt))
      }

      it("should unify singleton, unit, top, and bottom atomic types") {
        val sym = TermSymbolId.Local("x", 0, 0)
        val singleton = Type.singleton[TypeId](sym)

        TypeUnification.unify(singleton, singleton) shouldBe Some(Map.empty)
        TypeUnification.unify(Type.unit[TypeId], Type.unit[TypeId]) shouldBe Some(Map.empty)
        TypeUnification.unify(Type.top[TypeId], Type.top[TypeId]) shouldBe Some(Map.empty)
        TypeUnification.unify(Type.bottom[TypeId], Type.bottom[TypeId]) shouldBe Some(Map.empty)

        TypeUnification.unify(Type.unit[TypeId], Type.top[TypeId]) shouldBe None
      }

      it("should unify applied types across subtyping hierarchy") {
        val idVec = TypeId(71)
        val idIter = TypeId(73)
        val vecParam = TypeParameter.invariant[TypeId]
        val iterParam = TypeParameter.invariant[TypeId]
        val vecCtor = Type.constructor(idVec, NonEmptyVector(vecParam))
        val iterCtor = Type.constructor(idIter, NonEmptyVector(iterParam))
        val iterApplied = Type.applied(iterCtor, TypeArgument(iterParam, Type.variable(0)))

        val hierarchy = AdjacencyTypeHierarchy.fromMap[TypeId](
          Map(vecCtor -> Set(iterApplied)),
          Set.empty
        )

        val v0 = Type.Variable(0, 0)
        val expected = Type.applied(iterCtor, TypeArgument(iterParam, v0))
        val actual = Type.applied(vecCtor, TypeArgument(vecParam, typeInt))

        TypeUnification.unify(expected, actual, hierarchy = Some(hierarchy)) shouldBe Some(Map(v0 -> typeInt))
      }
    }

    describe("instantiate") {
      it("should instantiate variables in applied types yielding concrete ground types") {
        val vMethod = Type.Variable(1, 0)
        val pattern = optionOf(vMethod)
        val subs = Map(vMethod -> typeBoolean)

        val instantiated = TypeUnification.instantiate(pattern, subs)

        instantiated shouldBe optionOf(typeBoolean)
        instantiated.isGround shouldBe true
      }

      it("should instantiate multi-scope variables in complex signatures") {
        val vRecv = Type.Variable(0, 0)
        val vMethod = Type.Variable(1, 0)
        val pattern = Type.function(vRecv)(mapOf(vRecv, vMethod))
        val subs = Map(
          vRecv -> typeInt,
          vMethod -> typeDouble
        )

        val instantiated = TypeUnification.instantiate(pattern, subs)

        instantiated shouldBe Type.function(typeInt)(mapOf(typeInt, typeDouble))
        instantiated.isGround shouldBe true
      }

      it("should instantiate variables in tuple, union, and intersection types") {
        val v0 = Type.Variable(0, 0)
        val v1 = Type.Variable(0, 1)
        val subs = Map(v0 -> typeInt, v1 -> typeString)

        val tuplePattern = Type.tuple(v0, v1)
        val unionPattern = Type.union(v0, v1)
        val intersectionPattern = Type.intersection(v0, v1)

        TypeUnification.instantiate(tuplePattern, subs) shouldBe Type.tuple(typeInt, typeString)
        TypeUnification.instantiate(unionPattern, subs) shouldBe Type.union(typeInt, typeString)
        TypeUnification.instantiate(intersectionPattern, subs) shouldBe Type.intersection(typeInt, typeString)
      }

      it("should leave unbound variables unchanged") {
        val v0 = Type.Variable(0, 0)
        val v1 = Type.Variable(0, 1)
        val pattern = Type.tuple(v0, v1)
        val subs = Map(v0 -> typeInt)

        val instantiated = TypeUnification.instantiate(pattern, subs)

        instantiated shouldBe Type.tuple(typeInt, v1)
        instantiated.isGround shouldBe false
      }

      it("should return ground atomic types as-is") {
        val subs = Map(Type.Variable(0, 0) -> typeInt)

        TypeUnification.instantiate(Type.unit[TypeId], subs) shouldBe Type.unit[TypeId]
        TypeUnification.instantiate(Type.top[TypeId], subs) shouldBe Type.top[TypeId]
        TypeUnification.instantiate(Type.bottom[TypeId], subs) shouldBe Type.bottom[TypeId]
        TypeUnification.instantiate(typeInt, subs) shouldBe typeInt
      }
    }
  }
}
