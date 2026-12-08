package software.kes.scaletta.internal.library.standard

import org.scalatest.funspec.AnyFunSpec
import org.scalatest.matchers.should.Matchers
import software.kes.scaletta.api._
import software.kes.scaletta.internal.types.TypeRegistryImpl

final class StandardTypesSubtypingSpec extends AnyFunSpec with Matchers {
  describe("StandardTypes") {
    val registry = new TypeRegistryImpl
    val standardTypes = new StandardTypesImpl(registry)

    it("Some[A] should be a subtype of Option[A] (not an alias)") {
      val A = Type.variable(0)
      val someA = TypeApplier.fromNode(standardTypes.SomeT).applyAll(A)
      val optionA = TypeApplier.fromNode(standardTypes.OptionT).applyAll(A)

      val universe = registry.build()

      universe.hierarchy.isSubtype(someA, optionA) shouldBe true
      universe.hierarchy.isSubtype(optionA, someA) shouldBe false // This will fail if it's an alias
    }

    it("::[A] should be a subtype of List[A] (not an alias)") {
      val A = Type.variable(0)
      val consA = TypeApplier.fromNode(standardTypes.ConsT).applyAll(A)
      val listA = TypeApplier.fromNode(standardTypes.ListT).applyAll(A)

      val universe = registry.build()

      universe.hierarchy.isSubtype(consA, listA) shouldBe true
      universe.hierarchy.isSubtype(listA, consA) shouldBe false // This will fail if it's an alias
    }

    it("None should be a subtype of Option[Int] and share it with Some[Int]") {
      val optionInt = TypeApplier.fromNode(standardTypes.OptionT).applyAll(standardTypes.IntT)
      val optionString = TypeApplier.fromNode(standardTypes.OptionT).applyAll(standardTypes.StringT)
      val someInt = TypeApplier.fromNode(standardTypes.SomeT).applyAll(standardTypes.IntT)
      val hierarchy = registry.build().hierarchy

      hierarchy.isSubtype(standardTypes.NoneT, optionInt) shouldBe true
      hierarchy.isSubtype(standardTypes.NoneT, optionString) shouldBe true
      hierarchy.isSubtype(someInt, optionInt) shouldBe true
      hierarchy.isSubtype(optionInt, standardTypes.NoneT) shouldBe false
      hierarchy.relationshipFor(standardTypes.NoneT, someInt).commonSupertype shouldBe Some(optionInt)
      hierarchy.relationshipFor(someInt, standardTypes.NoneT).commonSupertype shouldBe Some(optionInt)
    }

    it("Nil should be a subtype of List[Int] and share it with ::[Int]") {
      val listInt = TypeApplier.fromNode(standardTypes.ListT).applyAll(standardTypes.IntT)
      val listString = TypeApplier.fromNode(standardTypes.ListT).applyAll(standardTypes.StringT)
      val consInt = TypeApplier.fromNode(standardTypes.ConsT).applyAll(standardTypes.IntT)
      val hierarchy = registry.build().hierarchy

      hierarchy.isSubtype(standardTypes.NilT, listInt) shouldBe true
      hierarchy.isSubtype(standardTypes.NilT, listString) shouldBe true
      hierarchy.isSubtype(consInt, listInt) shouldBe true
      hierarchy.isSubtype(listInt, standardTypes.NilT) shouldBe false
      hierarchy.relationshipFor(standardTypes.NilT, consInt).commonSupertype shouldBe Some(listInt)
      hierarchy.relationshipFor(consInt, standardTypes.NilT).commonSupertype shouldBe Some(listInt)
    }

    it("Iterable, Seq and IterableOnce should be in the scaletta.collection package") {
      val universe = registry.build()
      universe.nameIndex.get(Packages.scalettaCollection.qualify(StandardTypes.names.IterableT)) shouldBe Some(standardTypes.IterableT)
      universe.nameIndex.get(Packages.scalettaCollection.qualify(StandardTypes.names.SeqT)) shouldBe Some(standardTypes.SeqT)
      universe.nameIndex.get(Packages.scalettaCollection.qualify(StandardTypes.names.IterableOnceT)) shouldBe Some(standardTypes.IterableOnceT)
      universe.nameIndex.get(Packages.scaletta.qualify(StandardTypes.names.IterableT)) shouldBe None
      universe.nameIndex.get(Packages.scaletta.qualify(StandardTypes.names.SeqT)) shouldBe None
      universe.nameIndex.get(Packages.scaletta.qualify(StandardTypes.names.IterableOnceT)) shouldBe None
    }

    it("Iterable[A] should be a subtype of IterableOnce[A] (not an alias)") {
      val A = Type.variable(0)
      val iterableA = TypeApplier.fromNode(standardTypes.IterableT).applyAll(A)
      val iterableOnceA = TypeApplier.fromNode(standardTypes.IterableOnceT).applyAll(A)

      val hierarchy = registry.build().hierarchy

      hierarchy.isSubtype(iterableA, iterableOnceA) shouldBe true
      hierarchy.isSubtype(iterableOnceA, iterableA) shouldBe false
    }

    it("Seq[A] and Set[A] should be subtypes of Iterable[A] (not aliases)") {
      val A = Type.variable(0)
      val seqA = TypeApplier.fromNode(standardTypes.SeqT).applyAll(A)
      val setA = TypeApplier.fromNode(standardTypes.SetT).applyAll(A)
      val iterableA = TypeApplier.fromNode(standardTypes.IterableT).applyAll(A)

      val hierarchy = registry.build().hierarchy

      hierarchy.isSubtype(seqA, iterableA) shouldBe true
      hierarchy.isSubtype(iterableA, seqA) shouldBe false

      hierarchy.isSubtype(setA, iterableA) shouldBe true
      hierarchy.isSubtype(iterableA, setA) shouldBe false
    }

    it("Option[A] should be a subtype of IterableOnce[A], but not Iterable[A]") {
      val A = Type.variable(0)
      val optionA = TypeApplier.fromNode(standardTypes.OptionT).applyAll(A)
      val iterableOnceA = TypeApplier.fromNode(standardTypes.IterableOnceT).applyAll(A)
      val iterableA = TypeApplier.fromNode(standardTypes.IterableT).applyAll(A)

      val hierarchy = registry.build().hierarchy

      hierarchy.isSubtype(optionA, iterableOnceA) shouldBe true
      hierarchy.isSubtype(iterableOnceA, optionA) shouldBe false

      hierarchy.isSubtype(optionA, iterableA) shouldBe false
      hierarchy.isSubtype(iterableA, optionA) shouldBe false
    }

    it("List[A] and Vector[A] should be subtypes of Seq[A] (not aliases)") {
      val A = Type.variable(0)
      val listA = TypeApplier.fromNode(standardTypes.ListT).applyAll(A)
      val vectorA = TypeApplier.fromNode(standardTypes.VectorT).applyAll(A)
      val seqA = TypeApplier.fromNode(standardTypes.SeqT).applyAll(A)

      val hierarchy = registry.build().hierarchy

      hierarchy.isSubtype(listA, seqA) shouldBe true
      hierarchy.isSubtype(seqA, listA) shouldBe false

      hierarchy.isSubtype(vectorA, seqA) shouldBe true
      hierarchy.isSubtype(seqA, vectorA) shouldBe false
    }

    it("List[A], ::[A], Nil, Vector[A], and Set[A] should transitively be subtypes of Iterable[A] and IterableOnce[A]") {
      val intT = standardTypes.IntT
      val listInt = TypeApplier.fromNode(standardTypes.ListT).applyAll(intT)
      val consInt = TypeApplier.fromNode(standardTypes.ConsT).applyAll(intT)
      val vectorInt = TypeApplier.fromNode(standardTypes.VectorT).applyAll(intT)
      val setInt = TypeApplier.fromNode(standardTypes.SetT).applyAll(intT)
      val iterableInt = TypeApplier.fromNode(standardTypes.IterableT).applyAll(intT)
      val iterableOnceInt = TypeApplier.fromNode(standardTypes.IterableOnceT).applyAll(intT)

      val hierarchy = registry.build().hierarchy

      hierarchy.isSubtype(listInt, iterableInt) shouldBe true
      hierarchy.isSubtype(consInt, iterableInt) shouldBe true
      hierarchy.isSubtype(standardTypes.NilT, iterableInt) shouldBe true
      hierarchy.isSubtype(vectorInt, iterableInt) shouldBe true
      hierarchy.isSubtype(setInt, iterableInt) shouldBe true

      hierarchy.isSubtype(listInt, iterableOnceInt) shouldBe true
      hierarchy.isSubtype(consInt, iterableOnceInt) shouldBe true
      hierarchy.isSubtype(standardTypes.NilT, iterableOnceInt) shouldBe true
      hierarchy.isSubtype(vectorInt, iterableOnceInt) shouldBe true
      hierarchy.isSubtype(setInt, iterableOnceInt) shouldBe true
    }

    it("should find Seq[Int] as common supertype for List[Int] and Vector[Int]") {
      val intT = standardTypes.IntT
      val listInt = TypeApplier.fromNode(standardTypes.ListT).applyAll(intT)
      val vectorInt = TypeApplier.fromNode(standardTypes.VectorT).applyAll(intT)
      val seqInt = TypeApplier.fromNode(standardTypes.SeqT).applyAll(intT)

      val hierarchy = registry.build().hierarchy

      hierarchy.relationshipFor(listInt, vectorInt).commonSupertype shouldBe Some(seqInt)
      hierarchy.relationshipFor(vectorInt, listInt).commonSupertype shouldBe Some(seqInt)
    }
  }
}
