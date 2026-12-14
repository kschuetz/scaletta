package software.kes.scaletta.internal.library.standard.testsupport

import software.kes.scaletta.api.Packages.scalettaCollection
import software.kes.scaletta.api.{Name, NativeFunctionId, Type, TypeId}
import software.kes.scaletta.internal.Universe
import software.kes.scaletta.internal.ast.TermSymbolId
import software.kes.scaletta.internal.builtins.MethodResolver
import software.kes.scaletta.internal.library.standard.StandardTypes
import software.kes.scaletta.internal.symbols.{SignatureQuery, SignatureQueryParameter}

final class CollectionsLookup(methodResolver: MethodResolver) {
  private val universe = methodResolver.asInstanceOf[Universe]

  abstract class MethodLookupBase(typeName: Name) {
    protected val typ: Type[TypeId] = universe.typeUniverse.nameIndex
      .get(scalettaCollection.qualify(typeName)) match {
      case Some(c: Type.Constructor[TypeId]) => c
      case Some(n: Type.Nominal[TypeId]) => n
      case Some(s: Type.Singleton[TypeId]) => s
      case Some(other) => throw new AssertionError(s"Type $typeName is not a nominal type or constructor: $other")
      case None => throw new AssertionError(s"Could not find type $typeName")
    }

    val map: NativeFunctionId = resolve("map", SignatureQuery.of(SignatureQueryParameter.unknown))
    val flatMap: NativeFunctionId = resolve("flatMap", SignatureQuery.of(SignatureQueryParameter.unknown))
    lazy val withFilter: NativeFunctionId = resolve("withFilter", SignatureQuery.of(SignatureQueryParameter.unknown))

    protected def resolve(name: String, query: SignatureQuery): NativeFunctionId =
      methodResolver.resolveBestMethod(typ, Name(name), query) match {
        case Right(method) => method.nativeFunctionId
        case Left(err) => throw new AssertionError(s"Could not resolve method $name for $typeName: $err")
      }
  }

  abstract class CollectionBase(typeName: Name) extends MethodLookupBase(typeName) {
    val filter: NativeFunctionId = resolve("filter", SignatureQuery.of(SignatureQueryParameter.unknown))
    val filterNot: NativeFunctionId = resolve("filterNot", SignatureQuery.of(SignatureQueryParameter.unknown))
    val take: NativeFunctionId = resolve("take", SignatureQuery.of(SignatureQueryParameter.unknown))
    val drop: NativeFunctionId = resolve("drop", SignatureQuery.of(SignatureQueryParameter.unknown))
    val slice: NativeFunctionId = resolve("slice", SignatureQuery.of(SignatureQueryParameter.unknown, SignatureQueryParameter.unknown))
    val tail: NativeFunctionId = resolve("tail", SignatureQuery.empty)
    val init: NativeFunctionId = resolve("init", SignatureQuery.empty)
    val splitAt: NativeFunctionId = resolve("splitAt", SignatureQuery.of(SignatureQueryParameter.unknown))
    val concat: NativeFunctionId = resolve("concat", SignatureQuery.of(SignatureQueryParameter.unknown))
    val zip: NativeFunctionId = resolve("zip", SignatureQuery.of(SignatureQueryParameter.unknown))
    val zipWithIndex: NativeFunctionId = resolve("zipWithIndex", SignatureQuery.empty)
    val scanLeft: NativeFunctionId = resolve("scanLeft", SignatureQuery.of(SignatureQueryParameter.unknown).addGroup(SignatureQueryParameter.unknown))
    val takeWhile: NativeFunctionId = resolve("takeWhile", SignatureQuery.of(SignatureQueryParameter.unknown))
    val dropWhile: NativeFunctionId = resolve("dropWhile", SignatureQuery.of(SignatureQueryParameter.unknown))
    val partition: NativeFunctionId = resolve("partition", SignatureQuery.of(SignatureQueryParameter.unknown))
    val span: NativeFunctionId = resolve("span", SignatureQuery.of(SignatureQueryParameter.unknown))

    val isEmpty: NativeFunctionId = resolve("isEmpty", SignatureQuery.empty)
    val nonEmpty: NativeFunctionId = resolve("nonEmpty", SignatureQuery.empty)
    val size: NativeFunctionId = resolve("size", SignatureQuery.empty)
    val knownSize: NativeFunctionId = resolve("knownSize", SignatureQuery.empty)
    val hasDefiniteSize: NativeFunctionId = resolve("hasDefiniteSize", SignatureQuery.empty)

    val head: NativeFunctionId = resolve("head", SignatureQuery.empty)
    val headOption: NativeFunctionId = resolve("headOption", SignatureQuery.empty)
    val last: NativeFunctionId = resolve("last", SignatureQuery.empty)
    val lastOption: NativeFunctionId = resolve("lastOption", SignatureQuery.empty)

    val exists: NativeFunctionId = resolve("exists", SignatureQuery.of(SignatureQueryParameter.unknown))
    val forall: NativeFunctionId = resolve("forall", SignatureQuery.of(SignatureQueryParameter.unknown))
    val find: NativeFunctionId = resolve("find", SignatureQuery.of(SignatureQueryParameter.unknown))
    val count: NativeFunctionId = resolve("count", SignatureQuery.of(SignatureQueryParameter.unknown))

    val foldLeft: NativeFunctionId = resolve("foldLeft", SignatureQuery.of(SignatureQueryParameter.unknown).addGroup(SignatureQueryParameter.unknown))
    val reduceLeft: NativeFunctionId = resolve("reduceLeft", SignatureQuery.of(SignatureQueryParameter.unknown))
    val reduceLeftOption: NativeFunctionId = resolve("reduceLeftOption", SignatureQuery.of(SignatureQueryParameter.unknown))
    val foreach: NativeFunctionId = resolve("foreach", SignatureQuery.of(SignatureQueryParameter.unknown))

    val mkString: NativeFunctionId = resolve("mkString", SignatureQuery.empty)
    val mkStringSep: NativeFunctionId = resolve("mkString", SignatureQuery.of(SignatureQueryParameter.unknown))
    val mkStringPrefixSepSuffix: NativeFunctionId = resolve("mkString", SignatureQuery.of(SignatureQueryParameter.unknown, SignatureQueryParameter.unknown, SignatureQueryParameter.unknown))
  }

  abstract class SeqBase(typeName: Name) extends CollectionBase(typeName) {
    lazy val prepended: NativeFunctionId = resolve("prepended", SignatureQuery.of(SignatureQueryParameter.unknown))
    lazy val prependOp: NativeFunctionId = resolve("+:", SignatureQuery.of(SignatureQueryParameter.unknown))
    lazy val prependedAll: NativeFunctionId = resolve("prependedAll", SignatureQuery.of(SignatureQueryParameter.unknown))
    lazy val prependAllOp: NativeFunctionId = resolve("++:", SignatureQuery.of(SignatureQueryParameter.unknown))

    lazy val appended: NativeFunctionId = resolve("appended", SignatureQuery.of(SignatureQueryParameter.unknown))
    lazy val appendOp: NativeFunctionId = resolve(":+", SignatureQuery.of(SignatureQueryParameter.unknown))
    lazy val appendedAll: NativeFunctionId = resolve("appendedAll", SignatureQuery.of(SignatureQueryParameter.unknown))
    lazy val appendAllOp: NativeFunctionId = resolve(":++", SignatureQuery.of(SignatureQueryParameter.unknown))

    lazy val concatOp: NativeFunctionId = resolve("++", SignatureQuery.of(SignatureQueryParameter.unknown))

    lazy val padTo: NativeFunctionId = resolve("padTo", SignatureQuery.of(SignatureQueryParameter.unknown, SignatureQueryParameter.unknown))
    lazy val patch: NativeFunctionId = resolve("patch", SignatureQuery.of(SignatureQueryParameter.unknown, SignatureQueryParameter.unknown, SignatureQueryParameter.unknown))
  }

  abstract class ListBase(typeName: Name) extends SeqBase(typeName) {
    lazy val consOp: NativeFunctionId = resolve("::", SignatureQuery.of(SignatureQueryParameter.unknown))
    lazy val concatListOp: NativeFunctionId = resolve(":::", SignatureQuery.of(SignatureQueryParameter.unknown))
  }

  abstract class CollectionWithFilterBase(typeName: Name) extends MethodLookupBase(typeName) {
    val foreach: NativeFunctionId = resolve("foreach", SignatureQuery.of(SignatureQueryParameter.unknown))
  }

  abstract class MapBase(typeName: Name) {
    protected val typ: Type[TypeId] = universe.typeUniverse.nameIndex
      .get(scalettaCollection.qualify(typeName)) match {
      case Some(c: Type.Constructor[TypeId]) => c
      case Some(n: Type.Nominal[TypeId]) => n
      case Some(other) => throw new AssertionError(s"Type $typeName is not a nominal type or constructor: $other")
      case None => throw new AssertionError(s"Could not find type $typeName")
    }

    protected def resolve(name: String, query: SignatureQuery): NativeFunctionId =
      methodResolver.resolveBestMethod(typ, Name(name), query) match {
        case Right(method) => method.nativeFunctionId
        case Left(err) => throw new AssertionError(s"Could not resolve method $name for $typeName: $err")
      }

    val get: NativeFunctionId = resolve("get", SignatureQuery.of(SignatureQueryParameter.unknown))
    val apply: NativeFunctionId = resolve("apply", SignatureQuery.of(SignatureQueryParameter.unknown))
    val contains: NativeFunctionId = resolve("contains", SignatureQuery.of(SignatureQueryParameter.unknown))
    val updated: NativeFunctionId = resolve("updated", SignatureQuery.of(SignatureQueryParameter.unknown, SignatureQueryParameter.unknown))
    val removed: NativeFunctionId = resolve("removed", SignatureQuery.of(SignatureQueryParameter.unknown))
    val keys: NativeFunctionId = resolve("keys", SignatureQuery.empty)
    val values: NativeFunctionId = resolve("values", SignatureQuery.empty)
    val keySet: NativeFunctionId = resolve("keySet", SignatureQuery.empty)
    val mapValues: NativeFunctionId = resolve("mapValues", SignatureQuery.of(SignatureQueryParameter.unknown))
    val filterKeys: NativeFunctionId = resolve("filterKeys", SignatureQuery.of(SignatureQueryParameter.unknown))
  }

  object list extends ListBase(StandardTypes.names.ListT)

  object nilMethods extends ListBase(StandardTypes.names.NilT)

  object vector extends SeqBase(StandardTypes.names.VectorT)

  object seq extends SeqBase(StandardTypes.names.SeqT)

  object set extends CollectionBase(StandardTypes.names.SetT)

  object iterable extends CollectionBase(StandardTypes.names.IterableT)

  object map extends MapBase(StandardTypes.names.MapT)

  object listWithFilter extends CollectionWithFilterBase(StandardTypes.names.ListWithFilterT)

  object vectorWithFilter extends CollectionWithFilterBase(StandardTypes.names.VectorWithFilterT)

  val nil: NativeFunctionId =
    methodResolver.resolveBestStaticFunction(scalettaCollection.qualify(StandardTypes.names.NilT), SignatureQuery.empty) match {
      case Right(method) => method.nativeFunctionId
      case Left(err) => throw new AssertionError(s"Could not resolve Nil: $err")
    }

  object vectorCompanion {
    private val companionType: Type[TypeId] =
      Type.Singleton(TermSymbolId.Static(scalettaCollection.qualify(StandardTypes.names.VectorT)))

    val apply: NativeFunctionId = resolve("apply", SignatureQuery.of(SignatureQueryParameter.unknown))
    val empty: NativeFunctionId = resolve("empty", SignatureQuery.empty)

    private def resolve(name: String, query: SignatureQuery): NativeFunctionId =
      methodResolver.resolveBestMethod(companionType, Name(name), query) match {
        case Right(method) => method.nativeFunctionId
        case Left(err) => throw new AssertionError(s"Could not resolve method $name for Vector companion: $err")
      }
  }

  object listCompanion {
    private val companionType: Type[TypeId] =
      Type.Singleton(TermSymbolId.Static(scalettaCollection.qualify(StandardTypes.names.ListT)))

    val apply: NativeFunctionId = resolve("apply", SignatureQuery.of(SignatureQueryParameter.unknown))
    val empty: NativeFunctionId = resolve("empty", SignatureQuery.empty)

    private def resolve(name: String, query: SignatureQuery): NativeFunctionId =
      methodResolver.resolveBestMethod(companionType, Name(name), query) match {
        case Right(method) => method.nativeFunctionId
        case Left(err) => throw new AssertionError(s"Could not resolve method $name for List companion: $err")
      }
  }

  object setCompanion {
    private val companionType: Type[TypeId] =
      Type.Singleton(TermSymbolId.Static(scalettaCollection.qualify(StandardTypes.names.SetT)))

    val apply: NativeFunctionId = resolve("apply", SignatureQuery.of(SignatureQueryParameter.unknown))
    val empty: NativeFunctionId = resolve("empty", SignatureQuery.empty)

    private def resolve(name: String, query: SignatureQuery): NativeFunctionId =
      methodResolver.resolveBestMethod(companionType, Name(name), query) match {
        case Right(method) => method.nativeFunctionId
        case Left(err) => throw new AssertionError(s"Could not resolve method $name for Set companion: $err")
      }
  }

  object mapCompanion {
    private val companionType: Type[TypeId] =
      Type.Singleton(TermSymbolId.Static(scalettaCollection.qualify(StandardTypes.names.MapT)))

    val apply: NativeFunctionId = resolve("apply", SignatureQuery.of(SignatureQueryParameter.unknown))
    val empty: NativeFunctionId = resolve("empty", SignatureQuery.empty)

    private def resolve(name: String, query: SignatureQuery): NativeFunctionId =
      methodResolver.resolveBestMethod(companionType, Name(name), query) match {
        case Right(method) => method.nativeFunctionId
        case Left(err) => throw new AssertionError(s"Could not resolve method $name for Map companion: $err")
      }
  }
}
