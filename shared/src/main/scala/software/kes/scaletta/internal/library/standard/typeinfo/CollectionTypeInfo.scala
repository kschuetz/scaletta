package software.kes.scaletta.internal.library.standard.typeinfo

import software.kes.scaletta.api.UnapplyStrategy.{unapplySeq, unapplyTwo, unapplyZero}
import software.kes.scaletta.api.{RuntimeTypeInfo, UnapplyResult}
import software.kes.scaletta.internal.library.standard.collection.{ListWithFilter, VectorWithFilter}

object CollectionTypeInfo {
  final val IterableOnceT = RuntimeTypeInfo(_.isInstanceOf[IterableOnce[_]],
    unapplySeq(_.isInstanceOf[IterableOnce[_]]))

  final val IterableT = RuntimeTypeInfo(_.isInstanceOf[Iterable[_]],
    unapplySeq(_.isInstanceOf[Iterable[_]]))

  final val ListT = RuntimeTypeInfo(_.isInstanceOf[List[_]],
    unapplySeq(_.isInstanceOf[List[_]]))

  final val ListCompanionT = RuntimeTypeInfo(_ == List)

  final val ListWithFilterT = RuntimeTypeInfo(_.isInstanceOf[ListWithFilter],
    unapplySeq(_.isInstanceOf[ListWithFilter]))

  final val ConsT = RuntimeTypeInfo(_.isInstanceOf[::[_]],
    unapplyTwo {
      case x :: xs => UnapplyResult.success2(x, xs)
      case _ => UnapplyResult.failure
    })

  final val NilT = RuntimeTypeInfo(_ == Nil,
    unapplyZero {
      case Nil => true
      case _ => false
    })

  final val VectorT = RuntimeTypeInfo(_.isInstanceOf[Vector[_]],
    unapplySeq(_.isInstanceOf[Vector[_]]))

  final val VectorCompanionT = RuntimeTypeInfo(_ == Vector)

  final val VectorWithFilterT = RuntimeTypeInfo(_.isInstanceOf[VectorWithFilter],
    unapplySeq(_.isInstanceOf[VectorWithFilter]))

  final val SeqT = RuntimeTypeInfo(_.isInstanceOf[Seq[_]],
    unapplySeq(_.isInstanceOf[Seq[_]]))

  final val SetT = RuntimeTypeInfo(_.isInstanceOf[Set[_]])

  final val SetCompanionT = RuntimeTypeInfo(_ == Set)

  final val MapT = RuntimeTypeInfo(_.isInstanceOf[Map[_, _]])

  final val MapCompanionT = RuntimeTypeInfo(_ == Map)
}
