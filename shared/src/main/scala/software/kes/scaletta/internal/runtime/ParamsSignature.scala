package software.kes.scaletta.internal.runtime

import software.kes.scaletta.api.{Type, TypeId}
import software.kes.scaletta.common.{BasicType, BasicTypes}
import software.kes.scaletta.internal.runtime.VarAddress.Encoded

import scala.collection.immutable.ArraySeq

trait ParamsSignature {
  def paramCount: Int

  def param(index: Int): VarAddress.Encoded

  def basicTypeOf(index: Int): BasicType

  def stackOffsetOf(index: Int): Int

  def typeCounts(basicType: BasicType): Int
}

object ParamsSignature {
  def of(types: Type[TypeId]*): ParamsSignature =
    fromSeq(types)

  def fromSeq(params: Iterable[Type[TypeId]]): ParamsSignature = {
    val types = params.map(BasicTypes.fromType).toArray
    val counts = new Array[Int](BasicTypes.MaxValue + 1)
    val out = new Array[VarAddress.Encoded](params.size)
    var i = types.length - 1
    while (i >= 0) {
      val t = types(i)
      val occCount = counts(t)
      counts(t) += 1
      out(i) = VarAddress.encode(t, occCount)
      i -= 1
    }
    new ConcreteParamsSignature(ArraySeq.unsafeWrapArray(out), ArraySeq.unsafeWrapArray(counts))
  }

  def forCustomInterpolator(spliceCount: Int): ParamsSignature =
    new CustomInterpolatorParamsSignature(2 * spliceCount.max(0) + 1)

  val empty: ParamsSignature = new ConcreteParamsSignature(ArraySeq.empty, ArraySeq.fill(BasicTypes.MaxValue + 1)(0))

  /**
   * This is intended for interaction with native functions. It used to create an ArgumentReader from
   * the operand stack.
   *
   * Each parameter is encoded as a pair of a basic type and a stack offset into the specialized stack
   * for that basic type.
   * This assumes that arguments were pushed onto the stack from left to right.
   * (i.e., the top of the stack will contain the last argument)
   */
  private class ConcreteParamsSignature(val params: ArraySeq[VarAddress.Encoded],
                                        _typeCounts: ArraySeq[Int]) extends ParamsSignature {
    def paramCount: Int = params.length

    def param(index: Int): VarAddress.Encoded = params(index)

    def basicTypeOf(index: Int): BasicType = VarAddress.decodeBasicType(params(index))

    def stackOffsetOf(index: Int): Int = VarAddress.decodeStackOffset(params(index))

    def typeCounts(basicType: BasicType): Int = _typeCounts(basicType)

    override def equals(other: Any): Boolean = other match {
      case that: ConcreteParamsSignature =>
        params == that.params
      case _ => false
    }

    override def hashCode(): Int = params.hashCode()

    override def toString: String =
      params.map(p => BasicTypes.friendlyName(VarAddress.decodeBasicType(p)))
        .mkString("ParamsSignature(", ", ", ")")
  }

  private final class CustomInterpolatorParamsSignature(val paramCount: Int) extends ParamsSignature {
    def param(index: Int): Encoded = VarAddress.encode(BasicTypes.Object, paramCount - 1 - index)

    def basicTypeOf(index: Int): BasicType = BasicTypes.Object

    def stackOffsetOf(index: Int): Int = paramCount - 1 - index

    def typeCounts(basicType: BasicType): Int =
      basicType match {
        case BasicTypes.Object => paramCount
        case _ => 0
      }

    override def equals(other: Any): Boolean = other match {
      case that: CustomInterpolatorParamsSignature =>
        paramCount == that.paramCount
      case _ => false
    }

    override def hashCode(): Int = paramCount.hashCode()

    override def toString: String =
      (0 until paramCount).map(_ => BasicTypes.friendlyName(BasicTypes.Object))
        .mkString("ParamsSignature(", ", ", ")")
  }
}
