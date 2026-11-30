package software.kes.scaletta.internal.runtime

import software.kes.scaletta.api.{Type, TypeId}
import software.kes.scaletta.common.{BasicType, BasicTypes}
import software.kes.scaletta.util.stack.ByteStack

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

  def fromControlStack(control: ByteStack, count: Int): ParamsSignature = {
    if (count == 0) empty
    else {
      val counts = new Array[Int](BasicTypes.MaxValue + 1)
      val out = new Array[VarAddress.Encoded](count)
      var k = 0
      while (k < count) {
        val t = control.unsafeRead(k)
        val occCount = counts(t)
        counts(t) += 1
        val argIndex = count - 1 - k
        out(argIndex) = VarAddress.encode(t, occCount)
        k += 1
      }
      new ConcreteParamsSignature(ArraySeq.unsafeWrapArray(out), ArraySeq.unsafeWrapArray(counts))
    }
  }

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
}
