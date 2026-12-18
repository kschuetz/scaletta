package software.kes.scaletta.services

import software.kes.scaletta.api.Random

object DefaultRandom {
  def create(underlying: scala.util.Random = new scala.util.Random): DefaultRandom =
    new DefaultRandom(underlying)
}

final class DefaultRandom(underlying: scala.util.Random) extends Random {
  def nextBoolean(): Boolean = underlying.nextBoolean()

  def nextDouble(): Double = underlying.nextDouble()

  def between(minInclusive: Double, maxExclusive: Double): Double =
    underlying.between(minInclusive, maxExclusive)

  def nextFloat(): Float = underlying.nextFloat()

  def between(minInclusive: Float, maxExclusive: Float): Float =
    underlying.between(minInclusive, maxExclusive)

  def nextInt(): Int = underlying.nextInt()

  def nextInt(n: Int): Int = underlying.nextInt(n)

  def between(minInclusive: Int, maxExclusive: Int): Int =
    underlying.between(minInclusive, maxExclusive)

  def nextLong(): Long = underlying.nextLong()

  def nextLong(n: Long): Long = underlying.nextLong(n)

  def between(minInclusive: Long, maxExclusive: Long): Long =
    underlying.between(minInclusive, maxExclusive)

  def nextString(length: Int): String = underlying.nextString(length)

  def nextPrintableChar(): Char = underlying.nextPrintableChar()
}
