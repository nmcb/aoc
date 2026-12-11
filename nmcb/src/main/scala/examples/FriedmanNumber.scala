package examples

import nmcb.predef.*

import java.lang.System.*
import scala.Option.when
import scala.collection.*
import scala.util.*


object FriedmanNumber:

  trait Operation derives CanEqual:
    def run(l: Int, r: Int): Option[Int]

  case object Addition extends Operation:
    def run(l: Int, r: Int): Option[Int] =
      Some(l + r)

  case object Subtraction extends Operation:
    def run(l: Int, r: Int): Option[Int] =
      Some(l - r)

  case object Multiplication extends Operation:
    def run(l: Int, r: Int): Option[Int] =
      Some(l * r)

  case object Division extends Operation:
    def run(l: Int, r: Int): Option[Int] =
      when(r != 0 && l % r == 0)(l / r)

  case object Exponentiation extends Operation:
    def run(l: Int, r: Int): Option[Int] =
      Some(math.pow(l, r).toInt)

  case object Concatenation extends Operation:
    def run(l: Int, r: Int): Option[Int] =
      sys.error(s"unimplemented, marker operation only which has special handling in computation order")

  object Operation:
    val all: Vector[Operation] =
      Vector(
        Addition,
        Subtraction,
        Multiplication,
        Division,
        Exponentiation,
        Concatenation
      )


  private val arithmeticOperations: Vector[Operation] =
    Operation.all.filterNot(_ == Concatenation)

  private def splits(digits: Vector[Int]): Vector[(Vector[Int], Vector[Int])] =
    for
      mask <- (1 until (1 << digits.size) - 1).toVector
      left  = digits.indices.filter(i => (mask & (1 << i)) != 0).map(digits).toVector
      right = digits.indices.filter(i => (mask & (1 << i)) == 0).map(digits).toVector
    yield (left, right)

  private val concatenationsMemo = Memo.empty[Vector[Int], Set[Int]]
  private def concatenations(digits: Vector[Int]): Set[Int] =
    concatenationsMemo.memoize(digits):
      if digits.size == 1 then Set(digits.head)
      else
        splits(digits).flatMap: (left, right) =>
          for
            l <- concatenations(left)
            r <- concatenations(right)
          yield s"$l$r".toInt
        .toSet

  private val computationsMemo = Memo.empty[Vector[Int], Set[Int]]
  private def computations(digits: Vector[Int]): Set[Int] =
    computationsMemo.memoize(digits):
      splits(digits).flatMap: (left, right) =>
        val leftValues: Set[Int]  = concatenations(left) ++ computations(left)
        val rightValues: Set[Int] = concatenations(right) ++ computations(right)
        for
          l <- leftValues
          r <- rightValues
          o <- arithmeticOperations
          v <- o.run(l, r)
        yield v
      .toSet

  def isFriedmanNumber(number: Int): Boolean =
    val digits: Vector[Int] = number.toString.toVector.map(_.asDigit).sorted
    computations(digits).contains(number)

  def sieve(max: Int): Seq[Int] =
    (0 to max).filter(isFriedmanNumber)


  def main(args: Array[String]): Unit =
    val max: Int         = Try(args(0).toInt).getOrElse(10000)
    val start: Long      = currentTimeMillis
    val result: Seq[Int] = sieve(max)

    println(s"friedman numbers up to $max:")
    println(result.mkString(", "))
    println(s"took ${currentTimeMillis - start} ms")