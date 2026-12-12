package aoc2026

import scala.annotation.tailrec
import aoc.Day
import aoc2026.Util.memoize

object Day08 extends Day:

  case class Input(seed: String, start: Int, length: Int)

  lazy val input = loadInput().foldLeft(Input("", 0, 0)):
    case (Input(_, start, len), s"Seed: $s")             => Input(s, start, len)
    case (Input(seed, _, len), s"Password start: $n")    => Input(seed, n.toInt, len)
    case (Input(seed, start, _), s"Password length: $n") => Input(seed, start, n.toInt)
    case x                                               => throw Exception(s"Unmatched: $x")

  def triangular_(n: Long): Long = n * (n + 1) / 2

  val triangular = memoize(triangular_)

  def invTriangular_(n: Long): Long =
    // Computing inverse triangular numbers seems to be very susceptible
    // to rounding issues, so after we get close we may have to adjust
    // up or down until the step's range really contains `n`.
    var step = ((math.sqrt(8.0 * n + 1) - 1) / 2).toLong
    while triangular(step) > n do step -= 1
    while triangular(step + 1) <= n do step += 1
    step

  val invTriangular = memoize(invTriangular_)

  def character(index: Long): Char =
    if index < input.seed.size then input.seed(index.toInt)
    else
      val adjIndex = index - input.seed.size
      val step     = invTriangular(adjIndex)
      val right    = triangular(step + 1)
      val srcIndex = right - adjIndex - 1
      character(step + srcIndex)

  // PART 1:
  // Make a password! There's an algorithm for expanding the given seed string
  // by copying characters in a very specific order from earlier on in the string.
  // Then you read a slice from the middle somewhere and that's the password.
  // You can solve this part by implementing the algorithm literally,
  // but predictably not the next part...
  lazy val part1 =
    (0 until input.length)
      .map(_.toLong + input.start - 1)
      .map(character)
      .mkString

  // PART 2:
  // Oops! Actually that slice starts 100 trillion indices thattaway -->
  //
  // A helpful key is realizing the width of each copied section (step) follows
  // triangular numbers. For any given character we can figure out which step
  // would have been responsible for copying it, and thus work out where it was
  // copied from. Do that recursively until you get back to the seed string
  // and this saves you from computing the intervening characters.
  // This solution is crazy fast! Both parts in ~10 ms total.
  lazy val part2 =
    val OFFSET = 100_000_000_000_000L
    (0 until input.length)
      .map(_.toLong + OFFSET + input.start - 1)
      .map(character)
      .mkString

  final def main(args: Array[String]): Unit =
    input // eval input before timing starts
    solveP1(() => part1)
    solveP2(() => part2)
