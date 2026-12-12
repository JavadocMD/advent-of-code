package aoc2026

import scala.annotation.tailrec
import aoc.Day

object Day11 extends Day:

  lazy val input = loadInput()

  object Long:
    def unapply(s: String): Option[Long] = s.toLongOption

  // PART 1:
  // We're given a program for a one-register computer
  // which computes the location for an item number.
  // The item number is given as the initial value of the
  // program accumulator. Find item 2026!
  lazy val part1 =
    input.foldLeft(2026L):
      case (acc, s"acc = acc + ${Long(n)} if acc < ${Long(cmp)}") => if acc < cmp then acc + n else acc
      case (acc, s"acc = acc + ${Long(n)} if acc > ${Long(cmp)}") => if acc > cmp then acc + n else acc
      case (acc, s"acc = ${Long(n)} - acc if acc < ${Long(cmp)}") => if acc < cmp then n - acc else acc
      case (acc, s"acc = ${Long(n)} - acc if acc > ${Long(cmp)}") => if acc > cmp then n - acc else acc
      case (acc, s"acc = acc + ${Long(n)}")                       => acc + n
      case (acc, s"acc = ${Long(n)} - acc")                       => n - acc
      case (acc, "")                                              => acc

  case class Range(a: Long, b: Long):
    assert(a < b)

    def intersect(other: Range): Option[Range] =
      val newA = math.max(other.a, a)
      val newB = math.min(other.b, b)
      if newA >= newB then None else Some(Range(newA, newB))

    def union(other: Range): List[Range] =
      if b < other.a || other.b < a then List(this, other)
      else List(Range(math.min(a, other.a), math.max(b, other.b)))

    def size: Long = b - a
  end Range

  def reverse(range: Range, instruction: String): List[Range] =
    val Range(a, b) = range
    instruction match
      case s"acc = acc + ${Long(n)} if acc < ${Long(cmp)}" =>
        val ifTrue  = Range(a - n, b - n).intersect(Range(scala.Long.MinValue, cmp))
        val ifFalse = range.intersect(Range(cmp, scala.Long.MaxValue))
        Iterator(ifTrue, ifFalse).flatten.toList

      case s"acc = acc + ${Long(n)} if acc > ${Long(cmp)}" =>
        val ifTrue  = Range(a - n, b - n).intersect(Range(cmp + 1, scala.Long.MaxValue))
        val ifFalse = range.intersect(Range(scala.Long.MinValue, cmp + 1))
        Iterator(ifTrue, ifFalse).flatten.toList

      case s"acc = ${Long(n)} - acc if acc < ${Long(cmp)}" =>
        val ifTrue  = Range(n - b + 1, n - a + 1).intersect(Range(scala.Long.MinValue, cmp))
        val ifFalse = range.intersect(Range(cmp, scala.Long.MaxValue))
        Iterator(ifTrue, ifFalse).flatten.toList

      case s"acc = ${Long(n)} - acc if acc > ${Long(cmp)}" =>
        val ifTrue  = Range(n - b + 1, n - a + 1).intersect(Range(cmp + 1, scala.Long.MaxValue))
        val ifFalse = range.intersect(Range(scala.Long.MinValue, cmp + 1))
        Iterator(ifTrue, ifFalse).flatten.toList

      case s"acc = acc + ${Long(n)}" => List(Range(a - n, b - n))

      case s"acc = ${Long(n)} - acc" => List(Range(n - b + 1, n - a + 1))
  end reverse

  def combine(ranges: List[Range]): List[Range] =
    @tailrec def recurse(open: List[Range], acc: List[Range]): List[Range] =
      open match
        case Nil         => acc.reverse
        case last :: Nil => recurse(Nil, last :: acc)
        case head :: next :: tail if next.a <= head.b =>
          val uni = Range(head.a, math.max(head.b, next.b))
          recurse(uni :: tail, acc)
        case head :: tail =>
          recurse(tail, head :: acc)

    recurse(ranges.sortBy(_.a), Nil)

  // PART 2:
  // Oops! Actually the program takes a location ID as input
  // and outputs the item number at that location.
  // Find all possible inputs that would output item 2026.
  lazy val part2 =
    val initial = List(Range(2026L, 2027L))
    val locationIds = input.reverse.foldLeft(initial):
      case (ranges, ins) =>
        val next = ranges.flatMap(r => reverse(r, ins))
        combine(next)

    locationIds.map(_.size).sum

  final def main(args: Array[String]): Unit =
    input // eval input before timing starts
    solveP1(() => part1)
    solveP2(() => part2)
