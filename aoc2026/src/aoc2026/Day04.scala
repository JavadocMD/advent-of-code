package aoc2026

import scala.annotation.tailrec
import aoc.Day

object Day04 extends Day:

  lazy val input = loadInput().map(_.toList)

  /** Does the `pattern` barcode match the `test` segment?
    * @return
    *   The least-specific pattern that matches both segments, or None if there is no match.
    */
  def matches(pattern: List[Char], test: List[Char]): Option[List[Char]] =
    // e.g.: "?r" matches "o?", but only if the pattern going forward is "or".
    // On the other hand, "?r" matches "??" and remains "?r".
    //
    // `test` might be shorter than `pattern`, in which case we can right-pad it with '?',
    // because the problem states trailing colors get automatically chopped off.
    // In practice we don't have to worry about `pattern` being shorter than `test`.
    @tailrec
    def recurse(pairs: List[(Char, Char)], acc: List[Char] = Nil): Option[List[Char]] =
      pairs match
        case Nil                      => Some(acc.reverse)
        case (a, b) :: tail if a == b => recurse(tail, a :: acc)
        case ('?', b) :: tail         => recurse(tail, b :: acc)
        case (a, '?') :: tail         => recurse(tail, a :: acc)
        case _                        => None

    recurse(pairs = pattern.zipAll(test, '?', '?'))

  /** Does this barcode have a solution of the given length? */
  def hasASolution(barcode: List[Char], length: Int): Boolean =
    // chop the barcode into segments of length n and check
    // if there exists a pattern that can match all segments
    @tailrec
    def recurse(pattern: List[Char], remaining: List[List[Char]]): Boolean =
      remaining match
        case Nil => true
        case head :: tail =>
          matches(pattern, head) match
            case Some(nextPattern) => recurse(nextPattern, tail)
            case None              => false

    val chunks = barcode.grouped(length).toList
    recurse(chunks.head, chunks.tail)

  // PART 1:
  // Find the length of the shortest repeating pattern that matches each barcode.
  // Question marks can match any color.
  lazy val part1 =
    val instructions = for
      barcode <- input.iterator
      length  <- (1 to barcode.length).find(n => hasASolution(barcode, n))
    yield length
    instructions.sum

  // PART 2:
  // Oops, it's actually one long barcode!
  lazy val part2 =
    val barcode = input.flatten
    (1 to barcode.length).find(n => hasASolution(barcode, n)).get

  final def main(args: Array[String]): Unit =
    input // eval input before timing starts
    solveP1(() => part1)
    solveP2(() => part2)
