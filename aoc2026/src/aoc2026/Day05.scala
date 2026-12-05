package aoc2026

import scala.annotation.tailrec
import aoc.Day

object Day05 extends Day:

  lazy val input = loadInput().head.split("\\s").toList.filter(_ != "").toSet

  def press(value: String, button: String): String = button match
    case "[bksp]" if value.size == 1 => "0"
    case "[bksp]"                    => value.init
    case "[oct]"                     => value.toLong.toOctalString
    case s"[*$n]"                    => (value.toLong * n.toLong).toString
    case s"[/$n]"                    => (value.toLong / n.toLong).toString
    case s"[$a->$b]"                 => value.replaceAllLiterally(a, b)
    case s"[$n]" if value == "0"     => n
    case s"[$n]"                     => value + n
    case x                           => throw new Exception(s"unmatched case: $x")

  def pressMultiple(buttons: List[String]): String = buttons.foldLeft("0")(press)

  // Sum up all of the unique numbers that can be reached by pressing
  // at most three fancy microwave buttons.
  lazy val part1 =
    val threes = for
      a <- input
      b <- input
      c <- input
    yield pressMultiple(a :: b :: c :: Nil).toLong
    val twos = for
      a <- input
      b <- input
    yield pressMultiple(a :: b :: Nil).toLong
    val ones = for a <- input yield pressMultiple(a :: Nil).toLong
    (threes ++ twos ++ ones).sum

  // Sum up every unique number that can be reached by pressing
  // ANY number of fancy microwave buttons! As a twist, the microwave
  // ignores any button that would cause it to display 5 digits.
  lazy val part2 =
    // It doesn't matter how we got to a number, so just keep track
    // of the numbers we've seen and we can stop pressing buttons if we
    // wind up at a value we've seen before.
    @tailrec
    def recurse(frontier: Set[String], seen: Set[String]): Set[String] =
      if frontier.isEmpty then seen
      else
        val curr = frontier.head
        if seen.contains(curr) then recurse(frontier - curr, seen)
        else
          val next = input.flatMap: button =>
            Some(press(curr, button)).filterNot(_.size > 4)
          recurse(frontier - curr ++ next, seen + curr)

    recurse(Set("0"), Set.empty).map(_.toLong).sum

  final def main(args: Array[String]): Unit =
    input // eval input before timing starts
    solveP1(() => part1)
    solveP2(() => part2)
