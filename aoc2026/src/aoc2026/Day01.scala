package aoc2026

import scala.annotation.tailrec
import aoc.Day

object Day01 extends Day:

  lazy val input = loadInput().map(_.toLong)

  lazy val frequencies = input.groupMapReduce(identity)(_ => 1)(_ + _)

  // Find the three MOST common IDs in the list.
  lazy val part1 = frequencies.toList
    .sortBy(-_._2)
    .take(3)
    .map(_._1)
    .product

  // Find the three LEAST common IDs in the list.
  lazy val part2 = frequencies.toList
    .sortBy(_._2)
    .take(3)
    .map(_._1)
    .product

  final def main(args: Array[String]): Unit =
    input // eval input before timing starts
    solveP1(() => part1)
    solveP2(() => part2)
