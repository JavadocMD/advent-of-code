package aoc2026

import scala.annotation.tailrec
import aoc.Day

object Day02 extends Day:

  lazy val input = loadInput().head.toList

  // The waypoints repeat in this order:
  val waypoints = "roygbv".toIndexedSeq

  def rotate[A](xs: IndexedSeq[A]): IndexedSeq[A] = xs.last +: xs.init

  // Matrix of distance from current position to the given instruction.
  val distances = {
    val d = rotate(1 to 6) // from r: 6,1,2,3,4,5; etc.
    IndexedSeq.iterate(d, 6)(rotate)
  }

  // PART 1:
  // How far does the robot travel starting from r and traveling
  // to the next color waypoint as instructed by the input?
  lazy val part1 =
    // fold state: (distance traveled, current position)
    input
      .foldLeft((0, 'r')):
        case ((dist, position), instruction) =>
          val i = waypoints.indexOf(position)
          val j = waypoints.indexOf(instruction)
          (dist + distances(i)(j), instruction)
      ._1

  // Given the current position, what's the priority order for the best next instruction?
  val bestInstructions = {
    val b = rotate(waypoints.reverse) // from r: r,v,b,g,y,o; etc.
    IndexedSeq.iterate(b, 6)(rotate)
  }

  // PART 2:
  // How far could you make the robot travel if you could rearrange
  // the instructions?
  lazy val part2 = {
    // How many instructions are there of each type?
    val available = input.groupMapReduce(identity)(_ => 1)(_ + _).withDefaultValue(0)

    // We know we'll consume every instruction once,
    // so foldLeft while discarding the iterated value works but is kinda lazy.

    // fold state: (distance traveled, current position, remaining instruction counts)
    input
      .foldLeft((0, 'r', available)):
        case ((dist, curr, rem), _) =>
          val i       = waypoints.indexOf(curr)
          val best    = bestInstructions(i).find(rem(_) > 0).get
          val j       = waypoints.indexOf(best)
          val nextRem = rem.updated(best, rem(best) - 1)
          (dist + distances(i)(j), best, nextRem)
      ._1
  }

  final def main(args: Array[String]): Unit =
    input // eval input before timing starts
    solveP1(() => part1)
    solveP2(() => part2)
