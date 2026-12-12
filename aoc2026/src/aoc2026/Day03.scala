package aoc2026

import scala.annotation.tailrec
import aoc.Day
import aoc2026.Util.Vector2

object Day03 extends Day:

  lazy val input = loadInput()

  lazy val trees = Set.from(
    for
      (row, j)  <- input.zipWithIndex
      (cell, i) <- row.toList.zipWithIndex
      if cell == '#'
    yield Vector2(i, j)
  )

  lazy val width  = input(0).size
  lazy val height = input.size

  def isTreeSquare(origin: Vector2, size: Int, rotation: Int): Boolean =
    // True if there is a square whose top-left corner is at `origin`,
    // of the given `size` and with the given `rotation`.
    // This function assumes origin is a tree.

    // How does rotation work?
    // I'm treating the length of a side as manhattan distance.
    // For example, in a square of size 6 with 0 rotation, we can travel from
    // the top left corner to the top right corner using offset `Vector2(6,0)`.
    // With rotation of 1, you shift the x offset towards y by 1,
    // so now the top right corner is at offset `Vector2(5,1)`.
    // We should consider all rotations up to `size - 1`
    // (in this case 5, where the offset is `Vector2(1,5)`)
    // because a rotation of 6 would yield an axis-aligned square,
    // but that square's top left would not be the origin anymore.
    val offset   = Vector2(size - rotation, rotation)
    val offset90 = offset.rotateCW
    trees.contains(origin + offset)
    && trees.contains(origin + offset90)
    && trees.contains(origin + offset + offset90)

  // Count the number of unique grid-aligned tree squares in our map.
  // Strategy here is brute-force counting:
  //   assume every tree could be the top-left corner of any number of squares
  //   iterate over all realistically possible sizes (0 < size < width)
  //   check if the other three corners at that size are trees
  // It's important that we only search from top-left corners, as this is how
  // we avoid counting the same square multiple times.
  // We could optimize a bit by using an upper size bound tighter than width,
  // but it's already pretty fast (~80ms).
  lazy val part1 =
    val squaresFromTopLeft = for
      row <- (0 until height).iterator
      col <- 0 until width
      origin = Vector2(row, col)
      if trees.contains(origin)
      size <- 1 until width
    yield if isTreeSquare(origin, size, rotation = 0) then 1 else 0
    squaresFromTopLeft.sum

  // Count the number of unique grid-aligned AND rotated tree squares in our map.
  // Again we're brute-force counting, which turns out to be fast enough (~600 ms).
  // Now we iterate over all possible sizes (0 < size < width)
  // and all possible rotations (0 < rotation < size).
  // As noted above, if rotation were equal to size, we would be back at an
  // axis-aligned square but we would be violating our "top-left corners only" condition.
  lazy val part2 =
    val squaresFromTopLeft = for
      row <- (0 until height).iterator
      col <- 0 until width
      origin = Vector2(row, col)
      if trees.contains(origin)
      size     <- 1 until width
      rotation <- 0 until size
    yield if isTreeSquare(origin, size, rotation) then 1 else 0
    squaresFromTopLeft.sum

  final def main(args: Array[String]): Unit =
    input // eval input before timing starts
    solveP1(() => part1)
    solveP2(() => part2)
