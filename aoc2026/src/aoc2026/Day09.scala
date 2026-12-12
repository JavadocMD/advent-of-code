package aoc2026

import scala.annotation.tailrec
import aoc.Day
import aoc2026.Util.{Vector2, N, S, E, W, Dir4, Direction}

object Day09 extends Day:

  lazy val input = loadInput()

  type Grid = Map[Vector2, Char]

  lazy val initialGrid = Map.from(
    for
      (row, j)  <- input.zipWithIndex
      (cell, i) <- row.toList.zipWithIndex
    yield Vector2(i, j) -> cell
  )

  lazy val targetPathLength = initialGrid.valuesIterator.count(_ != '#')
  lazy val width            = input(0).size
  lazy val height           = input.size

  def pointsIterator: Iterator[Vector2] =
    for
      j <- (0 until height).iterator
      i <- 0 until width
    yield Vector2(i, j)

  // This trace connects in which directions?
  val traces: Map[Char, Set[Dir4]] = Map(
    'F' -> Set(E, S),
    '-' -> Set(E, W),
    'L' -> Set(E, N),
    '7' -> Set(S, W),
    '|' -> Set(S, N),
    'J' -> Set(W, N),
  )

  def gridToString(grid: Grid): String =
    val g =
      for j <- 0 until height
      yield for i <- 0 until width
      yield grid(Vector2(i, j)) match
        case '|' => '│'
        case '-' => '─'
        case 'F' => '┌'
        case '7' => '┐'
        case 'L' => '└'
        case 'J' => '┘'
        case '.' => '·'
        case '#' => '#'
    g.map(_.mkString).mkString("\n")

  def deduce(pos: Vector2, grid: Grid): List[Char] =
    // A candidate trace is valid at `pos` unless its neighbors would make it invalid.
    def isCompatible(candidate: Char): Boolean =
      // Look at all four neighbors...
      Direction.all4.forall: dir =>
        // Are we trying to connect in this direction?
        val connects = traces(candidate).contains(dir)
        grid.get(pos + dir) match
          case Some(other) if other == '.' =>
            // if no neighboring trace yet, we should consider it a valid possibility
            true
          case Some(other) if other == '#' =>
            // neighboring wall is invalid if we're trying to connect
            !connects
          case Some(other) =>
            // there's a trace there, make sure it connects back to us
            connects == traces(other).contains(dir.opposite)
          case None =>
            // map edge is also invalid if we're trying to connect that way
            !connects
    end isCompatible
    traces.keys.filter(isCompatible).toList
  end deduce

  def damagedNeighbors(pos: Vector2, grid: Grid): List[Vector2] =
    pos.neighbors4.filter: other =>
      grid.getOrElse(other, '?') == '.'

  def solveGrid(open: Set[Vector2], grid: Grid): Grid =
    if open.isEmpty then grid
    else
      val curr = open.head
      deduce(curr, grid) match
        case trace :: Nil =>
          // Update! Add damaged neighbors to open set.
          val ns = damagedNeighbors(curr, grid)
          solveGrid((open - curr) ++ ns, grid.updated(curr, trace))
        case _ =>
          // No update
          solveGrid(open - curr, grid)

  def printTime(grid: Grid): Long =
    pointsIterator
      .map: curr =>
        val mult = 1 + 1000 * curr.x + curr.y
        val base = grid(curr) match
          case '|' => 2L
          case '-' => 3L
          case 'F' => 5L
          case '7' => 7L
          case 'L' => 11L
          case 'J' => 13L
          case _   => 0L
        base * mult
      .sum

  lazy val part1Grid =
    val damagedPoints = pointsIterator.filter(initialGrid(_) == '.')
    damagedPoints.foldLeft(initialGrid):
      case (grid, curr) => solveGrid(Set(curr), grid)

  // PART 1:
  // We have a grid of paths (circuit board traces; elbows and straight lines only) with obstructions,
  // but some of the paths are missing!
  // Many cells have only one possible path;
  // fill all of those in, then compute a cost for the known paths.
  lazy val part1 =
    // println(gridToString(part1Grid))
    printTime(part1Grid)

  def invalid(grid: Grid, startAt: Vector2, pathLength: Int = targetPathLength): Boolean =
    // Is this grid invalid?
    // Walk the traces starting at the one we just added; if we create a loop it must contain
    // the target number of traces. If we can't create a loop yet, we can't prove it's invalid.
    // I'm sure there are smarter ways to do this, but it's fast enough.
    @tailrec def walk(curr: Vector2, dir: Dir4, visited: Int): Boolean =
      val next      = curr + dir
      val nextTrace = grid(next)
      if next == startAt then visited != pathLength // loop
      else if nextTrace == '.' then false           // no loop
      else
        val reverse = dir.opposite
        val nextDir = traces(nextTrace).find(_ != reverse).get
        walk(next, nextDir, visited + 1)

    val startDir = traces(grid(startAt)).head
    walk(startAt, startDir, 1)
  end invalid

  @tailrec def solveGrid2(damaged: List[Vector2], grids: List[Grid]): List[Grid] =
    damaged match
      case Nil => grids
      case head :: tail =>
        val nextGrids = for
          g <- grids
          t <- deduce(head, g)
          patched = g.updated(head, t)
          if !invalid(patched, head)
        yield
          // It saves a little bit of time (~500 ms; 20%) to use the part 1 solution
          // to recursively fill neighbors that would be forced into place by this decision.
          val ns = damagedNeighbors(head, patched).toSet
          solveGrid(ns, patched)
        solveGrid2(tail, nextGrids)
  end solveGrid2

  // PART 2:
  // Now ~~draw the rest of the owl~~ fill the rest of the circuit board,
  // and compute its cost.
  lazy val part2 =
    // Start from the partially solved grid from part 1.
    val damagedPoints = pointsIterator.filter(part1Grid(_) == '.').toList
    val part2Grid     = solveGrid2(damagedPoints, List(part1Grid)).head
    // println(gridToString(part2Grid))
    printTime(part2Grid)

  final def main(args: Array[String]): Unit =
    input // eval input before timing starts
    solveP1(() => part1)
    solveP2(() => part2)
