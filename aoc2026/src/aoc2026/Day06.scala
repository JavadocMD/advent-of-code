package aoc2026

import scala.annotation.tailrec
import aoc.Day
import aoc2026.Util.Vector2

object Day06 extends Day:

  lazy val input = loadInput().map:
    case s"$light-$connected" => (light, connected.split(",").toList)

  type Connections = Map[String, Set[String]]

  lazy val connections: Connections =
    val emptyMap = Map.empty[String, Set[String]].withDefaultValue(Set.empty)
    input.foldLeft(emptyMap):
      case (map, (lightA, connected)) =>
        connected.foldLeft(map):
          case (m, lightB) =>
            val connA = m(lightA)
            val connB = m(lightB)
            m.updated(lightA, connA + lightB).updated(lightB, connB + lightA)
  end connections

  type Grid = Map[Vector2, String]

  // Constructing the light grid is a little like assembling a puzzle.
  // We are told it's a perfect square grid, so we can take advantage of features like
  // corners are edges. We can fill in the grid row by row, starting from the top left corner.
  def constructGrid(connections: Connections): Grid =
    val size  = math.sqrt(connections.size).toInt
    val bound = size - 1 // x coordinate of the right edge; y coordinate of the bottom edge

    @tailrec
    def recurse(cells: List[Vector2], unmatched: Set[String], grid: Grid): Grid =
      cells match
        case Nil         => grid
        case pos :: tail =>
          // How many neighbors should we have? 2 for a corner, 3 for an edge, 4 for a center.
          val numNeighbors =
            4 - (if pos.x == 0 || pos.x == bound then 1 else 0) - (if pos.y == 0 || pos.y == bound then 1 else 0)
          // Which neighbors have we already placed on the grid?
          val knownNeighbors = pos.neighbors4.flatMap(grid.get)
          // Find an unmatched light where:
          // - it has the correct number of neighbors, and
          // - its adjacency set includes all known neighbors.
          val light = unmatched
            .find: x =>
              val conn = connections(x)
              conn.size == numNeighbors && knownNeighbors.forall(conn.contains)
            .get
          // Place that light and remove it from the unmatched set.
          recurse(tail, unmatched - light, grid.updated(pos, light))

    recurse(
      cells = (for j <- 0 until size; i <- 0 until size yield Vector2(i, j)).toList,
      unmatched = connections.keySet,
      grid = Map.empty,
    )
  end constructGrid

  lazy val grid = constructGrid(connections)
  lazy val size = math.sqrt(connections.size).toInt

  // PART 1:
  // After constructing the light grid, just report which light is at the center.
  lazy val part1 = grid(Vector2(size / 2, size / 2))

  def flip(grid: Grid, horizontal: Boolean, vertical: Boolean): Grid =
    val flipX = if horizontal then -1 else 1
    val flipY = if vertical then -1 else 1
    grid.map: (pos, light) =>
      (Vector2(flipX * pos.x, flipY * pos.y), light)

  def rotate(grid: Grid, times: Int): Grid =
    (0 until times).foldLeft(grid): (g, _) =>
      g.map((pos, light) => (pos.rotateCW, light))

  def positionOf(grid: Grid, light: String): Vector2 =
    grid.find(_._2 == light).get._1

  // PART 2:
  // Our grid was constructed with arbitrary coordinates.
  // The real grid might need to be rotated, flipped, or translated
  // to be oriented correctly. For this we are given the coordinates
  // of three lights.
  // We can iterate over all possible rotations and flips,
  // then translate to get one light in the right spot, and
  // then check if that results in the three lights being correct.
  // If so we've found the right orientation and we just need to report
  // the coordinates of light "2026".
  lazy val part2 =
    val variants = for
      rotations <- (0 until 4).iterator
      flipX     <- Seq(false, true)
      flipY     <- Seq(false, true)
    yield
      // Flip (horizontal and/or vertical) and Rotate (up to 3 times)
      val rotated = rotate(flip(grid, flipX, flipY), rotations)
      // Translate (so that light 1 is at the expected coordinates)
      val offset = Vector2(47, 30) - positionOf(rotated, "1")
      rotated.map((pos, light) => (pos + offset, light))

    // Check our three known coordiates.
    def isOriented(grid: Grid): Boolean =
      val light1 = positionOf(grid, "1") == Vector2(47, 30)
      val light2 = positionOf(grid, "2") == Vector2(29, 59)
      val light3 = positionOf(grid, "3") == Vector2(56, 35)
      light1 && light2 && light3

    val oriented = variants.find(isOriented).get
    positionOf(oriented, "2026")

  final def main(args: Array[String]): Unit =
    input // eval input before timing starts
    solveP1(() => part1)
    solveP2(() => part2)
