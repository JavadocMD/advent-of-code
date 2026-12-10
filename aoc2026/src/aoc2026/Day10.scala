package aoc2026

import scala.annotation.tailrec
import scala.collection.parallel.CollectionConverters._
import aoc.Day
import aoc2026.Util.Vector2
import aoc2026.Util.Direction

object Day10 extends Day:

  lazy val input = loadInput()

  case class Maze(grid: Map[Vector2, Char], robots: Set[Vector2], shelters: Set[Vector2])

  lazy val mazes = chunkify(input).map: rows =>
    // grid will contain only walkable cells
    val grid = Map
      .from(
        for
          (row, j)  <- rows.zipWithIndex
          (cell, i) <- row.toList.zipWithIndex
          if cell != '#'
        yield Vector2(i, j) -> cell
      )

    val robots   = grid.filter((pos, cell) => cell == '@').keySet
    val shelters = grid.filter((pos, cell) => cell == 'S').keySet
    Maze(grid, robots, shelters)

  def solve(maze: Maze): List[Astar.Result[Vector2]] =
    val isWalkable = maze.grid.contains
    maze.robots.iterator
      .map: start =>
        Astar
          .search[Vector2](
            neighbors = s => s.neighbors4.filter(isWalkable).map(p => (p, 1L)),
            heuristic = s => 1,
            isGoal = s => maze.shelters.contains(s),
            starts = start :: Nil,
          )
          .get
      .toList

  lazy val solutions: List[List[Astar.Result[Vector2]]] = mazes.map(solve)

  // PART 1:
  // Get all of the robots to their shelters in as few moves as possible.
  // Conveniently, all of the robots are partitioned into their own little
  // space so we don't have to worry about collisions and can move the one at a time.
  lazy val part1 =
    solutions
      .map: group =>
        group.map(_.cost).sum
      .product

  // Find the shelter for each robot (by group).
  lazy val robotShelters: List[Map[Vector2, Vector2]] =
    solutions.map: group =>
      group
        .map: soln =>
          val robot   = soln.path.head
          val shelter = soln.path.last
          robot -> shelter
        .toMap

  type State = List[Vector2] // the position of the robots

  def solveBroadcast(maze: Maze, robotShelter: Map[Vector2, Vector2]): Astar.Result[State] =
    val (starts, goals) = robotShelter.toList.unzip

    def neighbors(state: State): Iterable[(State, Long)] =
      // For each direction:
      Direction.all4
        // Move all robots in that direction unless blocked.
        .map: dir =>
          val nextRobots = state.map: pos =>
            val nextPos = pos + dir.vector
            if maze.grid.contains(nextPos) then nextPos else pos
          (nextRobots, 1L)
        // Prune moves that don't move any robot.
        .filterNot(next => next._1 == state)

    def heuristic(state: State): Long =
      (state zip goals)
        .map: (robot, goal) =>
          robot.manhattan(goal)
        .max

    Astar
      .search[State](
        neighbors = neighbors,
        heuristic = heuristic,
        isGoal = s => s == goals,
        starts = starts :: Nil,
      )
      .get
  end solveBroadcast

  // PART 2:
  // Actually we can issue commands to all robots (in a group) at once!
  // Ordering a robot to move in a direction where it's blocked is fine,
  // it just stays where it was.
  lazy val part2 =
    (mazes zip robotShelters).par
      .map(solveBroadcast(_, _))
      .map(_.cost)
      .product

  final def main(args: Array[String]): Unit =
    input // eval input before timing starts
    solveP1(() => part1)
    solveP2(() => part2)
