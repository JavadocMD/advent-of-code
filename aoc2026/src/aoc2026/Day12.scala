package aoc2026

import scala.annotation.tailrec
import aoc.Day
import aoc2026.Util.Vector2L
import scala.compiletime.ops.double

object Day12 extends Day:

  case class Grid(cells: Map[Vector2L, Char], size: Long):
    lazy val edges = List.from(
      cells.keys.filter(_.x == 0)
        ++ cells.keys.filter(_.x + 1 == size)
        ++ cells.keys.filter(_.y == 0)
        ++ cells.keys.filter(_.y + 1 == size)
    )

    def flood(src: Vector2L): Map[Vector2L, Long] =
      @tailrec def recurse(open: Set[Vector2L], dist: Map[Vector2L, Long]): Map[Vector2L, Long] =
        if open.isEmpty then dist
        else
          val curr     = open.head
          val currDist = dist(curr)
          val nextDist = currDist + 1
          val next = curr.neighbors4.filter: p =>
            cells.contains(p) && nextDist < dist.getOrElse(p, Long.MaxValue)
          recurse(open - curr ++ next, dist ++ next.map(p => p -> nextDist))
      recurse(Set(src), Map(src -> 0))

  object Grid:
    def parse(lines: List[String]): Grid =
      val cells = Map.from(
        for
          (row, j)  <- lines.zipWithIndex
          (cell, i) <- row.toList.zipWithIndex
          if cell != '#'
        yield Vector2L(i, j) -> cell
      )
      val size = math.max(
        cells.keys.maxBy(_.x).x + 1,
        y = cells.keys.maxBy(_.y).y + 1,
      )
      Grid(cells, size)

    def toString(grid: Grid): String =
      if grid.size > Int.MaxValue then throw Exception(s"grid is too big! (size: ${grid.size})")
      val g =
        for j <- 0 until grid.size.toInt
        yield for i <- 0 until grid.size.toInt
        yield grid.cells.getOrElse(Vector2L(i, j), '#')
      g.map(_.mkString).mkString("\n")

  case class Room(name: Char, recursive: Grid, mundane: Grid):
    def size = recursive.size

  lazy val input = loadInput()

  lazy val rooms: Map[Char, Room] =
    Map.from(
      chunkify(input)
        .grouped(3)
        .map:
          case List(s"Room \"$name\":" :: Nil, rec, mun) =>
            Room(name(0), Grid.parse(rec), Grid.parse(mun))
          case _ => throw Exception("Unmatched.")
        .map(r => r.name -> r)
    )

  def recursive(room: Room): Grid =
    val cells = Map.from(
      for
        (recPos, cell) <- room.recursive.cells
        offset = recPos * room.size
        (munPos, tile) <- rooms(cell).mundane.cells
      yield (munPos + offset) -> tile
    )
    val size = room.size * room.size
    Grid(cells, size)

  case class Path(a: Vector2L, b: Vector2L, distance: Long)

  def mundanePaths(room: Room): List[Path] =
    room.mundane.edges.init.zipWithIndex.flatMap: (src, i) =>
      val destinations = room.mundane.edges.drop(i + 1)
      val distances    = room.mundane.flood(src)
      destinations.flatMap: dst =>
        val dist = distances.getOrElse(dst, -1L)
        if dist > -1 then List(Path(src, dst, dist), Path(dst, src, dist)) else Nil

  def recursivePaths(room: Room, level: Int, roomPaths: Map[Char, List[Path]]): List[Path] =
    val offsetSize = math.pow(room.size, level).toLong
    val parentSize = offsetSize * room.size

    if room.size > Int.MaxValue then throw Exception(s"Room size is too big! (size: ${room.size})")
    val segments =
      (
        for
          j <- (0 until room.size.toInt).iterator
          i <- 0 until room.size.toInt
          pos      = Vector2L(i, j)
          roomName = room.recursive.cells(pos)
          offset   = Vector2L(offsetSize, offsetSize) * pos
          Path(a, b, distance) <- roomPaths(roomName)
        yield Path(a + offset, b + offset, distance)
      ).toSeq.groupMapReduce(_.a)(x => List(x))(_ ::: _)

    def onEdge(pos: Vector2L): Boolean =
      pos.x == 0 || pos.x + 1 == parentSize || pos.y == 0 || pos.y + 1 == parentSize
    val edges = segments.keysIterator.filter(onEdge).toSet

    @tailrec def dfs(open: List[List[Path]], acc: List[List[Path]]): List[Path] =
      open match
        case Nil =>
          acc.map: paths =>
            val distance = paths.view.map(_.distance).sum + (paths.size - 1)
            Path(paths.last.a, paths.head.b, distance)
        case curr :: tail =>
          val next =
            for
              n   <- curr.head.b.neighbors4
              seg <- segments.getOrElse(n, Nil)
              if !curr.contains(seg)
            yield seg :: curr
          val (nextAcc, nextOpen) = next.partition(p => edges.contains(p.head.b))
          dfs(nextOpen ::: tail, nextAcc ::: acc)

    @tailrec def connect(srcs: Set[Vector2L], acc: List[Path]): List[Path] =
      if srcs.isEmpty then acc
      else
        val curr           = srcs.head
        val starts         = segments.getOrElse(curr, Nil).map(List(_))
        val (dfsAcc, open) = starts.partition(p => edges.contains(p.head.b))
        val segs           = dfs(open, dfsAcc)
        connect(srcs - curr, segs ::: acc)

    connect(edges, Nil)

  // PART 1:
  // Do path finding on a recursively nested space!
  // Get from the left side to the right side in as few steps as possible.
  lazy val part1 =
    val paths0 = rooms.mapValues(mundanePaths).toMap

    val paths9 = (1 to 9).foldLeft(paths0): (childPaths, level) =>
      childPaths.map: (roomName, paths) =>
        roomName -> recursivePaths(rooms(roomName), level, childPaths)

    val size = math.pow(rooms('T').size, 9 + 1)
    paths9('T')
      .filter(p => p.a.x == 0 && p.b.x + 1 == size)
      .minBy(_.distance)
      .distance

  lazy val part2 = "MERRY CHRISTMAS"

  final def main(args: Array[String]): Unit =
    input // eval input before timing starts
    solveP1(() => part1)
    solveP2(() => part2)
