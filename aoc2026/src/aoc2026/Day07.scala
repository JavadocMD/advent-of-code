package aoc2026

import scala.annotation.tailrec
import aoc.Day
import aoc2026.Util.Vector2
import scala.compiletime.ops.double

object Day07 extends Day:

  sealed trait Instruction
  case class At(name: String, pos: Vector2)                     extends Instruction
  case class From(name: String, relTo: String, offset: Vector2) extends Instruction
  case class Between(name: String, a: String, b: String)        extends Instruction

  lazy val input = loadInput()
    .map:
      case s"$name is at $x,$y"          => At(name, Vector2(x.toInt, y.toInt))
      case s"$name is $x,$y from $relTo" => From(name, relTo, Vector2(x.toInt, y.toInt))
      case s"$name is between $a and $b" => Between(name, a, b)
      case x                             => throw new Exception(s"Unmatched: $x")

  lazy val symbols =
    input.toSet
      .flatMap:
        case At(name, _)          => Set(name)
        case From(name, relTo, _) => Set(name, relTo)
        case Between(name, a, b)  => Set(name, a, b)
      .toList

  lazy val convertedRules = input.map:
    case At(name, pos) =>
      Map(
        name       -> Vector2(1, 1),
        RHS_SYMBOL -> pos,
      )
    case From(name, relTo, offset) =>
      Map(
        name       -> Vector2(1, 1),
        relTo      -> Vector2(-1, -1),
        RHS_SYMBOL -> offset,
      )
    case Between(name, a, b) =>
      Map(
        name       -> Vector2(2, 2),
        a          -> Vector2(-1, -1),
        b          -> Vector2(-1, -1),
        RHS_SYMBOL -> Vector2.zero,
      )

  lazy val solver = MatrixSolverVector2(symbols, convertedRules)

  // PART 1:
  // Solve this set of linear equations masquerading as a graph-search puzzle
  // for the location of "SHOVEL".
  lazy val part1 = solver.get("SHOVEL")

  // PART 2:
  // Now do it for location "X", and if you still think you're doing graph search,
  // you're going to be up all night and go to bed sad.
  lazy val part2 = solver.get("X")

  final def main(args: Array[String]): Unit =
    input // eval input before timing starts
    solveP1(() => part1)
    solveP2(() => part2)

  // This was my original Part 1 solution, which worked,
  // even though it would have been better if it hadn't.
  //
  // def evaluate(ins: Instruction, insMap: Map[String, List[Instruction]]): Vector2 = ins match
  //   case At(_, pos) => pos
  //   case From(_, relTo, offset) =>
  //     val nextIns = insMap(relTo).head
  //     evaluate(nextIns, insMap) + offset
  //   case Between(_, a, b) =>
  //     val aPos = evaluate(insMap(a).head, insMap)
  //     val bPos = evaluate(insMap(b).head, insMap)
  //     (aPos + bPos) / 2

  // And what follows is my hacked together matrix solver based on Gaussian elimination.
  // https://en.wikipedia.org/wiki/Gaussian_elimination

  type Matrix = Array[Array[Double]]
  type Rule   = Map[String, Vector2]

  val EPSILON = 0.0000001

  val RHS_SYMBOL = "(RHS)"

  case class MatrixSolverVector2(symbols: List[String], rules: List[Rule]):
    val symbolMap = symbols.view.appended(RHS_SYMBOL).zipWithIndex.toMap
    val rows      = rules.size
    val cols      = symbolMap.size

    private def solveAxis(axis: Vector2 => Int): Matrix =
      val m = Array.fill(rows, cols)(0.0)
      for
        (r, i)       <- rules.zipWithIndex
        (key, value) <- r
      do m(i)(symbolMap(key)) = axis(value)
      reducedRowEchelonForm(m)
      m

    val xMatrix = solveAxis(_.x)
    val yMatrix = solveAxis(_.y)

    private def rrefGet(matrix: Matrix, symbol: String): Double =
      val j = symbolMap(symbol)
      val i = matrix.indexWhere(_(j) == 1.0)
      matrix(i)(symbolMap(RHS_SYMBOL))

    def get(symbol: String): Vector2 =
      val x = rrefGet(xMatrix, symbol).round.toInt
      val y = rrefGet(yMatrix, symbol).round.toInt
      Vector2(x, y)

  end MatrixSolverVector2

  def rowEchelonForm(matrix: Matrix): Unit =
    // matrix is augmented
    val (m, n) = (matrix.size, matrix(0).size)
    var h      = 0 // row iterator
    var k      = 0 // column iterator

    while h < m && k < n - 1 do
      // Find pivot in the k column
      val iMax = (h until m).iterator.maxBy(i => math.abs(matrix(i)(k)))
      if math.abs(matrix(iMax)(k)) < EPSILON then
        // There's only zeroes in this column, continue.
        k += 1
      else
        // swap rows h and iMax
        val tmp = matrix(h)
        matrix(h) = matrix(iMax)
        matrix(iMax) = tmp
        // for rows below the pivot...
        for i <- (h + 1) until m do
          val f = matrix(i)(k) / matrix(h)(k)
          matrix(i)(k) = 0
          for j <- (k + 1) until n do matrix(i)(j) = matrix(i)(j) - matrix(h)(j) * f
        h += 1
        k += 1
  end rowEchelonForm

  def reducedRowEchelonForm(matrix: Matrix): Unit =
    // matrix is augmented
    rowEchelonForm(matrix)
    val (m, n) = (matrix.size, matrix(0).size)
    // h: row iterator
    // k: column iterator
    // Start at the bottom row
    for h <- (m - 1) to 0 by -1 do
      // Find the pivot (left-most non-zero value) or skip if none
      // NOTE: doesn't handle the case where RHS is not zero but the rest of the row is,
      // which would indicate no solution exists.
      val k = (0 until (n - 1)).indexWhere(k => math.abs(matrix(h)(k)) >= EPSILON)
      if k > -1 then
        // Divide whole row by the pivot
        val f = matrix(h)(k)
        for j <- 0 until n do matrix(h)(j) /= f
        // Walk up the rows subtracting a multiple of this row
        // to zero-out the column value
        val rhs = matrix(h)(n - 1)
        for i <- (h - 1) to 0 by -1 do
          val f = matrix(i)(k)
          if math.abs(f) >= EPSILON then
            for j <- 0 until n do matrix(i)(j) -= f * matrix(h)(j)
            matrix(i)(k) = 0.0
  end reducedRowEchelonForm
