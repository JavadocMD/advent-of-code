package aoc2026

import scala.annotation.tailrec

object Util:
  extension [A](these: List[A])
    def foldLeftOption[B](z: B)(op: (B, A) => Option[B]): Option[B] =
      @tailrec
      def recurse(xs: List[A], acc: B): Option[B] = xs match
        case Nil => Some(acc)
        case head :: tail =>
          op(acc, head) match
            case Some(next) => recurse(tail, next)
            case None       => None

      recurse(these, z)

  case class Vector2(x: Int, y: Int) extends Ordered[Vector2]:
    def +(that: Vector2): Vector2     = Vector2(this.x + that.x, this.y + that.y)
    def +(that: Int): Vector2         = Vector2(this.x + that, this.y + that)
    def +(that: Direction): Vector2   = this + that.vector
    def -(that: Vector2): Vector2     = Vector2(this.x - that.x, this.y - that.y)
    def -(that: Int): Vector2         = Vector2(this.x - that, this.y - that)
    def *(that: Vector2): Vector2     = Vector2(this.x * that.x, this.y * that.y)
    def *(that: Int): Vector2         = Vector2(this.x * that, this.y * that)
    def /(that: Vector2): Vector2     = Vector2(this.x / that.x, this.y / that.y)
    def /(that: Int): Vector2         = Vector2(this.x / that, this.y / that)
    def neighbors4: List[Vector2]     = Direction.all4.map(this + _.vector)
    def neighbors8: List[Vector2]     = Direction.all8.map(this + _.vector)
    def manhattan(that: Vector2): Int = (that.x - this.x).abs + (that.y - this.y).abs
    def rotateCW: Vector2             = Vector2(-this.y, this.x)
    def rotateCCW: Vector2            = Vector2(this.y, -this.x)
    override def toString(): String   = s"$x,$y"

    def compare(that: Vector2): Int =
      val dx = this.x.compareTo(that.x)
      if dx != 0 then dx else this.y.compareTo(that.y)

  object Vector2:
    val zero = Vector2(0, 0)

    def s(x: String, y: String): Vector2 = Vector2(x.toInt, y.toInt)

  sealed trait Direction:
    val vector: Vector2
  sealed trait Dir4 extends Direction
  sealed trait Dir8 extends Direction
  case object E extends Direction, Dir4, Dir8:
    val vector = Vector2(1, 0)
  case object S extends Direction, Dir4, Dir8:
    val vector = Vector2(0, 1)
  case object W extends Direction, Dir4, Dir8:
    val vector = Vector2(-1, 0)
  case object N extends Direction, Dir4, Dir8:
    val vector = Vector2(0, -1)
  case object NE extends Direction, Dir8:
    val vector = Vector2(1, -1)
  case object SE extends Direction, Dir8:
    val vector = Vector2(1, 1)
  case object SW extends Direction, Dir8:
    val vector = Vector2(-1, 1)
  case object NW extends Direction, Dir8:
    val vector = Vector2(-1, -1)

  object Direction:
    val all4 = List[Dir4](E, S, W, N)
    val all8 = List[Dir8](E, SE, S, SW, W, NW, N, NE)

  extension (dir: Dir4)
    def opposite: Dir4 = dir match
      case E => W
      case S => N
      case W => E
      case N => S

  def memoize[A, B](fn: A => B): A => B =
    import scala.collection.{mutable as m}
    val memory = m.Map.empty[A, B]

    def memoized(a: A): B = memory.getOrElseUpdate(a, fn(a))
    memoized

  case class Vector2L(x: Long, y: Long) extends Ordered[Vector2L]:
    def +(that: Vector2L): Vector2L     = Vector2L(this.x + that.x, this.y + that.y)
    def +(that: Vector2): Vector2L      = Vector2L(this.x + that.x, this.y + that.y)
    def +(that: Long): Vector2L         = Vector2L(this.x + that, this.y + that)
    def +(that: Int): Vector2L          = Vector2L(this.x + that, this.y + that)
    def +(that: Direction): Vector2L    = this + that.vector
    def -(that: Vector2L): Vector2L     = Vector2L(this.x - that.x, this.y - that.y)
    def -(that: Long): Vector2L         = Vector2L(this.x - that, this.y - that)
    def *(that: Vector2L): Vector2L     = Vector2L(this.x * that.x, this.y * that.y)
    def *(that: Long): Vector2L         = Vector2L(this.x * that, this.y * that)
    def /(that: Vector2L): Vector2L     = Vector2L(this.x / that.x, this.y / that.y)
    def /(that: Long): Vector2L         = Vector2L(this.x / that, this.y / that)
    def neighbors4: List[Vector2L]      = Direction.all4.map(this + _.vector)
    def neighbors8: List[Vector2L]      = Direction.all8.map(this + _.vector)
    def manhattan(that: Vector2L): Long = (that.x - this.x).abs + (that.y - this.y).abs
    def rotateCW: Vector2L              = Vector2L(-this.y, this.x)
    def rotateCCW: Vector2L             = Vector2L(this.y, -this.x)
    override def toString(): String     = s"$x,$y"

    def compare(that: Vector2L): Int =
      val dx = this.x.compareTo(that.x)
      if dx != 0 then dx else this.y.compareTo(that.y)

  object Vector2L:
    val zero = Vector2L(0, 0)

    def s(x: String, y: String): Vector2L = Vector2L(x.toInt, y.toInt)
