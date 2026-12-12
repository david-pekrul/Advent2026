package helpers

import helpers.Vector.*
import Vector.*

import scala.io.Source

object Helpers {
  def readFile(filePath: String) = {
    Source.fromFile(filePath).getLines().toSeq
  }

  def readFile(obj: Object) = {
    val day = obj.getClass.getPackageName.toLowerCase()
    Source.fromFile(s"src/$day/$day.txt").getLines().toSeq
  }

  def readTestFile(obj: Object) = {
    val day = obj.getClass.getPackageName.toLowerCase()
    Source.fromFile(s"src/$day/test.txt").getLines().toSeq
  }

  def getLetterIndex(input: Char) = {
    val intValue = input.asInstanceOf[Int]
    if (input.isLower) {
      intValue - 96
    } else {
      intValue - 38
    }
  }

  def infiniteStream[A](seed: Seq[A]): LazyList[A] = {
    val x = seed.to(LazyList)

    def xs: LazyList[A] = x #::: infiniteStream(seed)

    xs
  }

  def infiniteIndexedStream[A](seed: Seq[A]): LazyList[(A, Int)] = {
    val indexed = seed.zipWithIndex.to(LazyList)

    def xs: LazyList[(A, Int)] = indexed #::: infiniteIndexedStream(seed)

    xs
  }

  def gcf(a: Long, b: Long): Long = {
    if(b == 0){
      a
    } else {
      gcf(b,a%b)
    }
  }

  def gcf(a: BigInt, b: BigInt): BigInt = {
    if (b == 0) {
      a
    } else {
      gcf(b, a % b)
    }
  }

  def lcm(a: Long, b: Long): Long = {
    a * (b / gcf(a,b))
  }

  def lcm(input: Seq[Long]): Long = {
    if(input.isEmpty){
      ???
    }
    if(input.size == 1){
      input.head
    } else {
      input.tail.foldLeft(input.head)((acc,next) => {
        lcm(acc,next)
      })
    }
  }

  def lcm(a: BigInt, b: BigInt): BigInt = {
    a * (b / gcf(a, b))
  }

  def lcm(input: Seq[BigInt]): BigInt = {
    if (input.isEmpty) {
      ???
    }
    if (input.size == 1) {
      input.head
    } else {
      input.tail.foldLeft(input.head)((acc, next) => {
        lcm(acc, next)
      })
    }
  }
}

case class Coord(x: Long, y: Long) {
  def neighbors(): Set[Coord] = {
    ALL_4_DIRECTIONS.map(_.apply(this)).toSet
  }

  def eightNeighbors(): Set[Coord] = {
    ALL_8_DIRECTIONS.map(_.apply(this)).toSet
  }

  def vectorTo(other: Coord): Vector = {
    Vector(other.x - x, other.y - y)
  }
}

object Vector extends Enumeration {
  val UP: Vector = Vector(0, -1)
  val RIGHT: Vector = Vector(1, 0)
  val DOWN: Vector = Vector(0, 1)
  val LEFT: Vector = Vector(-1, 0)
  val UP_LEFT: Vector = Vector(-1, -1)
  val UP_RIGHT: Vector = Vector(1, -1)
  val DOWN_LEFT: Vector = Vector(-1, 1)
  val DOWN_RIGHT: Vector = Vector(1, 1)

  val ALL_4_DIRECTIONS: Seq[Vector] = Seq(UP, DOWN, LEFT, RIGHT)

  val ALL_8_DIRECTIONS: Seq[Vector] = Seq(
    UP, DOWN, LEFT, RIGHT, UP_LEFT, UP_RIGHT, DOWN_LEFT, DOWN_RIGHT
  )

  def charToVector(c: Char): Vector = {
    c match
    {
      case '^' => UP
      case '>' => RIGHT
      case 'v' => DOWN
      case '<' => LEFT
    }
  }
}

case class Vector(deltaX: Long, deltaY: Long) {
  def apply(coord: Coord): Coord = {
    Coord(coord.x + deltaX, coord.y + deltaY)
  }

  def scale(s: Long): Vector = {
    Vector(deltaX * s, deltaY * s)
  }

  def rotate(): Vector = {
    this match {
      case UP => RIGHT
      case RIGHT => DOWN
      case DOWN => LEFT
      case LEFT => UP
    }
  }

  def reverse(): Vector = {
    this match {
      case UP => DOWN
      case RIGHT => LEFT
      case DOWN => UP
      case LEFT => RIGHT
    }
  }

  lazy val toChar: Char = this match {
    case UP => '^'
    case RIGHT => '>'
    case DOWN => 'v'
    case LEFT => '<'
  }

 
}
