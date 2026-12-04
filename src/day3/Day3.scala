package day3

import helpers.{Coord, Helpers, Vector}

import scala.annotation.tailrec

object Day3 {
  def main(args: Array[String]): Unit = {
    val start = System.nanoTime()
//    val rawLines = Helpers.readFile("src/day3/test.txt")
    val rawLines = Helpers.readFile("src/day3/day3.txt")
    val coords = parse(rawLines)

    val part1 = solve1(coords)
    println(s"Part 1: ${part1}")

    val part2 = solve2(coords)
    println(s"Part 2: ${part2}")

    val end = System.nanoTime() - start
    println(s"Time: ${end / 1000.0 / 1000.0}ms")

  }

  def solve1(coords: Set[Coord]): Long = {

    val maxX = coords.map(_.x).max
    val maxY = coords.map(_.y).max

    def countSquaresWithTopLeft(topLeft: Coord): Int = {
      val range = Math.min(maxX - topLeft.x, maxY - topLeft.y)
      Range.inclusive(1, range).foldLeft(0)((count, dist) => {
        if (
          coords.contains(Coord(topLeft.x + dist, topLeft.y + dist)) //bottom right
            && coords.contains(Coord(topLeft.x, topLeft.y + dist)) //bottom left
            && coords.contains(Coord(topLeft.x + dist, topLeft.y)) //top right
        ) {
          count + 1
        } else {
          count
        }
      })
    }
    coords.toSeq.map(countSquaresWithTopLeft).sum
  }

  def solve2(coords: Set[Coord]): Long = {

    val maxX = coords.map(_.x).max
    val maxY = coords.map(_.y).max

    val indexedCoords = coords.toIndexedSeq

    @tailrec
    def _pairUpAndCount(remainingCoords: Set[Coord], squareCount: Int = 0): Int = {
      if(remainingCoords.isEmpty) {
        return squareCount
      }

      val topLeft = remainingCoords.head
      val others = remainingCoords.tail

      val countForThisCoord = others
        .count(o => {
          val vector = Vector(o.x - topLeft.x, o.y - topLeft.y)
          val isSquare = {
            others.contains(rotateVectorRight90(vector).apply(o)) //bottom right
            && others.contains(rotateVectorRight90(vector).apply(topLeft)) //bottom left
          }

          isSquare
        })

      val updatedCount = squareCount + countForThisCoord
      _pairUpAndCount(remainingCoords.tail, updatedCount)
    }

    _pairUpAndCount(coords)
  }

  def parse(rawLines: Seq[String]): Set[Coord] = {
    rawLines.zipWithIndex.flatMap{case (line, y) => {
      line.toCharArray.zipWithIndex
        .filter(_._1.equals('#'))
        .map{ case (char,x) => {
        Coord(x,y)
      }}
    }}.toSet
  }

  def rotateVectorRight90(v: Vector): Vector = {
    Vector(-1 * v.deltaY, v.deltaX)
  }

}
