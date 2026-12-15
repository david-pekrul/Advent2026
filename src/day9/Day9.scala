package day9

import helpers.{Coord, Helpers, Vector}

import scala.annotation.tailrec

object Day9 {
  def main(args: Array[String]): Unit = {
    val startTime = System.nanoTime()
    //    val rawLines = Helpers.readFile("src/day9/test2.txt")
    val rawLines = Helpers.readFile("src/day9/day9.txt")

    val data = parse(rawLines)
    val part1 = solve1(data)
    println(s"Part 1:  $part1")

    //    val part2 = solve2(data)
    //    println(s"Part 2: $part2")

    val endTime = System.nanoTime() - startTime
    println(s"Time: ${endTime / 1000.0 / 1000.0}ms")
  }

  enum Wire(val c: Char, val outs: Set[Vector], val isConnector: Boolean = true, val printCost: Long):
    case F extends Wire('F', Set(Vector.DOWN, Vector.RIGHT), printCost = 5L)
    case | extends Wire('|', Set(Vector.UP, Vector.DOWN), printCost = 2L)
    case - extends Wire('-', Set(Vector.LEFT, Vector.RIGHT), printCost = 3L)
    case J extends Wire('J', Set(Vector.LEFT, Vector.UP), printCost = 13L)
    case _7 extends Wire('7', Set(Vector.LEFT, Vector.DOWN), printCost = 7L)
    case L extends Wire('L', Set(Vector.UP, Vector.RIGHT), printCost = 11L)
    case dot extends Wire('.', Set(), isConnector = false, printCost = 0)
    case hash extends Wire('#', Set(), isConnector = false, printCost = 0)


  object WireUtil extends Enumeration {
    val lookup = Wire.values.map(w => w.c -> w).toMap

    def parse(c: Char): Wire = {
      lookup(c)
    }
  }

  def solve1(data: Map[Coord, Wire]): Long = {

    @tailrec
    def _infer(currentMap: Map[Coord, Wire]): Map[Coord, Wire] = {
      val currentDots = currentMap.filter(_._2 == Wire.dot)

      val mapWithPossibleUpdates = currentDots.foldLeft(currentMap)((updatedMap, currentDot) => {

        //non-dead-end neighbors and the vector for how to get there from currentDot
        val vectorToNeighborWire = Vector.ALL_4_DIRECTIONS.map(v => v -> v.apply(currentDot._1))
          .map(vToNeighbor => {
            vToNeighbor._1 -> updatedMap.getOrElse(vToNeighbor._2, Wire.hash)
          })
          //          .filter(_._2 != Wire.hash) //blunt
          .filter(vToNeighbor => {
            val check = vToNeighbor._2.outs.contains(vToNeighbor._1.reverse())
            check || (vToNeighbor._2 == Wire.dot)
          }) //we need to check of the reversed vector is a valid out of the neighbor if the neighbor is a connector wire.

        val possibleOutVectors = vectorToNeighborWire.map(_._1).toSet


        val possibleOptions = Wire.values.toSeq.filter(_.isConnector).filter(possibleWire => {
          possibleWire.outs.forall(pout => possibleOutVectors.contains(pout))
        })


        val nextMap = if (possibleOptions.isEmpty) {
          updatedMap
        } else if (possibleOptions.size == 1) {
          updatedMap.updated(currentDot._1, possibleOptions.head)
        } else {
          val mustIncludes = vectorToNeighborWire.filter(_._2.isConnector) //these neighbors point into this dot
          val possibleOptions2 = Wire.values.toSeq.filter(_.isConnector).filter(possibleWire => {
            possibleWire.outs.forall(pout => mustIncludes.map(_._1).contains(pout))
          })
          if (possibleOptions2.size == 1) {
            updatedMap.updated(currentDot._1, possibleOptions2.head)
          } else {
            updatedMap
          }
        }


        nextMap
      })

      if (mapWithPossibleUpdates == currentMap) {
        return currentMap
      }
//      printMap(mapWithPossibleUpdates)
      _infer(mapWithPossibleUpdates)
    }

    val allPlaced = _infer(data)

    printCost(allPlaced)
  }

  def solve2(data: Map[Coord, Wire]): Long = {

    ???
  }

  def parse(rawLines: Seq[String]): Map[Coord, Wire] = {
    rawLines.zipWithIndex.flatMap { case (line, y) => {
      line.toCharArray.zipWithIndex.map { case (char, x) => {
        (Coord(x, y) -> WireUtil.parse(char))
      }
      }
    }
    }.toMap
  }

  def printMap(data: Map[Coord, Wire]): Unit = {


    val (minX, maxX) = data.map(_._1.x).toSeq.sorted match {
      case head +: _ :+ end => (head, end)
    }
    val (minY, maxY) = data.map(_._1.y).toSeq.sorted match {
      case head +: _ :+ end => (head, end)
    }

    (minY to maxY).foreach(y => {
      (minX to maxX).foreach(x => {
        print(data(Coord(x, y)).c)
      })
      println()
    })
    println("------------------------------")
  }

  def printCost(data: Map[Coord, Wire]): Long = {
    /*
    | takes 2 microseconds to print.
    - takes 3 microseconds to print.
    F takes 5 microseconds to print.
    7 takes 7 microseconds to print.
    L takes 11 microseconds to print.
    J takes 13 microseconds to print.

    position factor = (1 + y + 1000x)
     */
    data.map { case (c, w) => {
      (1 + c.y + 1000L * c.x) * w.printCost
    }
    }.sum
  }
}
