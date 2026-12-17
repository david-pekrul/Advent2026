package day9

import helpers.{Coord, Helpers, Vector}

import scala.annotation.tailrec

object Day9 {
  def main(args: Array[String]): Unit = {
    val startTime = System.nanoTime()
    //    val rawLines = Helpers.readFile("src/day9/test2.txt")
    val rawLines = Helpers.readFile("src/day9/day9.txt")

    val data = parse(rawLines)
    val placed = solve1(data)
    val part1 = printCost(placed)
    println(s"Part 1:  $part1")

    val allPlaced = solve2(placed)
    val part2 = printCost(allPlaced)
    println(s"Part 2: $part2")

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

  case class Segment(coords: Seq[Coord]) {
    def start = coords.head

    def end = coords.last

    def tryMerge(other: Segment): Option[Segment] = {
      if (other.start == this.end) {
        Some(Segment(this.coords ++ other.coords.tail))
      } else if (this.start == other.end) {
        Some(Segment(other.coords ++ this.coords.tail))
      } else {
        None
      }
    }
  }

  def solve1(data: Map[Coord, Wire]): Map[Coord, Wire] = {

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

    allPlaced
  }


  def solve2(data: Map[Coord, Wire]): Map[Coord, Wire] = {

    @tailrec
    def _run(allStates: Seq[(Seq[Coord], Map[Coord, Wire])]): Map[Coord, Wire] = {

      println(allStates.size)
      val allUpdatedStates = allStates.flatMap(currentState => {

        val (currentChain, currentAssignments) = currentState
        val currentCoord = currentChain.last
        val currentWire = currentAssignments(currentCoord)

        val outsToTargets = currentWire.outs
          .map(outV => (outV, outV.apply(currentCoord)))
          .filter(outVC => currentAssignments.contains(outVC._2))
          .map(outVC => outVC :* currentAssignments(outVC._2))

        val forwardOutCoordWires = outsToTargets.filter(ocw => !currentChain.contains(ocw._2))

        val updatesToApply = forwardOutCoordWires.flatMap(nextOCW => {
          //out vector, coord, wire
          if (nextOCW._3.isConnector) {
            //pointing to a connector
            //does it connect?
            val result = if (nextOCW._3.outs.exists(nextsOut => nextsOut.apply(nextOCW._2) == currentCoord)) {
              //this wire is not in the current chain, and it has a valid connection in from the current wire
              Seq((nextOCW._2, nextOCW._3))
            } else {
              Seq() //this existing wire points to a non-valid input for another wire.
            }
            result
          } else {
            //pointer to a dot; put this dot as every possible connector
            //any invalid options will be filtered out later
            //any final answers will be identified later
            val allWiresApplied = Wire.values.toSeq
              .filter(_.isConnector)
              .filter(_.outs.contains(nextOCW._1.reverse()))
              .map(newWire => {
                (nextOCW._2, newWire)
              })
            allWiresApplied
          }
        }).toSeq

        val updatedStates = updatesToApply
          .map(nextOCWToApply => {
            (currentChain :+ nextOCWToApply._1, currentAssignments.updated(nextOCWToApply._1, nextOCWToApply._2))
          })
          .filter { (chain, state) => {
            //determine if the last placed wire turns a neighboring dot into a 1-in situation
            val neighborDots = chain.last.neighbors().filter(state.contains).map(n => n -> state(n)).filter(_._2 == Wire.dot)
            val isGood = neighborDots.forall { case (c, w) => {
              c.neighbors()
                .count(dotNeighbor => {
                  val n2 = state.getOrElse(dotNeighbor, Wire.hash)
                  n2 == Wire.dot || n2.outs.map(_.apply(dotNeighbor)).contains(c)
                }) >= 2
            }}
            isGood
          }
          }

        updatedStates
      })

      if (allUpdatedStates.isEmpty) {
        ???
      }

      val solutionOpt = allUpdatedStates
        .filter(x => x._1.size == x._2.size)
        .filter { case (start +: _ :+ end, assignments) => {
          //does the last wire placed actually go into the first wire???
          val startingWire = assignments(start)
          assignments(end).outs.contains(end.vectorTo(start))
        }
        }
      if (solutionOpt.nonEmpty) {
        return solutionOpt.head._2
      }

      _run(allUpdatedStates)
    }

    val startingCoord = data.filter(_._2.isConnector).find(coordWire => {
      val neighbors = coordWire._1.neighbors().map(n => data.getOrElse(n, Wire.hash))
      neighbors.contains(Wire.dot) && neighbors.exists(_.isConnector)
    }).get._1

    val filteredData = data.filter(_._2 != Wire.hash)

    val answer = _run(Seq((Seq(startingCoord), filteredData)))
    answer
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

  def stringMap(data: Map[Coord, Wire]): String = {

    val (minX, maxX) = data.map(_._1.x).toSeq.sorted match {
      case head +: _ :+ end => (head, end)
    }
    val (minY, maxY) = data.map(_._1.y).toSeq.sorted match {
      case head +: _ :+ end => (head, end)
    }

    (minY to maxY).map(y => {
      (minX to maxX).map(x => {
        data.getOrElse((Coord(x, y)), Wire.hash).c
      }).mkString("")
    }).mkString("\r\n")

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
