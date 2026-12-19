package day9

import helpers.{Coord, Helpers, Vector}

import scala.annotation.tailrec

object Day9 {
  def main(args: Array[String]): Unit = {
    val startTime = System.nanoTime()
    val rawLines = Helpers.readFile("src/day9/test2.txt")
    //    val rawLines = Helpers.readFile("src/day9/day9.txt")

    val data = parse(rawLines)
    val placed = solve1(data)
    val part1 = printCost(placed)
    println(s"Part 1:  $part1")

    val allPlaced = solve2c(placed)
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
            }
            }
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

  def solve2b(data: Map[Coord, Wire]): Map[Coord, Wire] = {

    @tailrec
    def _run(allStates: Seq[(Seq[Coord], Map[Coord, Wire])], count: Long = 1L): Map[Coord, Wire] = {


      val currentState = allStates.last
      if (count % 1000 == 0) {
        println(count + "\t\t" + allStates.size + "\t" + currentState._1.size)
      }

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
          }
          }
          isGood
        }
        }

      val solutionOpt = updatedStates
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

      _run(allStates.dropRight(1) ++ updatedStates, count + 1)
    }

    val startingCoord = data.filter(_._2.isConnector).find(coordWire => {
      val neighbors = coordWire._1.neighbors().map(n => data.getOrElse(n, Wire.hash))
      neighbors.contains(Wire.dot) && neighbors.exists(_.isConnector)
    }).get._1

    val filteredData = data.filter(_._2 != Wire.hash)

    val answer = _run(Seq((Seq(startingCoord), filteredData)))
    answer
  }

  def solve2c(data: Map[Coord, Wire]): Map[Coord, Wire] = {

    val allDotIslands = data.filter(_._2 == Wire.dot).foldLeft(Set[Set[Coord]]())((allIslands, nextCoordDot) => {
      val neighborDots = nextCoordDot._1.neighbors().filter(n => data.getOrElse(n, Wire.hash) == Wire.dot)
      val islandsToJoin = allIslands.filter(island => island.exists(neighborDots.contains))

      val merged = (if (islandsToJoin.isEmpty) {
        Set(nextCoordDot._1)
      } else {
        islandsToJoin.flatten + nextCoordDot._1
      })

      allIslands.removedAll(islandsToJoin) + merged
    })

    val idxToIsland = allDotIslands.zipWithIndex.map(kv => kv._2 -> kv._1).toMap

    val idxToIslandSolutions = idxToIsland.map { case (islandIndex, dotIsland) => {

      val wiresConnectingToIsland = dotIsland
        .flatMap(_.neighbors()).map(n => n -> data.getOrElse(n, Wire.hash))
        .filter(_._2.isConnector) //all neighbors, pointing in or not
        .filter(nw => nw._2.outs.map(v => v.apply(nw._1)).exists(dotIsland.contains))
        .toMap

      val miniProblem = wiresConnectingToIsland ++ dotIsland.map(d => d -> Wire.dot).toMap
      val islandSolutions = _solveIsland(Set(miniProblem)).toSeq
      islandIndex -> islandSolutions
    }
    }

    ???
  }

  /*
       * For an island of dots and interacting edge wires, find all the possible arrangements that
       * no dots and have valid connections.
       */
  @tailrec
  def _solveIsland(allStates: Set[Map[Coord, Wire]]): Set[Map[Coord, Wire]] = {

    if (allStates.forall(state => !state.exists(_._2 == Wire.dot))) {
      return allStates
    }

    val nextStates = allStates.flatMap(currentState => {

      val nextDot = currentState.filter(x => x._2.isConnector)
        .flatMap(currentWire => currentWire._2.outs.map(v => (v.apply(currentWire._1), v.reverse(), currentState.getOrElse(v.apply(currentWire._1), Wire.hash))).toSeq)
        .find(x => x._3 == Wire.dot).get


      val (dotCoord, requiredOutVector, dotWire) = nextDot
      val possibleOptions = Wire.values.filter(w => w.outs.contains(requiredOutVector))
        .map(w => (dotCoord, w)).toSeq

      val updatesApplied = possibleOptions.map(next => {
        val update = currentState.updated(next._1, next._2)
        if (isValid(next._1, update)) {
          update
        } else {
          Map[Coord, Wire]()
        }
      }).filter(_.nonEmpty)

      updatesApplied
    })

    _solveIsland(nextStates)
  }

  def isValid(coord: Coord, state: Map[Coord, Wire]): Boolean = {

    val wireAtCoord = state(coord)
    val wireOutTargets = wireAtCoord.outs.map(v => v -> v.apply(coord))
    val allNeighbors = coord.neighbors().map(n => n -> state.getOrElse(n, Wire.hash))

    val neighborToResult = allNeighbors.map {
      case neighbor@(_, Wire.dot) => {
        neighbor -> true
      }
      case neighbor@(nv, Wire.hash) => {
        val pointsToHash = wireOutTargets.exists(_._2 == nv) //the provided coord assignment points to a dead end hash
        neighbor -> !pointsToHash
      }
      case neighbor@(nv, w: Wire) => {
        val coordPointsAtNeighbor = wireOutTargets.exists(_._2 == nv)
        val neighborPointsBack = w.outs.map(_.apply(nv)).contains(coord) //neighbor wire points back
        neighbor -> (coordPointsAtNeighbor == neighborPointsBack) //both point to each other or both don't point to each other
      }
    }
    val outConnectionsAreValid = neighborToResult.forall(_._2)
    if(!outConnectionsAreValid) {
      return false
    }
    //need to check if the current placement created an internal loop.
    //if there is a loop in this state, then it cannot be a part of the larger solution

    @tailrec
    def _containsLoop(at: Coord, out: Vector): Boolean = {
      val nextCoord = out.apply(at)
      if(nextCoord == coord) {
        return true //LOOP!
      }
      val nextOut = state.get(nextCoord) match {
        case None => return false //hit the edge of the island
        case Some(nextWire) => {
          nextWire match {
            case Wire.hash | Wire.dot => return false //hit a non-loop point
            case nextWire: Wire => {
              nextWire.outs.filter(_ != out.reverse()).head
            }
          }
        }
      }
      _containsLoop(nextCoord,nextOut)
    }

    //if it has a loop, it doesn't matter which way we go;
    //if one way hits a hash or dot, then it doesn't loop back
    val containsLoop = _containsLoop(coord, wireAtCoord.outs.head)

    !containsLoop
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

  def stringMap(data: Seq[Map[Coord, Wire]]): String = {
    data.map(stringMap).mkString("\r\n------------\r\n")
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
