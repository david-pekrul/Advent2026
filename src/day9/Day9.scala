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

    val allPlaced = solve2e(placed)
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

    val allIslandSolutions = allDotIslands.map { case (dotIsland) => {

      val wiresConnectingToIsland = dotIsland
        .flatMap(_.neighbors()).map(n => n -> data.getOrElse(n, Wire.hash))
        .filter(_._2.isConnector) //all neighbors, pointing in or not
        .filter(nw => nw._2.outs.map(v => v.apply(nw._1)).exists(dotIsland.contains))
        .toMap

      val miniProblem = wiresConnectingToIsland ++ dotIsland.map(d => d -> Wire.dot).toMap
      val islandSolutions = _solveIsland(Set(miniProblem)).toSeq
      islandSolutions
    }
    }

    val allPossible = allIslandSolutions.toSeq.sortBy(x => x.size).foldLeft(Seq(data))((acc, nextIslandSolutions) => {
      acc.flatMap(prev => nextIslandSolutions.map(n => prev ++ n))
    })

    val foundSolution = allPossible.find(isLoop)
    foundSolution.get
  }

  def solve2d(data: Map[Coord, Wire]): Map[Coord, Wire] = {
    val nonHashData = data.filter(_._2 != Wire.hash)
    val startingPoint = nonHashData.filter(_._2.isConnector).head
    val loopSize = nonHashData.size

    def _findFarthestPoints(depth: Int, frontEdge: Set[Coord], distances: Map[Coord, Set[Int]]): Map[Coord, Set[Int]] = {
      if (depth == loopSize / 2) {
        return distances
      }

      val nextEdge = frontEdge.flatMap(current => {
        val currentOuts = nonHashData.get(current) match {
          case None => Set[Vector]()
          case Some(Wire.dot) => {
            Vector.ALL_4_DIRECTIONS.toSet
          }
          case Some(w) => {
            w.outs
          }
        }
        currentOuts
          .map(out => out.apply(current))
          .filter(nonHashData.contains)
        //filter(how to make sure it's still going forward, whatever that means?
      })

      val updatedDistances = nextEdge.foldLeft(distances)((acc, next) => {
        acc.updatedWith(next)(depthsOpt => Some(depthsOpt.getOrElse(Set()) + depth))
      })

      _findFarthestPoints(depth + 1, nextEdge, updatedDistances)
    }

    val depths = _findFarthestPoints(1, Set(startingPoint._1), Map(startingPoint._1 -> Set(0)))

    ???
  }

  def solve2e(data: Map[Coord, Wire]): Map[Coord, Wire] = {
    //start at a corner, and the corners must be visited in order.
    val (minX, maxX) = data.map(_._1.x).toSeq.sorted match {
      case head +: _ :+ end => (head, end)
    }
    val (minY, maxY) = data.map(_._1.y).toSeq.sorted match {
      case head +: _ :+ end => (head, end)
    }

    val nonHashData = data.filter(_._2 != Wire.hash)

    //assumes that a hash is not in the corner, which is true for my cases
    val topLeft = Coord(minX, minY)
    val topRight = Coord(maxX, minY)
    val bottomLeft = Coord(minX, maxY)
    val bottomRight = Coord(maxX, maxY)

    val inOrder = Seq(topLeft, topRight, bottomRight, bottomLeft, topLeft)

    @tailrec
    def _buildPaths(currentStates: Seq[(Seq[Coord], Map[Coord, Wire])]): Map[Coord, Wire] = {

      val updatedStates = currentStates.flatMap { case (currentPath, currentState) => {
        val currentCoord = currentPath.last
        val currentWire = currentState(currentCoord)

        val nextOpts = currentWire.outs.map(v => v -> v.apply(currentCoord))
          .filter(n => {
            //this point hasn't been visited
            //a wire must have pointed to it, so it must be on the board
            !currentPath.contains(n._2)
          }).headOption

        if (nextOpts.isEmpty) {
          Seq()
        } else {
          val (vTo, nextCoord) = nextOpts.head

          val nextWire = currentState(nextCoord)
          val nextOptions = if (nextWire.isConnector) {
            if (!nextWire.outs.contains(vTo.reverse())) {
              throw new IllegalStateException("the wire doesn't point back to it's previous!")
            }
            val updatedPath = currentPath :+ nextCoord
            Seq((updatedPath, currentState))
          } else if (nextWire == Wire.dot) {

            val validWireOptions = Wire.values
              .filter(w => w.outs.contains(vTo.reverse())) //make sure it connects to the wire it came from
              .filter(w => {
                val nextOut = w.outs.filter(_ != vTo.reverse()).head
                val nextNextCoord = nextOut.apply(nextCoord)
                currentState.contains(nextNextCoord) && (currentState(nextNextCoord).outs.contains(nextOut.reverse()) || currentState(nextNextCoord) == Wire.dot)
              })

            validWireOptions.toSeq.map(w => (currentPath :+ nextCoord, currentState.updated(nextCoord, w)))
          } else {
            throw new IllegalStateException("not valid???")
          }

          nextOptions
        }

      }
      }

      //filter out the nextOptions that go in the wrong loop order
      val validUpdatedStates = updatedStates.filter(updatedState => {
        val path = updatedState._1
        val last = path.last
        if (inOrder.contains(last)) {
          val inOrderNeeded = inOrder.reverse.dropWhile(_ != last).reverse
          inOrder.containsSlice(path.filter(inOrder.contains))
        } else {
          true //didn't hit a corner, so don't care yet
        }
      })

      //      val solution = validUpdatedStates.find{ (path,state) => {path.head == topLeft && path.last == topLeft}}
      val solution = validUpdatedStates.find { (path, state) => path.size == state.size }
      if (solution.isDefined) {
        return solution.get._2
      }

      _buildPaths(validUpdatedStates)
    }

    val startPath = Seq(topLeft, Vector.RIGHT.apply(topLeft))

    val solution = _buildPaths(Seq((startPath, nonHashData)))
    solution
  }

  def isLoop(state: Map[Coord, Wire]): Boolean = {

    val targetCount = state.count(_._2.isConnector)

    val (startcoord, startWire) = state.find(_._2.isConnector).get

    @tailrec
    def _containsLoop(at: Coord, out: Vector, seen: Set[Coord]): Boolean = {
      val nextCoord = out.apply(at)
      if (nextCoord == startcoord) {
        return seen.size == targetCount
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
      _containsLoop(nextCoord, nextOut, seen + nextCoord)
    }

    _containsLoop(startcoord, startWire.outs.head, Set(startcoord))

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

      val nextDotOpt = currentState.filter(x => x._2.isConnector)
        .flatMap(currentWire => currentWire._2.outs.map(v => (v.apply(currentWire._1), v.reverse(), currentState.getOrElse(v.apply(currentWire._1), Wire.hash))).toSeq)
        .find(x => x._3 == Wire.dot)

      nextDotOpt match {
        case None => Seq() //there are dots left, but the currentState doesn't have anything pointing in to one. The dots are a new island.
        case Some(nextDot) => {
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
        }
      }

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
    if (!outConnectionsAreValid) {
      return false
    }
    //need to check if the current placement created an internal loop.
    //if there is a loop in this state, then it cannot be a part of the larger solution

    @tailrec
    def _containsLoop(at: Coord, out: Vector): Boolean = {
      val nextCoord = out.apply(at)
      if (nextCoord == coord) {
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
      _containsLoop(nextCoord, nextOut)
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
