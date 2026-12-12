package day7

import helpers.{Coord, Helpers, Vector}

import java.nio.file.{Files, Paths}
import scala.annotation.tailrec

object Day7 {
  def main(args: Array[String]): Unit = {
    val start = System.nanoTime()
    //    val rawLines = Helpers.readFile("src/day7/test.txt")
    val rawLines = Helpers.readFile("src/day7/day7.txt")
    val data = parse(rawLines)

    val part1 = solve1(data)
    println(s"Part 1: ${part1}")

    val part2 = solve2(data)
    println(s"Part 2: ${part2}")

    val end = System.nanoTime() - start
    println(s"Time: ${end / 1000.0 / 1000.0}ms")
  }

  def solve1(input: Seq[Location]): Coord = {

    val idToLocation = input.map(l => l.id -> l).toMap

    val start = idToLocation("SHOVEL")

    @tailrec
    def _buildLayers(currentLayer: Set[Location], priorLayers: Seq[Set[Location]]): Seq[Set[Location]] = {
      if (currentLayer.isEmpty) {
        return priorLayers
      }
      //TODO: go from currentLayer to nextLayers
      val nextLayer = currentLayer
        .filter(!_.hasPosition())
        .flatMap(_.getPriorIds())
        .map(x => idToLocation(x))

      def updatedPriors = priorLayers :+ currentLayer

      _buildLayers(nextLayer, updatedPriors)
    }

    val layers = _buildLayers(Set(start), Seq(Set(start)))

    val resolvedPositions = layers.reverse.foldLeft(Map[String, Coord]())((coordMap, nextLayerOfIds) => {
      nextLayerOfIds.foldLeft(coordMap)((mapToUpdate, nextId) => {
        idToLocation(nextId.id).position(mapToUpdate)
      })
    })

    resolvedPositions("SHOVEL")
  }

  def solve2(input: Seq[Location]): Vector = {
    //build a sparse matrix
    //one row per rule/Location
    //one column per Id
    //solve to isolate X

    // Known:           A = Coord(x,y)

    // Direction:       B-A = Vector(dx, dy)      => B=1, A=-1, value = Vector(-dx,-dy) (backwards)
    //  C is -91,+60 from D => D+Vector(-91,60)=C   =>    Vector(-91,60) = C - D      => C-D=Vector(-91,60)  => C=1, D=-1, Vector(-91,60)

    // Between:         2Mid - A - B = Coord(0,0)
    // D is between E and B     =>  2D - E - B == Coord(0,0)    => D=2;E=-1;B=-1;value=Coord(0,0)

    val allIds = input.flatMap(i => i.getPriorIds() + i.id).toSet

    //val matrix = Seq[(Map[String,Int],Either[Coord,Vector])
    //Seq[row value, Map[LocationId, cell value]]

    val matrix = input.foldLeft(Seq[(Map[String, Long], Vector)]())((currentMatrix, nextLocation) => {
      val addition = nextLocation match {
        case k: Known => {
          (Map((k.id, 1L)), Vector(k.c.x, k.c.y))
        }
        case d: DirectionFrom => {
          (Map((d.id, 1L), (d.priorId, -1L)), d.vectorFromPrior)
        }
        case b: Between => {
          (Map((b.id, 2L), (b.priorIds.head, -1L), (b.priorIds.last, -1L)), Vector(0, 0))
        }
      }
      currentMatrix :+ addition
    })

    //(Map(X -> 1, BFD -> -1),Right(Vector(108,-361)))
    @tailrec
    def _gaussElimination(xRow: (Map[String, Long], Vector), currentMatrix: Seq[(Map[String, Long], Vector)]): Vector = {
      if (xRow._1.size == 1) {
        return Vector(xRow._2.deltaX / xRow._1("X"), xRow._2.deltaY / xRow._1("X"))
      }

      val (idToReduce, countInXRowForId) = xRow._1.toSeq.reverse.filter(_._1 != "X").head


      val possibleNextRows = currentMatrix.filter(_._1.contains(idToReduce))
      if (possibleNextRows.isEmpty) {
        println(xRow)
        ???
      }

      val rowToUseForElimination = possibleNextRows.head
      val countInEliminationRowForId = rowToUseForElimination._1(idToReduce)

//      println(s"${xRow}; \t\t going to remove ${idToReduce} \t with ${rowToUseForElimination}")

      val updatedXRow = updateRowWithElimination(idToReduce, rowToUseForElimination, xRow)

      val updatedMatrix = currentMatrix
        //        .filter(_ != rowToUseForElimination)
        .map(originalRow => {
          updateRowWithElimination(idToReduce, rowToUseForElimination, originalRow)
        })

      if (updatedXRow._1.contains(idToReduce)) {
        ???
      }

      _gaussElimination(updatedXRow, updatedMatrix)
    }

    //TODO:Take all the "KNOWN" rows (Map.size == 1) and use them to remove them from all the other rows
    val preProcessedMatrix = matrix
      .filter(_._1.size == 1)
      .foldLeft(matrix)((currentMatrix, nextKnownRow) => {
        currentMatrix.filter(_ != nextKnownRow).map(otherRow => {
          updateRowWithElimination(nextKnownRow._1.keys.head, nextKnownRow, otherRow)
        })
      })

    val startingXRow = preProcessedMatrix.filter(_._1.getOrElse("X", 0) == 1).head
    val remainingMatrix = preProcessedMatrix.filterNot(_ == startingXRow)
    val answerVectorForX = _gaussElimination(startingXRow, remainingMatrix)
    answerVectorForX
  }

  def parse(rawLines: Seq[String]): Seq[Location] = {
    val knownPattern = """(.+?) is at ([+-\\d]+),([+-\\d]+)""".r
    val directionPattern = """(.+?) is ([+-\\d]+),([+-\\d]+) from (.+)""".r
    val betweenPattern = """(.+?) is between (.+?) and (.+)""".r

    rawLines.map {
      case knownPattern(id, x, y) => Known(id, Coord(x.toInt, y.toInt))
      case directionPattern(id, dx, dy, from) => DirectionFrom(id, Vector(dx.toInt, dy.toInt), from)
      case betweenPattern(id, a, b) => Between(id, Set(a, b))
    }
  }

  def updateRowWithElimination(idToEliminate: String, rowToEliminate: (Map[String, Long], Vector), otherRow: (Map[String, Long], Vector)): (Map[String, Long], Vector) = {

    if (!otherRow._1.contains(idToEliminate)) {
      return otherRow
    }

    val countInEliminationRow = rowToEliminate._1(idToEliminate)
    val countInOtherRow = otherRow._1(idToEliminate)

    val lcm = Helpers.lcm(Math.abs(countInEliminationRow), Math.abs(countInOtherRow))

    //otherScale can't be negative! We can only negatively scale the row we want to eliminate
    val otherScale = Math.abs(lcm / countInOtherRow)
    val eliminationScale = Math.abs(lcm / countInEliminationRow) * (
      if ((countInEliminationRow < 0 && countInOtherRow > 0) || (countInEliminationRow > 0 && countInOtherRow < 0)) {
        -1 //
      } else {
        1
      })

    val scaledOtherRowMap = otherRow._1.map(kv => (kv._1, kv._2 * otherScale))

    val updatedOtherRowMap = rowToEliminate._1.foldLeft(scaledOtherRowMap)((updatingOtherRow, nextIdToModify) => {
      updatingOtherRow.updatedWith(nextIdToModify._1)(optValue => {
        val modifier = (eliminationScale * nextIdToModify._2)
        optValue.map(o => o - modifier).orElse(Some(-1 * modifier))
      })
    }).filter(_._2 != 0)

    val scaledOtherVector = otherRow._2.scale(otherScale)
    val scaledEliminationVector = rowToEliminate._2.scale(eliminationScale)
//    if (otherRow._1.contains("X")) {
//      println(s"\t\t${scaledOtherVector}  -   ${scaledEliminationVector}")
//    }
    val resultingOtherVector = Vector(scaledOtherVector.deltaX - scaledEliminationVector.deltaX, scaledOtherVector.deltaY - scaledEliminationVector.deltaY)

    (updatedOtherRowMap, resultingOtherVector)
  }

  trait Location {
    val id: String

    def hasPosition(): Boolean

    def getPriorIds(): Set[String]

    def canPosition(state: Map[String, Coord]): Boolean

    def position(state: Map[String, Coord]): Map[String, Coord]

    def generateCompliments(): Set[Location]
  }

  case class Known(val id: String, c: Coord) extends Location {
    def canPosition(state: Map[String, Coord]): Boolean = true

    def getPriorIds(): Set[String] = Set.empty

    def hasPosition(): Boolean = true

    def position(state: Map[String, Coord]): Map[String, Coord] = {
      state.updated(id, c)
    }

    override def generateCompliments(): Set[Location] = Set(this)
  }

  case class DirectionFrom(val id: String, vectorFromPrior: Vector, priorId: String) extends Location {
    def canPosition(state: Map[String, Coord]): Boolean = {
      state.contains(priorId)
    }

    def getPriorIds(): Set[String] = Set(priorId)

    def hasPosition(): Boolean = false

    def position(state: Map[String, Coord]): Map[String, Coord] = {
      state.updated(id, vectorFromPrior.apply(state(priorId)))
    }

    def generateCompliments(): Set[Location] = {
      Set(
        this,
        DirectionFrom(priorId, Vector(-1 * vectorFromPrior.deltaX, -1 * vectorFromPrior.deltaY), id)
      )
    }
  }

  case class Between(val id: String, priorIds: Set[String]) extends Location {
    def canPosition(state: Map[String, Coord]): Boolean = {
      priorIds.forall(state.contains)
    }

    def getPriorIds(): Set[String] = priorIds

    def hasPosition(): Boolean = false

    def position(state: Map[String, Coord]): Map[String, Coord] = {
      val v = state(priorIds.head).vectorTo(state(priorIds.last))
      val c = Vector(v.deltaX / 2, v.deltaY / 2).apply(state(priorIds.head))
      state.updated(id, c)
    }

    def generateCompliments(): Set[Location] = {
      val end1 = priorIds.head
      val end2 = priorIds.last
      //end1 ---- id ----- end2
      Set(
        this,
        DoubleRay(end2, id, end1),
        DoubleRay(end1, id, end2)
      )
    }

    def canGenerate(otherLocation: Location, allLocations: Map[String, Set[Location]]): Option[Set[Location]] = {
      otherLocation match {
        case Between(otherId, otherPriors) => {

          None
        }
        case _ => None
      }
    }
  }

  case class DoubleRay(val id: String, middleId: String, farId: String) extends Location {

    def canPosition(state: Map[String, Coord]): Boolean = {
      state.contains(middleId) && state.contains(farId)
    }

    def generateCompliments(): Set[Location] = ??? //this should NOT be used to generate more

    def getPriorIds(): Set[String] = Set(middleId, farId)

    def hasPosition(): Boolean = false

    def position(state: Map[String, Coord]): Map[String, Coord] = {
      val v = state(farId).vectorTo(state(middleId))
      state.updated(id, v.apply(state(middleId)))
    }
  }
}
