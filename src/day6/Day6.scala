package day6

import helpers.{Coord, Helpers, Vector}

import scala.annotation.tailrec

object Day6 {
  def main(args: Array[String]): Unit = {
    val start = System.nanoTime()
//        val rawLines = Helpers.readFile("src/day6/test.txt")
    val rawLines = Helpers.readFile("src/day6/day6.txt")
    val wirings = parse(rawLines)
    val part1 = solve1(wirings)
    println(s"Part 1: ${part1}")

    /*
    part 2:
      test
      1 -> [11,20]
      2 -> [10,22]
      3 -> [12,20]

      real
      The light with ID 1 goes at coordinates 47,30.
      The light with ID 2 goes at coordinates 29,59.
      The light with ID 3 goes at coordinates 56,35.
     */
    val part2 = solve2(wirings)
    println(s"Part 2: ${part2}")

    val end = System.nanoTime() - start
    println(s"Time: ${end / 1000.0 / 1000.0}ms")
  }

  def solve1(input: Seq[Wiring]): Int = {

    val allLinks = input.foldLeft(Map[Int, Set[Int]]())((currentLinks, nextWiring) => {
      nextWiring.connections.foldLeft(currentLinks)((acc, nextId) => {
        acc
          .updatedWith(nextWiring.id)(existingOpt => Some(existingOpt.getOrElse(Set()) + nextId))
          .updatedWith(nextId)(existingOpt => Some(existingOpt.getOrElse(Set()) + nextWiring.id))
      })
    })

    @tailrec
    def _trim(currentLinks: Map[Int, Set[Int]]): Int = {

      if (currentLinks.size == 1) {
        return currentLinks.keys.head
      }

      val outerLayerRemoved = currentLinks.filter(_._2.size != 4).foldLeft(currentLinks)((updatedLinks, nextKeyToRemove) => {
        val firstRemoved = updatedLinks.removed(nextKeyToRemove._1)

        def linksRemoved = nextKeyToRemove._2.foldLeft(firstRemoved)((updated2, neighbor) => {
          updated2.updatedWith(neighbor)(neighborNeiborsOpt => {
            neighborNeiborsOpt.map(n => n - nextKeyToRemove._1)
          })
        })

        linksRemoved
      })

      _trim(outerLayerRemoved)
    }

    _trim(allLinks)
  }

  def solve2(input: Seq[Wiring]): Coord = {

    val allLinks = input.foldLeft(Map[Int, Set[Int]]())((currentLinks, nextWiring) => {
      nextWiring.connections.foldLeft(currentLinks)((acc, nextId) => {
        acc
          .updatedWith(nextWiring.id)(existingOpt => Some(existingOpt.getOrElse(Set()) + nextId))
          .updatedWith(nextId)(existingOpt => Some(existingOpt.getOrElse(Set()) + nextWiring.id))
      })
    })

    //find the corners
    //loop through all of them
    //for a corner, assign it Coord(0,0)
    // get its 2 neighbors
    //one has to be "right", the other has to be "up"
    //pick an option
    //assign their coordinates
    //This locks in an orientation
    //walk through the neighbor neighbors that only have 2 neighbors un-assigned

    @tailrec
    def _assignCoords(frontIds: Set[Int], currentCoordAssignments: Map[Int, Coord]): Map[Int,Coord] = {
      if(frontIds.isEmpty) {
        return currentCoordAssignments
      }

      val unassignedNeighbors = frontIds.flatMap(frontId => allLinks(frontId).filter(n => !currentCoordAssignments.contains(n)))
      val updatedCoords = unassignedNeighbors.foldLeft(currentCoordAssignments)((updatedCoords, nextNeighborId) => {
        val alreadyAssignedPreviousNeighborCoordsSet = allLinks(nextNeighborId).map(p => updatedCoords.get(p)).filter(_.isDefined).map(_.get)
        //if only one, this is an edge, and needs to increment the non-zero value by 1
        //if two, then take the max of both x and y for this assignment
        if(alreadyAssignedPreviousNeighborCoordsSet.size == 1) {
          //this is an edge
          val nextEdgeCoord = alreadyAssignedPreviousNeighborCoordsSet.head match {
            case Coord(x, 0) => Coord(x+1,0)
            case Coord(0, y) => Coord(0, y+1)
            case _ => throw new IllegalStateException("Not an edge?!?!")
          }
          updatedCoords.updated(nextNeighborId,nextEdgeCoord)
        } else {
          val nextCoord = Coord(
            Math.max(alreadyAssignedPreviousNeighborCoordsSet.head.x, alreadyAssignedPreviousNeighborCoordsSet.last.x),
            Math.max(alreadyAssignedPreviousNeighborCoordsSet.head.y, alreadyAssignedPreviousNeighborCoordsSet.last.y)
          )
          updatedCoords.updated(nextNeighborId, nextCoord)
        }
      })

      _assignCoords(unassignedNeighbors, updatedCoords)
    }

    val currentCorners = allLinks.filter(_._2.size == 2)

    val cornerToStarts = currentCorners.map{case (cornerId, neighborIds) => {
      cornerId -> Seq((neighborIds.head, neighborIds.last),(neighborIds.last, neighborIds.head))
    }}

    val startingAssignmentsAndLeadingEdge = cornerToStarts.flatMap{case (cornerId, topAndRightSeq) => {
      topAndRightSeq.map(topAndRight => {
        (Map(
          (cornerId -> Coord(0, 0)),
          (topAndRight._1-> Coord(0, 1)),
          (topAndRight._2 -> Coord(1, 0))
        ), Set(topAndRight._1,topAndRight._2))
      })
    }}.toSeq

    val fullyAssigned = startingAssignmentsAndLeadingEdge.map(startingAssignmentAndLeadingEdge => {
      _assignCoords(startingAssignmentAndLeadingEdge._2, startingAssignmentAndLeadingEdge._1)
    })

    /*
     The light with ID 1 goes at coordinates 47,30.
     The light with ID 2 goes at coordinates 29,59.
     The light with ID 3 goes at coordinates 56,35.
    */
    val oneCoord = Coord(47, 30)
    val twoCoord = Coord(29,59)
    val threeCoord = Coord(56,35)
    def solutionTranslationVectors(assignments: Map[Int,Coord]): Set[Vector] = {
      val oneTranslation = assignments(1).vectorTo(oneCoord)
      val twoTranslation = assignments(2).vectorTo(twoCoord)
      val threeTranslation = assignments(3).vectorTo(threeCoord)
      Set(oneTranslation,twoTranslation,threeTranslation)
    }

    val solution = fullyAssigned.map(f => f -> solutionTranslationVectors(f)).filter(_._2.size == 1).head

    val targetCoord = solution._1(2026)
    val solutionCoord = solution._2.head.apply(targetCoord)
    solutionCoord
  }

  def parse(input: Seq[String]): Seq[Wiring] = {

    input.map(line => {
      val a = line.split("-")
      Wiring(a.head.toInt, a.last.split(",").map(_.toInt))
    })
  }

  case class Wiring(id: Int, connections: Seq[Int]) {

  }
}
