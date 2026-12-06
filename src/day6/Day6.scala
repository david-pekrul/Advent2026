package day6

import helpers.Helpers

import scala.annotation.tailrec

object Day6 {
  def main(args: Array[String]): Unit = {
    val start = System.nanoTime()
    //    val rawLines = Helpers.readFile("src/day6/test.txt")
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

  def parse(input: Seq[String]): Seq[Wiring] = {

    input.map(line => {
      val a = line.split("-")
      Wiring(a.head.toInt, a.last.split(",").map(_.toInt))
    })
  }

  case class Wiring(id: Int, connections: Seq[Int]) {

  }
}
