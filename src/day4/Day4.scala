package day4

import helpers.Helpers

import scala.annotation.tailrec
import scala.util.boundary.break

object Day4 {
  def main(args: Array[String]): Unit = {
    val start = System.nanoTime()
    //    val rawLines = Helpers.readFile("src/day4/test.txt")
    val rawLines = Helpers.readFile("src/day4/day4.txt")

    val part1 = rawLines.map(line => Barcode(line).solve()).sum
    println(s"Part 1: ${part1}")

    val part2Input = rawLines.mkString("")
    val part2 = Barcode(part2Input).solve()
    println(s"Part 2: ${part2}")

    val end = System.nanoTime() - start
    println(s"Time: ${end / 1000.0 / 1000.0}ms")
  }

  case class Barcode(input: String) {

    def solve(): Int = {

      @tailrec
      def _run(currentLoopSize: Int = 1): Int = {

        if (currentLoopSize > input.length) {
          throw new IllegalStateException("TOO BIG!")
        }

        @tailrec
        def _tryBuildMap(remaining: Seq[(Char, Int)], currentMap: Map[Int, Char]): Option[Map[Int, Char]] = {

          if (remaining.isEmpty) {
            val output = currentMap.toSeq.sortBy(_._1).mkString("\r\n\t")
            //            println(s"${input} :: \r\n\t${output}")
            return Some(currentMap)
          }

          val next = remaining.head
          val modIndex = next._2 % currentLoopSize
          val currentMappingForIndex = currentMap.get(modIndex)
          val updatedMap = currentMappingForIndex match {
            case None => {
              currentMap.updated(modIndex, next._1)
            }
            case Some('?') => {
              currentMap.updated(modIndex, next._1)
            }
            case Some(next._1) => {
              //same letter lined up with itself
              currentMap
            }
            case Some(_) => {
              if (next._1 == '?') {
                currentMap
              } else {
                Map.empty //there is a collision
              }
            }
          }

          if (updatedMap.isEmpty) {
            //This is throwing away a TON of work, forcing the next iteration to start over from the beginning
            //It _should_ be somehow possible to up the loop size here, reindex everything and continue?
            return None //there was a collision of two
          }

          _tryBuildMap(remaining.tail, updatedMap)
        }

        val charWithIndex = input.toCharArray.zipWithIndex

        val mapResult = _tryBuildMap(charWithIndex, Map.empty)
        if (mapResult.isDefined) {
          return mapResult.get.size
        }

        _run(currentLoopSize + 1)
      }

      val length = _run(1)
      length
    }
  }
}
