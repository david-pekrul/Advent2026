package day2

import helpers.Helpers

import scala.annotation.tailrec

object Day2 {
  def main(args: Array[String]): Unit = {
    val start = System.nanoTime()
    //    val rawLines = Helpers.readFile("src/day2/test.txt").head.toCharArray
    val rawLines = Helpers.readFile("src/day2/day2.txt").head.toCharArray

    val part1 = Robot(rawLines).solve()
    println(s"Part 1: ${part1}")

    val part2 = Robot(rawLines).solve2()
    println(s"Part 2: ${part2}")

    val end = System.nanoTime() - start
    println(s"Time: ${end / 1000.0 / 1000.0}ms")
  }

  case class Robot(instructions: Seq[Char]) {
    def solve(): Long = {
      (Seq('r') ++ instructions).sliding(2, 1).map(x => x).map { pair => {
        WaypointCycle.distance(pair.head, pair.last).toLong
      }
      }.sum
    }

    def solve2(): Long = {
      val letterFreq = (Seq('r') ++ instructions).groupMapReduce(x => x)(_ => 1)(_ + _)
        .map { (char, count) => (char, count - 1) } //accounting for moving from the previous letter to the first of this letter

      @tailrec
      def _walk(currentLetter: Char, remainingLetters: Map[Char, Int], distanceTotal: Long = 0L): Long = {

        //use up all of the current letter
        val distanceForAllCurrentLetter = remainingLetters.getOrElse(currentLetter, 0) * WaypointCycle.circleSize

        if (remainingLetters.removed(currentLetter).isEmpty) {
          return distanceTotal + distanceForAllCurrentLetter
        }

        val (nextFurthestLetter, distanceToNextLetter) = remainingLetters.removed(currentLetter).map { (toChar, _) => {
          toChar -> WaypointCycle.distance(currentLetter, toChar)
        }
        }.toSeq.sortBy(_._2).reverse.head

        val updatedDistance = distanceTotal + distanceForAllCurrentLetter + distanceToNextLetter
        _walk(nextFurthestLetter, remainingLetters.removed(currentLetter), updatedDistance)

      }

      _walk('r', letterFreq)
    }

  }

  object WaypointCycle {
    private val charIndexes = "roygbv".toCharArray.zipWithIndex.toMap
    val circleSize: Int = charIndexes.size

    def distance(first: Char, second: Char): Int = {
      if (first == second) {
        return circleSize
      }
      val firstIndex = charIndexes(first)
      val secondIndex = charIndexes(second)
      val distance = secondIndex - firstIndex
      if (distance > 0) {
        distance
      } else {
        distance + circleSize
      }
    }

  }
}
