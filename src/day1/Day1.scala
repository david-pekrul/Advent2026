package day1

import helpers.Helpers

object Day1 {
  def main(args: Array[String]): Unit = {
    val start = System.nanoTime()
//    val rawLines = Helpers.readFile("src/day1/test.txt")
    val rawLines = Helpers.readFile("src/day1/day1.txt")
    val part1 = solvePart1(rawLines)
    println(s"Part 1: ${part1}")
    val part2 = solvePart2(rawLines)
    println(s"Part 2: ${part2}")

    val end = System.nanoTime() - start
    println(s"Time: ${end / 1000.0 / 1000.0}ms")

  }

  def solvePart1(lines: Seq[String]): Long = {
    val result = lines.map(_.toLong).groupMapReduce(x => x)(_ => 1L)(_ + _)
    val answer = result.toSeq.sortBy(_._2).takeRight(3).map(_._1).reduce((a,b) => a*b)
    answer
  }

  def solvePart2(lines: Seq[String]): Long = {
    val result = lines.map(_.toLong).groupMapReduce(x => x)(_ => 1L)(_ + _)
    val answer = result.toSeq.sortBy(_._2).take(3).map(_._1).reduce((a, b) => a * b)
    answer
  }
}
