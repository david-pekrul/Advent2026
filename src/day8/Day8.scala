package day8

import helpers.Helpers

import scala.annotation.tailrec

object Day8 {
  def main(args: Array[String]): Unit = {
    val startTime = System.nanoTime()
    //    val rawLines = Helpers.readFile("src/day8/test.txt")
    val rawLines = Helpers.readFile("src/day8/day8.txt")

    val (seed, start, length) = parse(rawLines)
    val part1 = solve1(seed, start, length)
    println(s"Part 1:  $part1")
    val part2a = solve2(seed, start, length)
    println(s"Part 2a: $part2a")

    val part2 = solve2(seed, (100000000000000L + start).toLong, length)
    println(s"Part 2: $part2")

    val endTime = System.nanoTime() - startTime
    println(s"Time: ${endTime / 1000.0 / 1000.0}ms")
  }

  //start is 1-indexed
  def solve1(seed: String, start: Int, length: Int): String = {

    val flattenedPyramid = buildFlattenedPyramid(seed, length, start)

    @tailrec
    def _lookup(index: Int): Char = {
      if (index < seed.length) {
        return seed.charAt(index)
      }
      val reducedIndex = flattenedPyramid(index - seed.length)
      _lookup(reducedIndex)
    }

    val answer = (start - 1 to start - 1 + length - 1).map(_lookup).mkString("")

    answer
  }

  def solve2(seed: String, start: Long, length: Int): String = {

    val startingIndexes = (start - 1L to start - 1L + length - 1L)

    @tailrec
    def _reduce(input: Long): Long = {
      if (input < seed.length) {
        return input
      }

      val x = input - seed.length //input is outside the original seed.

      val kthTriangle = ((Math.sqrt(8 * x + 1) - 1.0) / 2.0).longValue()
      val sumOfKTrianglulars = kthTriangle * (kthTriangle + 1) / 2L

      val offset = x - sumOfKTrianglulars

      //The Kth generated row of the index lookups go from [2k,k] inclusive. This is the reversed "n to n+n" of the problem statement
      val reducedInner = 2 * kthTriangle - offset
      val reduced = reducedInner.longValue()

      _reduce(reduced)
    }

    val reduced = startingIndexes.map(_reduce)

    val answer = reduced.map(i => seed.charAt(i.intValue())).mkString("")
    answer
  }

  def buildFlattenedPyramid(seed: String, length: Int, start: Int): Seq[Int] = {
    @tailrec
    def _buildIndexPyramid(acc: Seq[Seq[Int]], layer: Int, totalLength: Int): Seq[Seq[Int]] = {
      if (start - 1 + length < totalLength) {
        return acc
      }
      val updated = acc :+ (layer * 2 to layer by -1)
      _buildIndexPyramid(updated, layer + 1, totalLength + layer)
    }

    val built = _buildIndexPyramid(Seq.empty, 0, seed.length)
    built.flatten
  }

  def parse(input: Seq[String]): (String, Int, Int) = {
    val split = input.map(_.split(" ").last)
    (split.head.trim, split(1).trim.toInt, split(2).trim.toInt)
  }
}
