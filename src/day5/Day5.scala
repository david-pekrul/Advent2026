package day5

import helpers.Helpers

import scala.annotation.tailrec

object Day5 {
  def main(args: Array[String]): Unit = {
    val start = System.nanoTime()
    //    val rawLine = Helpers.readFile("src/day5/test.txt").head
    val rawLine = Helpers.readFile("src/day5/day5.txt").head
    val ops = parse(rawLine)
    val part1 = solve1(ops, 3)
    println(s"Part 1: ${part1}")

    val part2 = solve2(ops)
    println(s"Part 2: ${part2}")
    val end = System.nanoTime() - start
    println(s"Time: ${end / 1000.0 / 1000.0}ms")
  }

  def solve1(startingOps: Seq[Op], targetDepth: Int): Long = {

    @tailrec
    def _run(depth: Int, currentMap: Map[Long, Int]): Map[Long, Int] = {
      if (depth == targetDepth) {
        return currentMap
      }

      val updatedMap = currentMap.flatMap { case (currentNum, _) => {
        startingOps.map(o => o.apply(currentNum))
      }
      }.foldLeft(currentMap)((updatedMap, nextVal) => {
        updatedMap.updatedWith(nextVal)(optDepth => Some(optDepth.getOrElse(depth)))
      })


      _run(depth + 1, updatedMap)
    }

    val solution = _run(0, Map((0L -> 0)))
    solution.keys.sum
  }

  def solve2(startingOps: Seq[Op]): Long = {
    val limit = 1e4.toLong

    @tailrec
    def _run(depth: Int, currentMap: Map[Long, Int]): Map[Long, Int] = {

      val updatedMap = currentMap
        .filter(kv => kv._2 == depth - 1) //only take the numbers that were new last round
        .flatMap { case (currentNum, _) => {
          startingOps.map(o => o.apply(currentNum))
        }
          .filter(_ < limit)
        }.foldLeft(currentMap)((updatedMap, nextVal) => {
          updatedMap.updatedWith(nextVal)(optDepth => Some(optDepth.getOrElse(depth)))
        })

      if (updatedMap.size == currentMap.size) {
        return currentMap
      }

      _run(depth + 1, updatedMap)
    }

    val solution = _run(1, Map((0L -> 0)))
    solution.keys.sum
  }

  def parse(raw: String): Seq[Op] = {
    val regex = """\[(.+?)\]""".r
    val digitPattern = """(\d)""".r
    val multiplyPattern = """\*(\d)""".r
    val dividePattern = """/(\d)""".r
    val replacePattern = """(\d)->(\d)""".r
    val octalPattern = """(oct)""".r
    val bkspPattern = """(bksp)""".r

    val opStrings = regex.findAllMatchIn(raw).map(f => {
      val opString = f.group(1)
      //      println(opString)
      opString
    })

    val ops = opStrings.toSeq.map(opString => {
      opString match {
        case digitPattern(d) => Append(d.toLong)
        case multiplyPattern(m) => Multiply(m.toLong)
        case dividePattern(d) => Divide(d.toLong)
        case replacePattern(a, b) => Replace(a.toLong, b.toLong)
        case octalPattern(o) => Octal()
        case bkspPattern(b) => Bksp()
      }
    })
    ops
  }

  trait Op {
    def apply(i: Long): Long
  }

  case class Append(opNum: Long) extends Op {
    def apply(i: Long): Long = {
      i * 10 + opNum
    }
  }

  case class Multiply(opNum: Long) extends Op {
    override def apply(i: Long): Long = {
      opNum * i
    }
  }

  case class Divide(opNum: Long) extends Op {
    override def apply(i: Long): Long = {
      i / opNum
    }
  }

  case class Replace(old: Long, next: Long) extends Op {
    override def apply(i: Long): Long = {
      i.toString.replace(old.toString, next.toString).toLong
    }
  }

  case class Octal() extends Op {
    override def apply(i: Long): Long = {
      i.toOctalString.toLong
    }
  }

  case class Bksp() extends Op {
    override def apply(i: Long): Long = {
      i / 10L
    }
  }


}
