package day5

import helpers.Helpers

object Day5 {
  def main(args: Array[String]): Unit = {
    val rawLine = Helpers.readFile("src/day5/test.txt").head
    parse(rawLine)
  }

  case class Operation(txt: String) {

  }

  def parse(raw: String): Seq[Operation] = {
    val regex = """\[(.+?)\]""".r
    regex.findAllMatchIn(raw).map(f => {
      val op = f.group(1)
      println(op)
      Operation(op)
    }).toSeq
  }

}
