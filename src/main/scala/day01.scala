package org.yago.advent

import scala.io.Source
import scala.util.Using

def toInt(n: List[(String, Int)]): List[Int] = n.map((n, _) => n.toInt)

@main
def dayOne(): Unit = {
  // Part 1
  var codeMap: Map[String, Int] = Map()
  Using(Source.fromFile("src/main/scala/day01input.txt")) { source =>
    source.getLines().toList.map { code =>
      if (codeMap.contains(code)) codeMap = codeMap.updated(code, codeMap(code) + 1)
      else codeMap = codeMap.updated(code, 1)
    }
  }
  val ordered = codeMap.toList.sortBy(-_._2)
  val nums = ordered.take(3)
  println(nums)
  println(s"Product = ${toInt(nums).product}")

  // Part 2
  val lessCommon = codeMap.toList.sortBy(_._2).take(3)
  println(lessCommon)
  println(s"Product (less common) = ${toInt(lessCommon).product}")
}
