package org.yago.advent

import scala.annotation.tailrec
import scala.io.Source
import scala.util.Using

val testsDay4: Seq[(String, Int)] = Seq(
  "rgbrgbrgbr" -> 3,
  "?rv" -> 2, // vr -> vrv [rvrvrvr...]
  "o??v???y" -> 5, // ovyvo -> ovyvoovy [ovyvoovyvoovyvo...]
  "??bg?v??" -> 4,
  "??b?????" -> 1,
  "???" -> 1,
  "gg" -> 1,
  "oyo" -> 2,
  "o??????v" -> 2,
  "??b?o" -> 3,
  "rgbrgbrgbv" -> 10,
  "g?g?rr??" -> 6,
)

@main
def dayFour(): Unit = {
  // Part 1
//  println(trim("??bg?v??"))
  testsDay4.foreach((code, expected) => {
    val count = getSmallestSeq(code)
    assert(count == expected, f"Expected $expected, counted $count for $code")
  })
//  println(tests.map(_._1).map(trim).map(getSmallestSeq).sum)
  println("Tests passed! Running real input")
  val counts = Using(Source.fromFile("src/main/scala/day04input.txt")) { source =>
    for {
      codes <- source.getLines().toList
      trimmed = codes.trim
      count = getSmallestSeq(trimmed)
    } yield count
  }.get
  println(s"Total sum: ${counts.sum}")

  // Part two
  val count = Using(Source.fromFile("src/main/scala/day04input.txt")) { source =>
    val codes = source.getLines().mkString("")
    val trimmed = codes.trim
    getSmallestSeq(trimmed)
  }.get
  println(s"Total sum (Part 2): ${count}")
}

/** Removes ? from the start and finish */
def trim(code: String): String = {
  var start = 0
  var end = code.length - 1
  while (code.charAt(start) == '?' && start < end) start += 1
  while (code.charAt(end) == '?' && start < end) end -= 1
  code.substring(start, end+1)
}

/**
 * Given a bar code, returns the smallest repeated sequence
 *
 * For a given code, we can jump n positions (n from 1 to length) and if we always fall in the same
 * position (or ?, or out of bounds), it means we got a solution
 *
 * 1st iteration:
 * _v <- g != r
 * rgbrgbrgbr
 *
 * 2nd:
 * _ v <- b != r
 * rgbrgbrgbr
 *
 * 3rd:
 * _  _  _  _ <- every 3rd character is r: if the same is true for g and b, we got a solution
 * rgbrgbrgbr
 *
 * If we find a question mark, we can assume it's correct (wildcard)
 */
def getSmallestSeq(code: String): Int = {
  val len = code.length
  var min = code.length
  @tailrec
  def loop(i: Int): Unit = {
    var sets: List[Set[Char]] = List()
    for (offset <- 0 until i) {
      var set: Set[Char] = Set()
      var x = offset
      while (x < len) {
        if (code.charAt(x) != '?') set = set + code.charAt(x)
        x += i
      }
      sets = sets :+ set
    }
    if (sets.forall(_.size <= 1)) {
      min = i
    } else {
      loop(i+1)
    }
  }
  loop(1)
  min
}
