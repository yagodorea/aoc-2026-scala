package org.yago.advent

import scala.annotation.tailrec

/**
 * [A]: When pressed, appends A to the displayed value. (If the displayed value was 0, it is replaced with A instead.) So, if the screen currently shows 0, pushing [3] once would change the value to 3, and pushing it a second time would change the value to 33.
 * [*A]: When pressed, multiplies the displayed value by A. If the screen currently shows 0, pushing [*11] once would leave the value as 0; if the screen currently shows 123, pushing [*11] would change the value to 1353.
 * [/A]: When pressed, divides the displayed value by A, rounded down. If the screen currently shows 118, pushing [/7] would change the value to 16; pushing [/7] again would change the value to 2.
 * [A->B]: When pressed, replaces all instances of A in the displayed value with B. If the screen currently shows 101, pushing [1->8] would change the value to 808. If the screen currently shows 0, pushing [0->8] would change the value to 8.
 * [oct]: When pressed, replaces the displayed value with the digits of its octal representation. If the screen currently shows 123, pushing [oct] would change the value to 173; pushing [oct] a second time would change the value to 255.
 * [bksp]: When pressed, removes the rightmost digit of the displayed value. (If the displayed value only had one digit, the value becomes 0 instead.) If the screen currently shows 26, pushing [bksp] would change the value to 2; pushing [bksp] a second time would change the value to 0, and pushing [bksp] again would leave the value as 0.
 */

val testInput: (String, Int) = "[9] [*9] [/2] [1->9] [oct] [bksp]" -> 4268

@main
def dayFive(): Unit = {
  /**
   * Part 1 - simply sum the distinct values reachable with 3 button presses, given a single set of available buttons
   *
   * This feels like a tree traversal problem, so I'll try to model it as such
   */
  val test = Microwave(testInput._1)
  test.calculateDestinationsNonRec(0, Some(3))
  println(test.destinations)
  assert(test.destinations.sum == 4268, s"expected 4268, got ${test.destinations.sum}")
  println("Test successful! Running on real input")
  val real = Microwave(realInputDay5)
  real.calculateDestinationsNonRec(0, Some(3))
  println(s"Sum of potential destinations = ${real.destinations.sum}")

  // Part 2, any number of button presses, but output is limited to 4 digits
  // We can simply change the rule so that the recursion stop condition changes to "no change in destinations size"
  val part2 = Microwave(realInputDay5, noRecursionLimit = true)
  part2.calculateDestinationsNonRec(0)
  println(s"Part 2 -> sum of potential destinations = ${part2.destinations.sum}")
}

case class Microwave(input: String, noRecursionLimit: Boolean = false) {
  private val buttons = input.split(" ").toSet
  private var it = 0
  var destinations: Set[Int] = Set()

  def calculateDestinations(current: Int, depth: Option[Int] = None): Unit = {
    if (depth match {
      case Some(d) => d >= 0
      case None => !destinations.contains(current) || destinations.isEmpty
    }) {
      // Base case, no more button presses
      destinations = destinations + current
      // BFS, for each available button
      buttons.foreach {
        b => {
          val next = calculate(current, b)
          calculateDestinations(next, depth.map(_ - 1))
        }
      }
    }
  }

  /**
   * The function above throws stack overflow when depth is unlimited, so this is
   * an attempt to implement non-recursively, but iteratively.
   *
   * We can iterate over the buttons on the current destinations instead of the current value
   */
  def calculateDestinationsNonRec(current: Int, depth: Option[Int] = None): Unit = {
    destinations = destinations + current
    val buttonsList = buttons.toList
    depth.match {
      case Some(dep) => {
        // Run dep times over the destinations set
        for (d <- 0 until dep) {
          var nextSet = destinations
          for {
            i <- buttonsList.indices
            j <- destinations.toList.indices
          } {
            val op = buttonsList(i)
            val num = destinations.toList(j)
            val res = calculate(num, op)
            nextSet = nextSet + res
          }
          println(s"Iteration ${d+1} -> destinations grew from ${destinations.size} to ${nextSet.size}")
          destinations = nextSet
        }
      }
      case None => {
        // Run until the nextSet equals the current set
        it += 1
        var nextSet = destinations
        for {
          i <- buttonsList.indices
          j <- destinations.toList.indices
        } {
          val op = buttonsList(i)
          val num = destinations.toList(j)
          val res = calculate(num, op)
          if (res > 10_000) {
            println(s"Violation! $num $op = $res")
          }
          nextSet = nextSet + res
        }
        println(s"Iteration $it -> destinations grew from ${destinations.size} to ${nextSet.size}")
        println(s"New destinations: ${nextSet.diff(destinations)}")
        if (nextSet.size > destinations.size) {
          destinations = nextSet
          calculateDestinationsNonRec(0) // I know I said non-recursive but Scala doesn't have "do while" so it's easier to just do this
        }
      }
    }
  }

  private def calculate(value: Int, button: String): Int = {
    val stripped = button.substring(1, button.length - 1)
    stripped match {
      case "bksp" => backspace(value)
      case "oct" => oct(value)
      case c if c.contains("->") => replace(value, c)
      case m if m.startsWith("*") => mult(value, m.drop(1))
      case d if d.startsWith("/") && d.drop(1) == "0" => 0
      case d if d.startsWith("/") => div(value, d.drop(1))
      case n if n.toIntOption.isDefined => append(value, n)
      case _ => {
        println(s"$button not implemented")
        value
      }
    }
  }

  private def backspace(value: Int): Int = {
    value match {
      case n if n < 10 => 0
      case n => n.toString.split("").dropRight(1).mkString("").toInt
    }
  }

  private def oct(value: Int): Int = capped(BigInt(value).toString(8).toInt, value)

  private def replace(value: Int, replacement: String): Int =
    replacement.split("->") match {
      case Array(a, b) => (
        for {
          _ <- a.toIntOption
          _ <- b.toIntOption
          num <- value.toString.replace(a, b).toIntOption
        } yield num
      ).getOrElse(throw IllegalArgumentException("Malformed replacement command"))
      case _ => throw IllegalArgumentException("Malformed replacement command")
    }

  private def append(value: Int, num: String): Int = capped((value.toString + num).toInt, value)

  private def mult(value: Int, num: String): Int = capped(value * num.toInt, value)

  private def div(value: Int, num: String): Int = value / num.toInt

  private def capped(n: Int, value: Int): Int = {
    if (n >= 10_000) return value
    n
  }
}

val realInputDay5 = "[6] [*8] [9] [oct] [bksp] [*9] [/3] [0->5] [1->9]"