package org.yago.advent

import scala.annotation.tailrec

// state machine -> roygbv

val input = "yrrvoovroovyyvvrgvryrrygrryorrvrrovryroyyvoyrorgggoygrrrryyvrrryryogrovvgogvvvyvroroyrooygyyvyygyogyrvyyryyyogvrrygygyroygygrgyorgooyovgvvyrgyrygvgyogrvgrrvyrrgvovvvyyggorvvrryrygyrryyyyggoyyrgyyorvyororovygrrgvogyroogyrvrrrygyvryvryrvgrvggrrrrrrroryrvygrrvgryrvyygovgyyoyrrrvvrrrrvgryrrgyoorgrroyvvvgryyrryyyryyovvvoryvovoyrgryvvgrrggyrvryyvygvyrrrygyyoryrvrrrorryyryvvrggyygyoyvvgvgvvvovrvryvrrrrryvrrgryyvyvyryvovvoryvvgryvrorrrryrrvvyvororggrrvvrvggyvrvyrrvrroyyygryrgyvrroygoyygvvyvyvgrvgrvyovyrrryyoryvrrgoyoyyrrovryovryyoryyroggrrororyrrggovvyovyorrvrryyyorygyyrvrgroovyoyryvrgyorvvgvyryvvgrygyvyyrvovooyvyrvyyrryvvvyrvvyyyoyvvggygyvvrrrrorgyyvgroryvyyovroyrrvgvvvvvoorrvyvygvvyrrooryvvgyvyrrororvrgrogogyrrgvygorrggvyyyoyrrrrrrvyyvggvyyovrrvygyoggyyyoyyvgrvgroyvyvoovvryyyyyogvryvyvrvvvygorvrgvrovryroyoyyvvoyyogyrrrvryryryvyvyyyyyorgyyrgoyroyvovgyrryyrovgvggryvoggryrvrvrrrggyogyrrrrovrovyyyorrgyoygvvyyyvrrovggorgrvyroyyvvyrrrgvvyroryrovrrrggryvrrryoryyorroyyyyooroogvvovyvgrryrgoyoyyyyyvvgyovyrvroryyvrrrygoyryrrvorvyygvrvgyyrrvyroyy"

@main
def dayTwo(): Unit = {
  // Part 1
  val robot = Robot()
  input.foreach(robot.travelTo)
  println(s"Distance after input = ${robot.traversedDistance}")

  // Part 2
  val order: Map[Char, Int] = Map(
    'r' -> 1,
    'v' -> 2,
    'b' -> 3,
    'g' -> 4,
    'y' -> 5,
    'o' -> 6,
  )
  val rearranged = input.sortBy(c => order.getOrElse(c, 10))
  val newRobot = Robot()
  rearranged.foreach(newRobot.travelTo)
  println(s"Post reorder, travelled distance -> ${newRobot.traversedDistance}")
}

case class Robot() {
  var traversedDistance: Int = 0
  var currentPosition: Char = 'r'

  /** Returns the traversed distance to `pos` */
  def travelTo(pos: Char): Int = {
    var travelled = 0
    @tailrec
    def loop(): Unit = {
      currentPosition = next()
      travelled += 1
      if (currentPosition != pos) loop()
    }
    loop()
    traversedDistance += travelled
    travelled
  }

  /** Returns the next color in the state machine */
  def next(): Char = {
    val pos = "roygbv".indexOf(currentPosition)
    val nextIdx = (pos + 1) % 6
    "roygbv".charAt(nextIdx)
  }
}
