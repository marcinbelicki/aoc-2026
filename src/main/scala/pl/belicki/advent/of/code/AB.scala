package pl.belicki.advent.of.code

import java.io.{File, FileOutputStream}
import scala.io.Source
import scala.util.Using

object AB extends App {
  val input = new File("inputs/02/input.txt")

  private val program :: _ = Using.resource(Source.fromFile(input))(_.getLines().toList)

  val waypoints = LazyList.continually("roygbv").flatten

  def calculateDistance(program: List[Char]): Int = {
    def helper(waypoints: LazyList[Char], program: List[Char], position: Int): Int = program match {
      case head :: programTail =>
        waypoints match {
          case `head` #:: waypointsTail => helper(waypointsTail, programTail, position + 1)
          case _ #:: tail => helper(tail, program, position + 1)
        }
      case _ => position
    }

    helper(waypoints.tail, program, 0)
  }


  // 1
  val output = new File("outputs/02/1.txt")
  Using.resource(new FileOutputStream(output))(_.write(calculateDistance(program.toList).toString.getBytes("UTF8")))

  // 2
  val output2 = new File("outputs/02/2.txt")
  val sortingMap = Map(
    'r' -> 0,
    'v' -> 1,
    'b' -> 2,
    'g' -> 3,
    'y' -> 4,
    'o' -> 5
  )

  def calculateLongestDistance(program: List[Char]): Int =
    calculateDistance(program.sortBy(sortingMap))

  Using.resource(new FileOutputStream(output2))(_.write(calculateLongestDistance(program.toList).toString.getBytes("UTF8")))


}
