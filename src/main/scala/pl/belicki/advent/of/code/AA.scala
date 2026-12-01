package pl.belicki.advent.of.code

import java.io.{File, FileOutputStream}
import scala.io.Source
import scala.util.Using

object AA extends App {

  val input = new File("inputs/01/input.txt")


  val listWithNumbersOfOccurence = Using.resource(Source.fromFile(input))(
      _
        .getLines()
        .toList
    )
    .groupMapReduce(identity)(_ => 1)(_ + _)
    .toList

  // first part
  val firstPart = new File("outputs/01/1.txt")

  val topThree = listWithNumbersOfOccurence.sortBy(_._2)(Ordering[Int].reverse)
    .take(3)
    .map(_._1.toInt)
    .product

  Using.resource(new FileOutputStream(firstPart))(_.write(topThree.toString.getBytes("UTF8")))


  // second part
  val secondPart = new File("outputs/01/2.txt")

  val leastThree = listWithNumbersOfOccurence.sortBy(_._2)
    .take(3)
    .map(_._1.toInt)
    .product

  Using.resource(new FileOutputStream(secondPart))(_.write(leastThree.toString.getBytes("UTF8")))

}
