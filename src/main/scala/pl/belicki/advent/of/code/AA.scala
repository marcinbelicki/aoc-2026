package pl.belicki.advent.of.code

import java.io.{File, FileOutputStream}
import scala.io.Source
import scala.util.Using

object AA extends App {

  val input = new File("inputs/01.txt")
  val outputs = new File("outputs/01.txt")


  val result = Using.resource(Source.fromFile(input))(
      _
        .getLines()
        .toList
    )
    .groupMapReduce(identity)(_ => 1)(_ + _)
    .toList
    .sortBy(_._2)(Ordering[Int].reverse)
    .take(3)
    .map(_._1.toInt)
    .product

  Using.resource(new FileOutputStream(outputs))(_.write(result.toString.getBytes("UTF8")))

}
