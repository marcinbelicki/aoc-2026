package pl.belicki.advent.of.code

import java.io.FileOutputStream
import scala.annotation.tailrec
import scala.io.Source
import scala.util.Using

object AD extends App {


  val input = Using.resource(Source.fromFile("inputs/04/input.txt"))(_.getLines().toList)


  def mergeStrings(a: String, b: String) = {
    @tailrec
    def helper(a: List[Char], b: List[Char], sum: List[Char]): Option[String] = {
      (a, b) match {
        case ('?' :: tailA, b :: tailB) => helper(tailA, tailB, b :: sum)
        case (a :: tailA, '?' :: tailB) => helper(tailA, tailB, a :: sum)
        case (Nil, _) => Some(sum.reverse.mkString)
        case (_, Nil) => Some(sum.reverse.mkString)
        case (a :: tailA, b :: tailB) if a == b => helper(tailA, tailB, a :: sum)
        case _ => None
      }
    }

    helper(a.toList, b.toList, List.empty)
  }

  @tailrec
  def checkList(strings: List[String]): Boolean = {
    strings match {
      case a :: b :: tail => mergeStrings(a, b) match {
        case None => false
        case Some(acc) => checkList(acc :: tail)
      }
      case _ => true
    }
  }


  def countString(string: String) = {
    LazyList.from(1)
      .find {
        i =>
          checkList(string.grouped(i).toList)
      }
      .get
  }


  // 1
  Using.resource(new FileOutputStream("outputs/04/1.txt"))(_.write(input.map(countString).sum.toString.getBytes("UTF8")))

  // 2
  Using.resource(new FileOutputStream("outputs/04/2.txt"))(_.write(countString(input.mkString).toString.getBytes("UTF8")))




}
