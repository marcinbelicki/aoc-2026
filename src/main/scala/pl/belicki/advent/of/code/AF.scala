package pl.belicki.advent.of.code

import pl.belicki.advent.of.code.AF.{a1, b1}

import java.io.FileOutputStream
import scala.collection.mutable
import scala.io.Source
import scala.util.Using

object AF extends App {


  private val regex = """(\d+)-(.*)""".r

  private val input = Using.resource(Source.fromFile("inputs/06/input.txt"))(_.getLines().toList).foldLeft(Map.empty[Int, Set[Int]]) {
    case (map, regex(node, list)) =>

      val nodeInt = node.toInt

      val intList = list.split(",").map(_.toInt)

      val newMap = map.updatedWith(nodeInt) {
        case Some(set) => Some(set ++ intList.toSet)

        case None => Some(intList.toSet)
      }

      intList.foldLeft(newMap) {
        case (thisMap, int) => thisMap.updatedWith(int) {
          case Some(set) => Some(set + nodeInt)
          case None => Some(Set(nodeInt))
        }
      }
  }

  val inputOne = input.to(mutable.Map)

  val sideLength = Math.sqrt(inputOne.size).toInt

  val center = sideLength / 2


  val edge = LazyList.iterate(inputOne.minByOption(_._2.size).map { case (a, b) => (a, b.head) }, sideLength) {
    case Some((int, previous)) =>
      inputOne(int).find {
        loopInt =>
          val set = inputOne(loopInt)
          set.sizeIs < 4 && loopInt != previous
      }.map((_, int))
  }.map(_.get._1).sliding(3, 1).to(LazyList)

  val a = LazyList.iterate(edge)(
      _.collect {
        case a #:: b #:: c #:: _ =>
          val result = inputOne(b).diff(Set(a, c)).head
          inputOne.updateWith(result) {
            case Some(set) => Some(set - b)
            case None => None
          }

          result

      }.sliding(3, 1).to(LazyList)
    ).takeWhile(_.sizeIs > 0)
    .last
    .last
    .last


  // 1
  Using.resource(new FileOutputStream("outputs/06/1.txt"))(_.write(a.toString.getBytes))


  val inputTwo = input.to(mutable.Map)
  var onePosition: (Int, Int) = _
  var twoPosition: (Int, Int) = _
  var threePosition: (Int, Int) = _
  var twentySixPosition: (Int, Int) = _


  // 2
  val edgeTwo = LazyList.iterate(inputOne.minByOption(a => (a._2.size, a._1)).map { case (a, b) => (a, b.min) }, sideLength) {
    case Some((int, previous)) =>
      inputTwo(int).find {
        loopInt =>
          val set = inputTwo(loopInt)
          set.sizeIs < 4 && loopInt != previous
      }.map((_, int))

  }.map(_.get._1).zipWithIndex.map{
    case (value, ind) =>
      value match {
        case 1 => onePosition = (0, ind)
        case 2 => twoPosition = (0, ind)
        case 3 => threePosition = (0, ind)
        case 2026 => twentySixPosition = (0, ind)
        case _ => ()
      }
      (0, ind, value)
  }

  def analyzeList(lazyList: LazyList[(Int, Int, Int)]) = {
    def helper(rest: LazyList[(Int,Int, Int)], build: LazyList[(Int, Int, Int)]): LazyList[(Int, Int, Int)] = {
      rest match {
        case head #:: (tail@ second #:: third #:: _) =>
          val newOne = (inputTwo(second._3) -- Set(head._3, third._3)).head
          inputTwo.updateWith(newOne) {
            case Some(set) => Some(set - second._3)
            case None => None
          }

          val newTuple = (second._1 + 1, second._2, newOne)
          newOne match {
            case 1 => onePosition = (newTuple._1, newTuple._2)
            case 2 => twoPosition = (newTuple._1, newTuple._2)
            case 3 => threePosition = (newTuple._1, newTuple._2)
            case 2026 => twentySixPosition = (newTuple._1, newTuple._2)
            case _ => ()
          }

          helper(tail , newTuple #:: build)
        case head #:: second #:: _ =>
          val newOne = (inputTwo(second._3) -head._3).head
          inputTwo.updateWith(newOne) {
            case Some(set) => Some(set - second._3)
            case None => None
          }
          val newTuple = (second._1 + 1, second._2, newOne)

          newOne match {
            case 1 => onePosition = (newTuple._1, newTuple._2)
            case 2 => twoPosition = (newTuple._1, newTuple._2)
            case 3 => threePosition = (newTuple._1, newTuple._2)
            case 2026 => twentySixPosition = (newTuple._1, newTuple._2)
            case _ => ()
          }

          newTuple #:: build

      }
    }

    lazyList match {
      case head #:: second #:: _ =>
        val newOne = (inputTwo(head._3) -second._3).head
        inputTwo.updateWith(newOne) {
          case Some(set) => Some(set - head._3)
          case None => None
        }
        val newTuple = (head._1 + 1, head._2, newOne)

        newOne match {
          case 1 => onePosition = (newTuple._1, newTuple._2)
          case 2 => twoPosition = (newTuple._1, newTuple._2)
          case 3 => threePosition = (newTuple._1, newTuple._2)
          case 2026 => twentySixPosition = (newTuple._1, newTuple._2)
          case _ => ()
        }

        helper(lazyList, LazyList(newTuple))

    }

  }

  val aTwo = LazyList.iterate(edgeTwo)(analyzeList).take(sideLength )

  val b = aTwo.last.last



  val (ogX1, ogY1) = onePosition
  val (ogX2, ogY2) = twoPosition
  val (ogX3, ogY3) = threePosition

  val (expectedX1, expectedY1) = (47, 30)
  val (expectedX2, expectedY2) = (29, 59)
  val (expectedX3, expectedY3) = (56, 35)



  val (a1, b1) = twentySixPosition

   def transform(tuple: (Int, Int)) = {
     val (a1, b1) = tuple
     (60 -b1 , 66 -a1 )
   }


  println(transform((ogX1, ogY1)))
  println(transform((ogX2, ogY2)))
  println(transform((ogX3, ogY3)))
  val transformed = transform(twentySixPosition)

  Using.resource(new FileOutputStream("outputs/06/2.txt"))(_.write(s"${transformed._1},${transformed._2}".getBytes("UTF8")))


}
