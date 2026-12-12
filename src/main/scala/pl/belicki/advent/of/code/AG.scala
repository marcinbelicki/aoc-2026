package pl.belicki.advent.of.code


import java.io.FileOutputStream
import scala.annotation.tailrec
import scala.io.Source
import scala.util.Using

object AG extends App {


  trait Instruction {
    def name: String

    def find(found: Map[String, Pos]): Either[Instruction, List[(String, Pos)]]
  }

  case class Pos(x: Int, y: Int) {
    def moveBy(vec: Pos) = Pos(x + vec.x, y + vec.y)

    def middle(pos: Pos) = Pos((x + pos.x) / 2, (y + pos.y) / 2)

    def betweenReverse(pos: Pos) = Pos(x * 2 - pos.x, y * 2 - pos.y)

    override def toString: String = s"$x,$y"
  }

  case class Complex(x: Double, y: Double) {
    def /(double: Double) = Complex(x / double, y / double)

    def *(double: Double) = Complex(x * double, y * double)
  }

  case class ExactPosition(name: String, pos: Pos) extends Instruction {
    override def find(found: Map[String, Pos]): Either[Instruction, List[(String, Pos)]] = Right(List(name -> pos))
  }

  case class Between(name: String, a: String, b: String) extends Instruction {
    override def find(found: Map[String, Pos]): Either[Instruction, List[(String, Pos)]] =
      List(name, a, b).map(found.get) match {
        case Some(_) :: Some(_) :: Some(_) :: Nil => Right(Nil)
        case Some(posName) :: None :: Some(posB) :: Nil =>
          Right(List(a -> Pos(posName.x * 2 - posB.x, posName.y * 2 - posB.y)))
        case Some(posName) :: Some(posA) :: None :: Nil =>
          Right(List(b -> Pos(posName.x * 2 - posA.x, posName.y * 2 - posA.y)))
        case None :: Some(posA) :: Some(posB) :: Nil =>
          Right(List(name -> Pos((posB.x + posA.x) / 2, (posA.y + posB.y) / 2)))
        case _ => Left(this)
      }
  }

  case class From(name: String, a: String, vector: Pos) extends Instruction {
    override def find(found: Map[String, Pos]): Either[Instruction, List[(String, Pos)]] =
      List(name, a).map(found.get) match {
        case Some(_) :: Some(_) :: Nil => Right(Nil)
        case Some(posName) :: None :: Nil => Right(List(a -> Pos(posName.x - vector.x, posName.y - vector.y)))
        case None :: Some(posA) :: Nil => Right(List(name -> Pos(posA.x + vector.x, posA.y + vector.y)))
        case _ => Left(this)
      }
  }


  val input = Using.resource(Source.fromFile("inputs/07/input.txt"))(_.getLines().toList)

  private val exactRegex = """([A-Z]+) is at (\d+),(\d+)""".r
  private val fromRegex = """([A-Z]+) is ([+-]\d+),([+-]\d+) from ([A-Z]+)""".r
  private val betweenRegex = """([A-Z]+) is between ([A-Z]+) and ([A-Z]+)""".r

  val instructions: List[Instruction] = input.map {
    case exactRegex(name, x, y) => ExactPosition(name, Pos(x.toInt, y.toInt))
    case betweenRegex(name, a, b) => Between(name, a, b)
    case fromRegex(name, x, y, a) => From(name, a, Pos(x.toInt, y.toInt))
  }


  case class Component(position: Int, value: Double)

  case class Equation(components: List[Component], constant: Complex)


  def inputToArray(input: List[String]) = {
    def helper(input: List[String], variablesMap: Map[String, Int], maxPosition: Int, components: List[Equation]): (Map[String, Int], Int, List[Equation]) = {
      def getVariablePosition(name: String, thisMaxPosition: Int = maxPosition) = variablesMap.get(name) match {
        case Some(position) => (position, thisMaxPosition)
        case None => (thisMaxPosition, thisMaxPosition + 1)
      }

      input match {
        case exactRegex(name, x, y) :: tail =>
          val (namePosition, newMax) = getVariablePosition(name)
          helper(tail, variablesMap + (name -> namePosition), newMax, Equation(List(Component(namePosition, 1)), Complex(x.toDouble, y.toDouble)) :: components)
        case betweenRegex(name, a, b) :: tail =>
          val (namePosition, newMax) = getVariablePosition(name)
          val (aPosition, aMax) = getVariablePosition(a, newMax)
          val (bPosition, bMax) = getVariablePosition(b, aMax) // decide if this is ok
          helper(
            tail,
            variablesMap ++ List(name -> namePosition, a -> aPosition, b -> bPosition),
            bMax,
            Equation(List(Component(namePosition, 2), Component(aPosition, -1), Component(bPosition, -1)), Complex(0, 0)) :: components
          )

        case fromRegex(name, x, y, a) :: tail => From(name, a, Pos(x.toInt, y.toInt))
          val (namePosition, newMax) = getVariablePosition(name)
          val (aPosition, aMax) = getVariablePosition(a, newMax)

          helper(
            tail,
            variablesMap ++ List(name -> namePosition, a -> aPosition),
            aMax,
            Equation(List(Component(namePosition, 1), Component(aPosition, -1)), Complex(x.toDouble, y.toDouble)) :: components
          )
        case _ => (variablesMap, maxPosition, components)
      }
    }

    helper(input, Map.empty, 0, Nil)
  }

  val (variablesMap, maxPosition, equations) = inputToArray(input)







  //  def simplify(inputMapped: List[Instruction], theSameAliasAgg: Map[String, String]): (List[Instruction], Map[String, String]) = {
  //    val theSameAlias = {
  //      inputMapped.collect {
  //          case from: From => from
  //        }.groupMap(a => (a.name, a.vector))(_.a)
  //        .flatMap {
  //          case (_, head :: tail) => tail.map(_ -> head)
  //        } ++ inputMapped.collect {
  //          case from: From => from
  //        }.groupMap(a => (a.a, a.vector))(_.name)
  //
  //        .flatMap {
  //          case (_, head :: tail) => tail.map(_ -> head)
  //        } ++ inputMapped.collect {
  //          case from: Between => from
  //        }.groupMap(a => (a.name, a.b))(_.a)
  //        .flatMap {
  //          case (_, head :: tail) => tail.map(_ -> head)
  //        } ++ inputMapped.collect {
  //          case from: Between => from
  //        }.groupMap(a => (a.a, a.b))(_.name)
  //        .flatMap {
  //          case (_, head :: tail) => tail.map(_ -> head)
  //        } ++ inputMapped.collect {
  //          case from: Between => from
  //        }.groupMap(a => (a.a, a.name))(_.b)
  //        .flatMap {
  //          case (_, head :: tail) => tail.map(_ -> head)
  //        }
  //    }.withDefault(identity)
  //
  //    if (theSameAlias.isEmpty) (inputMapped, theSameAliasAgg)
  //    else simplify(inputMapped.map {
  //      case From(name, a, vector) => From(theSameAlias(name), theSameAlias(a), vector)
  //      case Between(name, a, b) => Between(theSameAlias(name), theSameAlias(a), theSameAlias(b))
  //      case ExactPosition(a, pos) => ExactPosition(theSameAlias(a), pos)
  //      case other => other
  //    }.distinct, theSameAlias ++ theSameAliasAgg)
  //  }
  //
  //  val simplified = simplify(inputMapped)
  //
  //  val (other, known) = simplified.partitionMap {
  //    case ExactPosition(name, pos) => Right(name -> pos)
  //    case other => Left(other)
  //  }
  //
  //
  //  val knownMap = known.toMap
  //  val otherMap = other
  //    .flatMap {
  //      case original@From(name, a, vector) =>
  //        if (name == "BDVK" || a == "BDVK") {
  //          println("A")
  //        }
  //        List(From(a, name, Pos(-vector.x, -vector.y)), original)
  //      case original@Between(name, a, b) => List(BetweenReverse(a, name, b), BetweenReverse(b, name, a), original)
  //      case other => List(other)
  //    }
  //    .groupBy(_.name)
  //
  //
  //  @tailrec
  //  def search(searched: List[List[Instruction]], known: Map[String, Pos]): Pos = {
  //
  //    searched match {
  //      case List(Between(_, a, b)) :: Nil =>
  //        List(a, b).partitionMap(x => known.get(x).toRight(x)) match {
  //          case (_, List(posA, posB)) => posA middle posB
  //          case (other, _) => search(other.flatMap(otherMap.get).flatten :: searched, known)
  //        }
  //
  //      case List(From(_, a, vec)) :: Nil =>
  //        known.get(a) match {
  //          case Some(pos) => pos moveBy vec
  //          case None => search(otherMap.get(a).toList.flatten :: searched, known)
  //        }
  //      case List(ExactPosition(_, pos)) :: Nil => pos
  //      case List(BetweenReverse(_, middle, b)) :: Nil =>
  //
  //        List(middle, b).partitionMap(x => known.get(x).toRight(x)) match {
  //          case (_, List(posMiddle, posB)) => posMiddle betweenReverse posB
  //          case (other, _) => search(other.flatMap(otherMap.get).flatten :: searched, known)
  //        }
  //      case head :: tail =>
  //        val (toSearch, found) = head.partitionMap {
  //          case From(name, a, vec) =>
  //            known.get(a) match {
  //              case Some(pos) => Right(name -> pos.moveBy(vec))
  //              case None => Left(otherMap.get(a).toList.map(_.filterNot {
  //                case From(`a`, `name`, _) =>
  //                  true
  //                case other => false
  //              }))
  //            }
  //          case Between(name, a, b) =>
  //            List(a, b).partitionMap(x => known.get(x).toRight(x)) match {
  //              case (_, List(posA, posB)) => Right(name -> posA.middle(posB))
  //              case (other, _) => Left(other.flatMap(otherMap.get).map(_.filterNot {
  //                case Between(`b`, `name`, _) => true
  //                case Between(`a`, `name`, _) => true
  //                case Between(`a`, _, `name`) => true
  //                case Between(`b`, _, `name`) => true
  //                case BetweenReverse(`b`, `name`, _) => true
  //                case BetweenReverse(`a`, `name`, _) => true
  //                case BetweenReverse(`b`, _, `name`) => true
  //                case BetweenReverse(`a`, _, `name`) => true
  //                case _ => false
  //              }))
  //            }
  //          case BetweenReverse(name, middle, b) =>
  //            List(middle, b).partitionMap(x => known.get(x).toRight(x)) match {
  //              case (_, List(posMiddle, posB)) => Right(name -> posMiddle.betweenReverse(posB))
  //              case (other, _) =>
  //
  //                Left(other.flatMap(otherMap.get).map(_.filterNot{
  //                  case Between(`b`, `name`, _) => true
  //                  case Between(`middle`, `name`, _) => true
  //                  case Between(`middle`, _, `name`) => true
  //                  case Between(`b`, _, `name`) => true
  //                  case BetweenReverse(`b`, `name`, _) => true
  //                  case BetweenReverse(`middle`, `name`, _) => true
  //                  case BetweenReverse(`b`, _, `name`) => true
  //                  case BetweenReverse(`middle`, _, `name`) => true
  //                  case _ => false
  //                }))
  //            }
  //        }
  //
  //        val leftToSearch = toSearch.flatten.flatten
  //        val foundMap = found.toMap
  //        val searchNotNeeded = head.toSet
  //        println(searchNotNeeded.size)
  //        if (foundMap.contains("X")) println("AAAAAAAAAAAAAAAAAAA")
  //        if (foundMap.nonEmpty) println(foundMap)
  //        if (leftToSearch.isEmpty) search(tail, known ++ foundMap)
  //        else search(leftToSearch.distinct.filterNot(a => foundMap.contains(a.name)).filterNot(searchNotNeeded) :: head.filterNot(a => foundMap.contains(a.name)).distinct :: searched, known ++ foundMap)
  //
  //    }
  //
  //  }
  //
  //  //  val result = search(List(otherMap("SHOVEL" )), knownMap)
  //
  //  // 1
  //  //  Using.resource(new FileOutputStream("outputs/07/1.txt"))(_.write(result.toString.getBytes("UTF8")))
  //
  //
  //  val result2 = search(List(otherMap("X")), knownMap)
  //
  //  // 2
  //  Using.resource(new FileOutputStream("outputs/07/2.txt"))(_.write(result2.toString.getBytes("UTF8")))


}


