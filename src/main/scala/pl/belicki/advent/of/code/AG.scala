package pl.belicki.advent.of.code


import java.io.FileOutputStream
import java.time.Duration
import java.time.temporal.ChronoUnit
import scala.io.Source
import scala.util.Using

object AG extends App {


  case class Complex(x: Int, y: Int) {
    def *(int: Int) = Complex(x * int, y * int)

    def /(int: Int) = Complex(x / int, y / int)

    def +(complex: Complex) = Complex(x + complex.x, y + complex.y)

    override def toString: String = s"$x,$y"
  }

  val input = Using.resource(Source.fromFile("inputs/07/input.txt"))(_.getLines().toList)

  private val exactRegex = """([A-Z]+) is at (\d+),(\d+)""".r
  private val fromRegex = """([A-Z]+) is ([+-]\d+),([+-]\d+) from ([A-Z]+)""".r
  private val betweenRegex = """([A-Z]+) is between ([A-Z]+) and ([A-Z]+)""".r


  case class Component(position: Int, value: Int)

  case class Equation(components: Map[Int, Int], constant: Complex, index: Int) {
    def +(equation: Equation) = {
      Equation(
        equation.components.keySet.foldLeft(components) {
          case (map, key) =>
            map.updatedWith(key) {
              case Some(existingValue) =>
                val result = equation.components(key) + existingValue
                Option.unless(result == 0)(result)
              case None => Some(equation.components(key))
            }
        },
        constant + equation.constant,
        index
      )
    }

    def *(i: Int) = {
      Equation(
        components.view.mapValues(_ * i).toMap,
        constant * i,
        index
      )
    }
  }


  def inputToArray(input: List[String]) = {
    val eqIndexIterator = Iterator.from(0)

    def helper(input: List[String], variablesMap: Map[String, Int], maxPosition: Int, components: List[Equation]): (Map[String, Int], Int, List[Equation]) = {
      def getVariablePosition(name: String, thisMaxPosition: Int = maxPosition) = variablesMap.get(name) match {
        case Some(position) => (position, thisMaxPosition)
        case None => (thisMaxPosition, thisMaxPosition + 1)
      }

      input match {
        case exactRegex(name, x, y) :: tail =>
          val (namePosition, newMax) = getVariablePosition(name)
          helper(tail, variablesMap + (name -> namePosition), newMax, Equation(Map(namePosition -> 1), Complex(x.toInt, y.toInt), eqIndexIterator.next()) :: components)
        case betweenRegex(name, a, b) :: tail =>
          val (namePosition, newMax) = getVariablePosition(name)
          val (aPosition, aMax) = getVariablePosition(a, newMax)
          val (bPosition, bMax) = getVariablePosition(b, aMax) // decide if this is ok
          helper(
            tail,
            variablesMap ++ List(name -> namePosition, a -> aPosition, b -> bPosition),
            bMax,
            Equation(Map(namePosition -> 2, aPosition -> -1, bPosition -> -1), Complex(0, 0), eqIndexIterator.next()) :: components
          )

        case fromRegex(name, x, y, a) :: tail =>
          val (namePosition, newMax) = getVariablePosition(name)
          val (aPosition, aMax) = getVariablePosition(a, newMax)

          helper(
            tail,
            variablesMap ++ List(name -> namePosition, a -> aPosition),
            aMax,
            Equation(Map(namePosition -> 1, aPosition -> -1), Complex(x.toInt, y.toInt), eqIndexIterator.next()) :: components
          )
        case _ => (variablesMap, maxPosition, components)
      }
    }

    helper(input, Map.empty, 0, Nil)
  }

  val (variablesMap, _, equations) = inputToArray(input)

  val equationMap: Map[Int, Set[Equation]] = equations.flatMap {
    equation => equation.components.keys.map(_ -> equation)
  }.groupMap(_._1)(_._2).view.mapValues(_.toSet).toMap.withDefaultValue(Set.empty[Equation])

  def gcd(a: Int, b: Int): Int = {
    if (b == 0) a
    else gcd(b, a % b)
  }

  def tryToSolve(position: Int): Complex = {
    val equation = equationMap(position).head

    def solveRecursively(equation: Equation, foundEquations: Set[Int]): Complex = {
      println(equation)
      val searchedVars = equation.components.keySet - position
      if (searchedVars.isEmpty) return equation.constant / equation.components(position)
      val equations = searchedVars.flatMap(equationMap).filterNot(a => foundEquations.contains(a.index)).filter(_.components.keySet.forall(i => searchedVars(i) || equationMap(i).sizeIs >= 2))
      val newEquation = equations.foldLeft(equation) {
        case (equation1, equation2) =>
          val commonComponent = equation1.components.keySet.intersect(equation2.components.keySet).head
          val originalSearchedVarCoeff = equation1.components(commonComponent)
          val otherSearchedVarCoeff = equation2.components(commonComponent)
          val foundGcd = gcd(originalSearchedVarCoeff.abs, otherSearchedVarCoeff.abs)
          val multiplierOriginal = otherSearchedVarCoeff.abs / foundGcd
          val multiplierOther = if (originalSearchedVarCoeff * otherSearchedVarCoeff > 0) -(originalSearchedVarCoeff.abs / foundGcd)
          else originalSearchedVarCoeff.abs / foundGcd
          (equation1 * multiplierOriginal) + (equation2 * multiplierOther)
      }

      solveRecursively(newEquation, foundEquations ++ equations.map(_.index))

    }

    solveRecursively(equation, foundEquations = Set(equation.index))
  }

  def tryToSolve(name: String): Complex = tryToSolve(variablesMap(name))

  // 1
  Using.resource(new FileOutputStream("outputs/07/1.txt"))(_.write(tryToSolve("SHOVEL").toString.getBytes("UTF8")))

   2
//  Using.resource(new FileOutputStream("outputs/07/2.txt"))(_.write(tryToSolve("X").toString.getBytes("UTF8")))

}


