package pl.belicki.advent.of.code

import java.io.FileOutputStream
import scala.io.Source
import scala.util.Using

object AE extends App {

  trait Command {
    def process(i: Int): Int
  }

  case class Append(d: Int) extends Command {
    override def process(i: Int): Int = i * 10 + d
  }

  case class Multiply(m: Int) extends Command {
    override def process(i: Int): Int = i * m
  }

  case class Divide(d: Int) extends Command {
    override def process(i: Int): Int = i / d
  }

  case class Swap(f: Int, to: Int) extends Command {
    override def process(i: Int): Int = {
      def helper(sum: Int, divisor: Int): Int = {
        if (divisor > i) sum
        else (i % (divisor * 10)) / divisor match {
          case `f` => helper(sum + to * divisor, divisor * 10)
          case other => helper(sum + other * divisor, divisor * 10)
        }
      }

      if (f == 0 && i == 0)
        return to

      helper(0, 1)
    }
  }

  case object Oct extends Command {
    override def process(i: Int): Int = {
      def helper(sum: Int, divisorOct: Int, divisoDec: Int): Int = {
        if (divisorOct > i) sum
        else {
          val digit = i % (divisorOct * 8) / divisorOct
          helper(sum + digit * divisoDec, divisorOct * 8, divisoDec * 10)
        }


      }

      helper(0, 1, 1)
    }
  }

  case object DoNothing extends Command {
    override def process(i: Int): Int = i
  }

  case object Bksp extends Command {
    override def process(i: Int): Int = i / 10
  }


  private val input = Using.resource(Source.fromFile("inputs/05/input.txt"))(_.getLines().next())


  private val swapRegex = """\[(\d)->(\d)]""".r
  private val multiplyRegex = """\[\*(\d)]""".r
  private val appendRegex = """\[(\d)]""".r
  private val divideRegex = """\[/(\d)]""".r

  private val parsedInput = input.split(" ").map {
      case "[oct]" => Oct
      case "[bksp]" => Bksp
      case swapRegex(f, t) => Swap(f.toInt, t.toInt)
      case multiplyRegex(m) => Multiply(m.toInt)
      case appendRegex(d) => Append(d.toInt)
      case divideRegex(d) => Divide(d.toInt)
    }
    .prepended(DoNothing)


  val possibleDigits = parsedInput.length

  def process(i: Int): Int = {
    def helper(sum: Int, divisor: Int): Int = {
      if (divisor > i) sum
      else {
        val digit = i % (divisor * possibleDigits) / divisor

        helper(parsedInput(digit).process(sum), divisor * possibleDigits)
      }
    }

    helper(0, 1)
  }


  // 1
  val allDigits = for {
    i <- 0 until (possibleDigits * possibleDigits * possibleDigits)
  } yield process(i)

  Using.resource(new FileOutputStream("outputs/05/1.txt"))(_.write(allDigits.distinct.sum.toString.getBytes("UTF8")))


  // 2
  private val possibleCommands = parsedInput.toSet - DoNothing


  def allNumbers = {
    def helper(newNumbers: Set[Int], foundNumbers: Set[Int]): Set[Int] = {
      if (newNumbers.isEmpty) foundNumbers
      else {
        val newNewNumbers = newNumbers.flatMap(i => possibleCommands.map(_.process(i))).filter(_ < 10_000) -- foundNumbers
        helper(newNewNumbers, foundNumbers ++ newNewNumbers)
      }
    }

    helper(Set(0), Set.empty)

  }

  Using.resource(new FileOutputStream("outputs/05/2.txt"))(_.write(allNumbers.sum.toString.getBytes("UTF8")))




}
