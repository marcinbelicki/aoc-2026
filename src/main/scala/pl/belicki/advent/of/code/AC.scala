package pl.belicki.advent.of.code

import java.io.FileOutputStream
import scala.io.Source
import scala.util.Using

object AC extends App {
  private val input = Using.resource(Source.fromFile("inputs/03/input.txt"))(_.mkString)

  case class Pos(x: Int, y: Int) {
    def goEast(n: Int = 1) = Pos(x + n, y)

    def goEastSouth = Pos(x + 1, y + 1)
  }

  case class Image(width: Int, height: Int, bitSet: java.util.BitSet) {
    def get(pos: Pos): Boolean =
      bitSet.get(pos.y * width + pos.x)

    def isInside(pos: Pos) = {
      pos.x < width && pos.y < height && pos.x >= 0 && pos.y >= 0
    }

    def nextPos(pos: Pos) = {
      val goEast = pos.goEast()
      if (isInside(goEast)) goEast
      else Pos(0, pos.y + 1)
    }


    def getNextSet(pos: Pos) =
      Option.when(pos.x < width && pos.y < height) {
        bitSet.nextSetBit(pos.y * width + pos.x)
      }.flatMap {
        case -1 => None
        case nextSetBit => Some(Pos(nextSetBit % width, nextSetBit / width))
      }

    def checkEachSquare(originalPos: Pos) = {
      LazyList.iterate(originalPos.goEastSouth)(_.goEastSouth)
        .takeWhile(isInside)
        .count {
          pos =>
            get(pos) && get(Pos(originalPos.x, pos.y)) && get(Pos(pos.x, originalPos.y))
        }
    }


    def checkEachRotatedSquare(originalPos: Pos) = {
      val list = for {
        x <- originalPos.x  until width
        y <- (originalPos.y+ 1)  until height
        pos = Pos(x, y)
//        if pos != originalPos
        if isInside(pos) && get(pos)
        x1 = (originalPos.x + pos.x + 1 + originalPos.y - pos.y)
        y1 = (originalPos.y + pos.y + 1 + pos.x - originalPos.x)
        x2 = (originalPos.x + pos.x + 1 + pos.y - originalPos.y)
        y2 = (originalPos.y + pos.y + 1 + originalPos.x - pos.x)
        if (List(x1, y1, x2, y2).forall(coor => coor >= 0 && (coor % 2) == 1))
        pos1 = Pos(x1 / 2, y1/ 2)
        pos2 = Pos(x2 / 2, y2 / 2)

        if isInside(pos1) && get(pos1) && isInside(pos2) && get(pos2)

      } yield ()

      list.size
    }

    def checkTheSquares = {
      LazyList.iterate(getNextSet(Pos(0, 0))) {
        case Some(next) => getNextSet(nextPos(next))
        case None => None
      }.takeWhile(_.nonEmpty).map(_.get).map(checkEachSquare).sum
    }

    def checkTheRotatedSquares = {
      LazyList.iterate(getNextSet(Pos(0, 0))) {
        case Some(next) => getNextSet(nextPos(next))
        case None => None
      }.takeWhile(_.nonEmpty).map(_.get).map(checkEachRotatedSquare).sum
    }
  }

  def inputToImage(input: String) = {
    val lines@head :: _ = input.linesIterator.toList
    val bitSet = new java.util.BitSet()

    for {
      ('#', i) <- lines.flatten.zipWithIndex
    } bitSet.set(i)

    Image(head.length, lines.length, bitSet)
  }

  val image = inputToImage(input)

  // 1
  Using.resource(new FileOutputStream("outputs/03/1.txt"))(_.write(image.checkTheSquares.toString.getBytes("UTF8")))

  // 2

  Using.resource(new FileOutputStream("outputs/03/2.txt"))(_.write(image.checkTheRotatedSquares.toString.getBytes("UTF8")))


}
