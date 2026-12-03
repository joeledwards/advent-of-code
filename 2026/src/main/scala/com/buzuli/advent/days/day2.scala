package com.buzuli.advent.days

import com.buzuli.advent.{AdventContext, AdventDay}

import scala.concurrent.{ExecutionContext, Future}
import scala.language.postfixOps

object day2 extends AdventDay(2) {
  override def puzzles(implicit ec: ExecutionContext): List[AdventContext => Future[String]] = {
    List(puzzle1, puzzle2)
  }

  def puzzle1(context: AdventContext)(implicit ec: ExecutionContext): Future[String] = Future {
    s"${solution1}"
  }

  def puzzle2(context: AdventContext)(implicit ec: ExecutionContext): Future[String] = Future {
    s"${solution2}"
  }

  def colorToOffset(char: Char): Option[Long] = char match {
    case 'r' => Some(0L)
    case 'o' => Some(1L)
    case 'y' => Some(2L)
    case 'g' => Some(3L)
    case 'b' => Some(4L)
    case 'v' => Some(5L)
    case _ => None
  }

  def solution1: Long = {
    lines
      .flatMap(_.toSeq)
      .flatMap(colorToOffset)
      .foldLeft[(Long, Long)]((0L, 0L))({ (acc, nextOffset) =>
        val (sum, offset) = acc
        val adjustment = nextOffset - offset match {
          case 0 => 6
          case x if x > 0 => x
          case x if x < 0 => 6 + x
        }
        (sum + adjustment, nextOffset)
      })
      ._1
  }

  def solution2: Long = {
    val offsetCountMap: Map[Long, Long] = lines
      .flatMap(_.toList)
      .flatMap(colorToOffset)
      .foldLeft(Map.empty[Long, Long])((acc, offset) => acc + (offset -> (acc.getOrElse(offset, 0L) + 1L)))

    List[Long](0,5,4,3,2,1)
      .foldLeft((0L, 0L))({ (acc, offset) =>
        val (sum, priorOffset) = acc
        offsetCountMap.get(offset) match {
          case None | Some(0L) => sum -> priorOffset
          case Some(offsetCount) => {
            val baseAdjustment = offset - priorOffset match {
              case 0 => 6
              case x if x > 0 => x
              case x if x < 0 => 6 + x
            }
            val additional = baseAdjustment + ((offsetCount - 1) * 6)
            (sum + additional) -> offset
          }
        }
      })
      ._1
  }
}
