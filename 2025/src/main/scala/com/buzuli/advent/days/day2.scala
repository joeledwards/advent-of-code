package com.buzuli.advent.days

import com.buzuli.advent.{AdventContext, AdventDay}

import scala.concurrent.{ExecutionContext, Future}
import scala.language.postfixOps

object day2 extends AdventDay(2) {
  override def puzzles(implicit ec: ExecutionContext): List[AdventContext => Future[String]] = {
    List(puzzle1, puzzle2)
  }

  def puzzle1(context: AdventContext)(implicit ec: ExecutionContext): Future[String] = Future {
    s"${doubledUp}"
  }

  def puzzle2(context: AdventContext)(implicit ec: ExecutionContext): Future[String] = Future {
    s"${s2}"
  }

  def doubledUp: Long = {
    lines
      .flatMap(_.split(","))
      .flatMap({
        case s"0$min-$max" => Nil
        case s"$min-0$max" => Nil
        case s"$min-$max" => List(Range.inclusive(min.toInt, max.toInt, 1))
        case _ => Nil
      })
      .flatMap(r => r.foldLeft(0L)({ (acc, v) =>
        if (v % 2 != 0) {
          acc
        } else {
          val vs = v.toString
          val pivot = vs.length / 2
          val (head, tail) = vs.splitAt(pivot)
          if (head == tail) {
            acc + v
          } else {
            acc
          }
        }
      }))
  }

  def s2: Long = 0L
}
