package com.buzuli.advent.days

import com.buzuli.advent.{AdventContext, AdventDay}

import scala.concurrent.{ExecutionContext, Future}
import scala.language.postfixOps
import scala.util.Try

object day1 extends AdventDay(1) {
  override def puzzles(implicit ec: ExecutionContext): List[AdventContext => Future[String]] = {
    List(puzzle1, puzzle2)
  }

  def puzzle1(context: AdventContext)(implicit ec: ExecutionContext): Future[String] = Future {
    s"${solution1}"
  }

  def puzzle2(context: AdventContext)(implicit ec: ExecutionContext): Future[String] = Future {
    s"${solution2}"
  }

  def solution1: Long = {
    lines
      .flatMap(_.toLongOption)
      .foldLeft[Map[Long, Long]](Map.empty)((acc, value) => acc + (value -> (1L + acc.getOrElse(value, 0L))))
      .toList
      .sortBy(-_._2)
      .take(3)
      .map(_._1)
      .product
  }

  def solution2: Long = {
    lines
      .flatMap(_.toLongOption)
      .foldLeft[Map[Long, Long]](Map.empty)((acc, value) => acc + (value -> (1L + acc.getOrElse(value, 0L))))
      .toList
      .sortBy(_._2)
      .take(3)
      .map(_._1)
      .product
  }
}
