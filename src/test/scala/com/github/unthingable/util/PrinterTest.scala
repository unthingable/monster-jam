package com.github.unthingable.util

import org.specs2.mutable.SpecificationWithJUnit
import scala.collection.mutable.ArrayBuffer

class PrinterTest extends SpecificationWithJUnit:
  "Printer" should {
    "print immediately and only separate the latest burst" in {
      val output = ArrayBuffer.empty[String]
      val scheduled = ArrayBuffer.empty[(Runnable, Long)]
      var time = 0L
      val printer = new Printer(s => { output += s; () }, (task, delay) => { scheduled += ((task, delay)); () }, () => time)

      printer.println("one")
      time = 40000000L
      printer.println("two")
      time = 100000000L
      scheduled(0)._1.run()
      val beforeLatest = output.toList
      time = 140000000L
      scheduled(1)._1.run()

      (beforeLatest must equalTo(List("one", "two"))) and
        (output.toList must equalTo(List("one", "two", ""))) and
        (scheduled.map(_._2).toList must equalTo(List(100L, 40L)))
    }

    "suppress pending callbacks after stopping" in {
      val output = ArrayBuffer.empty[String]
      val scheduled = ArrayBuffer.empty[Runnable]
      val printer = new Printer(s => { output += s; () }, (task, _) => { scheduled += task; () })
      printer.println("one")
      printer.stop()
      scheduled.head.run()
      printer.println("after stop")
      output.toList must equalTo(List("one"))
    }

    "keep at most one task pending during a logging burst" in {
      val scheduled = ArrayBuffer.empty[(Runnable, Long)]
      var time = 0L
      val printer = new Printer(_ => (), (task, delay) => { scheduled += ((task, delay)); () }, () => time)
      for i <- 1 to 10000 do
        time = i.toLong * 1000L
        printer.println("message")
      scheduled.size must equalTo(1)
    }
  }
