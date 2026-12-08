package com.github.unthingable.util

class Printer(printFun: String => Unit, schedule: (Runnable, Long) => Unit, now: () => Long = () => System.nanoTime()):
  private val delayNanos = 100000000L
  private var deadline = 0L
  private var pending = false
  private var stopped = false

  def println(s: String): Unit = synchronized {
    if stopped then return
    printFun(s)
    deadline = now() + delayNanos
    if !pending then
      pending = true
      schedule(() => fire(), 100L)
  }

  private def fire(): Unit = synchronized {
    if stopped then pending = false
    else
      val remaining = deadline - now()
      if remaining > 0 then
        schedule(() => fire(), (remaining + 999999L) / 1000000L)
      else
        pending = false
        printFun("")
  }

  def stop(): Unit = synchronized {
    stopped = true
  }
