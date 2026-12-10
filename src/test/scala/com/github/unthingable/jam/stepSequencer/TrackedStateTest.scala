package com.github.unthingable.jam.stepSequencer

import com.bitwig.extension.callback.StringValueChangedCallback
import com.bitwig.extension.controller.api.*
import com.github.unthingable.{MonsterJamExt, Util}
import com.github.unthingable.framework.binding.Binding
import com.github.unthingable.framework.mode.SimpleModeLayer
import com.github.unthingable.jam.{TrackId, TrackTracker}
import com.github.unthingable.jam.stepSequencer.state.SeqState
import org.specs2.mutable.SpecificationWithJUnit

import java.lang.reflect.{InvocationHandler, Method, Proxy}
import scala.collection.mutable.ArrayBuffer

class TrackedStateTest extends SpecificationWithJUnit:
  private class Fixture:
    val trackId = TrackId("track-a")
    val saved = SeqState.empty(Some(trackId)).copy(scaleIdx = 2)
    var setting = Util.serialize(Seq(trackId -> saved))
    var trackObserver: StringValueChangedCallback = null
    var projectObserver: StringValueChangedCallback = null
    val tasks = ArrayBuffer.empty[Runnable]
    val writes = ArrayBuffer.empty[String]

    def proxy[A](clazz: Class[A])(f: (Method, Array[Object]) => Object): A =
      Proxy.newProxyInstance(getClass.getClassLoader, Array(clazz), new InvocationHandler:
        override def invoke(instance: Object, method: Method, args: Array[Object]): Object =
          f(method, Option(args).getOrElse(Array.empty[Object]))
      ).asInstanceOf[A]

    val trackIdValue = proxy(classOf[StringValue]) { (method, args) =>
      if method.getName == "addValueObserver" then trackObserver = args(0).asInstanceOf[StringValueChangedCallback]
      null
    }
    val cursor = proxy(classOf[CursorTrack]) { (method, _) =>
      if method.getName == "channelId" then trackIdValue
      else if method.getName == "position" then throw new AssertionError("track position must not be needed to resolve the ID")
      else null
    }
    val settingValue = proxy(classOf[SettableStringValue]) { (method, args) =>
      method.getName match
        case "get" => setting
        case "set" =>
          setting = args(0).asInstanceOf[String]
          writes += setting
          null
        case _ => null
    }
    val projectName = proxy(classOf[StringValue]) { (method, args) =>
      if method.getName == "addValueObserver" then projectObserver = args(0).asInstanceOf[StringValueChangedCallback]
      null
    }
    val app = proxy(classOf[Application]) { (method, _) =>
      if method.getName == "projectName" then projectName else null
    }
    val host = proxy(classOf[ControllerHost]) { (method, args) =>
      if method.getName == "scheduleTask" then tasks += args(0).asInstanceOf[Runnable]
      null
    }
    given MonsterJamExt = MonsterJamExt(host, null, null, None, null, cursor, null, null, null, app, null, null)
    given TrackTracker = null
    val layer: SimpleModeLayer & TrackedState = new SimpleModeLayer("test") with TrackedState(cursor, settingValue):
      override def modeBindings: Seq[Binding[?, ?, ?]] = Seq.empty
      override def onSeqState(oldSt: SeqState, newSt: SeqState): Unit = ()

    def runTasks(): Unit =
      val pending = tasks.toVector
      tasks.clear()
      pending.foreach(_.run())

  "Tracked sequencer state" should {
    "restore the saved track when its ID arrives after project data" in {
      val f = new Fixture
      f.projectObserver.valueChanged("saved project")
      f.runTasks()
      val before = f.layer.ts.tid
      f.trackObserver.valueChanged(f.trackId.value)
      (before must beNone) and (f.layer.ts.tid must beSome(f.trackId)) and
        (f.layer.ts.scaleIdx must equalTo(2))
    }

    "restore the saved track when its ID arrives before project data" in {
      val f = new Fixture
      f.trackObserver.valueChanged(f.trackId.value)
      f.projectObserver.valueChanged("saved project")
      f.runTasks()
      (f.layer.ts.tid must beSome(f.trackId)) and (f.layer.ts.scaleIdx must equalTo(2))
    }

    "allow settings to be changed and saved on a new track" in {
      val f = new Fixture
      val newId = TrackId("track-b")
      f.trackObserver.valueChanged(newId.value)
      f.layer.setState(f.layer.ts.copy(scaleIdx = 1))
      val stored = Util.deserialize[Seq[(TrackId, SeqState)]](f.writes.last).toOption.get
      (f.layer.ts.scaleIdx must equalTo(1)) and
        (stored.find(_._1 == newId).map(_._2.scaleIdx) must beSome(1))
    }
  }
