package com.github.unthingable

import com.bitwig.extension.controller.api.ControllerHost
import java.lang.reflect.{InvocationHandler, Method, Proxy}
import org.specs2.mutable.SpecificationWithJUnit

class MonsterJamLifecycleTest extends SpecificationWithJUnit:
  "Extension shutdown" should {
    "complete when verbose logging did not create a printer" in {
      var exitNotifications = 0
      val handler = new InvocationHandler:
        override def invoke(proxy: Object, method: Method, args: Array[Object]): Object =
          if method.getName == "showPopupNotification" then exitNotifications += 1
          null
      val host = Proxy.newProxyInstance(getClass.getClassLoader, Array(classOf[ControllerHost]), handler)
        .asInstanceOf[ControllerHost]
      val extension = new MonsterJamExtension(null, host)
      extension.exit()
      exitNotifications must equalTo(1)
    }
  }
