package marcel.test

import io.circe.Json

/** `levels` arrays inside each other. */
def nestedArrays(levels: Int): Json =
  Iterator.iterate(Json.arr())(Json.arr(_)).drop(levels - 1).next()

def nestedObjects(levels: Int): Json =
  Iterator.iterate(Json.obj())(inner => Json.obj("a" -> inner)).drop(levels - 1).next()

/** Runs `body` with the 1 MB of stack that a thread of an app has; the JVM of the tests gives more.
  */
def onAppStack[A](body: => A): A =
  val result = new java.util.concurrent.FutureTask[A](() => body)
  val thread = Thread(null, result, "app-stack", 1024L * 1024)
  thread.start()
  result.get()
