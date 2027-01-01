package marcel.server

import marcel.core.Exp
import java.nio.file.{Files, Path}

private[marcel] object ExpSwitch:
  def start(): Unit =
    sys.props.get("exp.bits").foreach(text => Exp.bits = text.toInt)
    sys.props.get("exp.file").foreach { name =>
      val file = Path.of(name)
      val watcher = Thread(() =>
        while true do
          try Exp.bits = Files.readString(file).trim.toInt
          catch case _: Exception => ()
          Thread.sleep(200)
      )
      watcher.setDaemon(true)
      watcher.start()
    }
