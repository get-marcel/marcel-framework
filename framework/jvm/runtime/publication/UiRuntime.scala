package marcel.runtime.publication

import marcel.server.RevisedBody
import java.nio.charset.StandardCharsets
import scala.util.Using

private[marcel] object UiRuntime:
  val fileName = "ui-runtime.js"
  val servedPath = s"${ShellAsset.Directory}/$fileName"
  val script: RevisedBody = RevisedBody.of(
    Using.resource(
      Option(getClass.getResourceAsStream("/marcel-ui/runtime.js"))
        .getOrElse(
          throw new IllegalStateException("missing framework resource /marcel-ui/runtime.js")
        )
    )(stream => new String(stream.readAllBytes(), StandardCharsets.UTF_8))
  )
  val versionedPath = s"$servedPath?v=${script.revision.value}"
