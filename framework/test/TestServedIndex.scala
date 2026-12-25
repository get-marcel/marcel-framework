package marcel.test

import marcel.runtime.publication.ServedIndex
import marcel.server.AppPublicUrl

import java.nio.file.Path

/** What route tests serve for `GET /`: the web dir's own `index.html`, based at `/`. */
object TestServedIndex:
  def of(webDir: Path): ServedIndex = ServedIndex.Source(webDir, AppPublicUrl.forScenarios)
