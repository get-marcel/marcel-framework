package marcel.test

import marcel.handlers.*

/** The evaluator of an app that declares no live query. */
object NoLiveQueries:
  val evaluator: LiveQueryEvaluator = (_, _, _) => Left(LiveQueryFault.UnknownQuery)
