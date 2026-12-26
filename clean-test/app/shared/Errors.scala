package app

/** Catalog of every `OperationError` produced by this app.
  *
  * Keep framework errors in the framework. Messages come from [[Copy]]; pass runtime values through
  * `Message` arguments rather than interpolation, which would persist one language and formatting.
  */
object Errors
