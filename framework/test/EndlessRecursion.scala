package marcel.test

/** App code with a bug that ends in a `StackOverflowError`. */
object EndlessRecursion:
  def depth(level: Int): Int = if level < 0 then level else 1 + depth(level + 1)
