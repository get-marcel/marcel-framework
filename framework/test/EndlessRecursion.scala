package marcel.test

object EndlessRecursion:
  def depth(level: Int): Int = if level < 0 then level else 1 + depth(level + 1)
