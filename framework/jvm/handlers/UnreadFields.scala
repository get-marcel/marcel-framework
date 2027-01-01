package marcel.handlers

import io.circe.Json

private[marcel] object UnreadFields:
  // An item found in none of these counts as lost, so the page reloads.
  private val SearchedItems = 200

  // A null carries nothing to lose, and a list may come back in another order.
  def firstIn(sent: Json, read: Json): Option[String] =
    firstLost("", sent, read, isReorderable = true)

  private def firstLost(
      path: String,
      sent: Json,
      read: Json,
      isReorderable: Boolean
  ): Option[String] =
    (sent.asObject, read.asObject, sent.asArray, read.asArray) match
      case (Some(sentFields), Some(readFields), _, _) =>
        sentFields.toIterable.iterator
          .filterNot((_, value) => value.isNull)
          .flatMap { (name, value) =>
            val field = if path.isEmpty then name else s"$path.$name"
            readFields(name).fold(Some(field))(firstLost(field, value, _, isReorderable))
          }
          .nextOption()
      case (_, _, Some(sentItems), Some(readItems)) =>
        sentItems.iterator.zipWithIndex
          .flatMap { (item, index) =>
            val at = s"$path[$index]"
            def isElsewhere = isReorderable && readItems.iterator
              .take(SearchedItems)
              .exists(firstLost(at, item, _, isReorderable = false).isEmpty)
            readItems
              .lift(index)
              .fold(Some(at))(firstLost(at, item, _, isReorderable))
              .filterNot(_ => isElsewhere)
          }
          .nextOption()
      case _ => None
