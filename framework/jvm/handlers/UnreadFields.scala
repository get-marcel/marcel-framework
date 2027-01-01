package marcel.handlers

import io.circe.Json

private[marcel] object UnreadFields:
  /** The paths in `sent` whose values `read`, what the decoded arguments encode to, no longer has.
    * A null carries nothing to lose, and a list may come back in another order.
    */
  def of(sent: Json, read: Json): List[String] = lost("", sent, read)

  private def lost(path: String, sent: Json, read: Json): List[String] =
    (sent.asObject, read.asObject, sent.asArray, read.asArray) match
      case (Some(sentFields), Some(readFields), _, _) =>
        sentFields.toList.filterNot(_._2.isNull).flatMap { (name, value) =>
          val field = if path.isEmpty then name else s"$path.$name"
          readFields(name).fold(List(field))(lost(field, value, _))
        }
      case (_, _, Some(sentItems), Some(readItems)) =>
        sentItems.toList.zipWithIndex.flatMap { (item, index) =>
          val at = s"$path[$index]"
          val inPlace = readItems.lift(index).map(lost(at, item, _))
          if inPlace.contains(Nil) || readItems.exists(lost(at, item, _).isEmpty) then Nil
          else inPlace.getOrElse(List(at))
        }
      case _ => Nil
