package marcel.page

import marcel.forms.ValidationError

// A silent error only describes its field: another field shows the message.
private[marcel] final case class FieldFeedback(
    spoken: List[ValidationError],
    silent: List[ValidationError]
):
  def all: List[ValidationError] = spoken ++ silent
