package marcel.test

import marcel.effects.*

trait ProbeSender:
  def send_!(message: String)(using NonIdempotentWriteEffect): Either[PortFailure[Nothing], String]

final case class ProbePorts(probeSender: ProbeSender)
