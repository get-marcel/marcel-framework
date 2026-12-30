package marcel.runtime

import marcel.contracts.*

/** When a runtime becomes the app's writer, the one process that writes the canonical log. */
enum Promotion:
  /** Boot promotes the runtime: it runs in its caller's process, or serves with no supervisor. */
  case AtBoot

  /** The runtime refuses writes until something calls [[Runtime.promote]]: a supervisor, or the
    * server once the app answers.
    */
  case OnRequest

/** The runtime still refuses writes after each failure. */
enum PromotionFailure:
  /** The runtime was quiesced before promotion and never admits writes. The canonical log lacks its
    * boot state unless an earlier promote answered [[OutcomeUnknown]].
    */
  case QuiescedBeforePromotion

  /** The runtime was promoted, then quiesced; the canonical log holds its boot state. */
  case Quiesced

  /** The canonical log does not hold the boot state. */
  case NotWritten(cause: Throwable)

  /** The canonical log may hold the boot state; promoting again settles it. */
  case OutcomeUnknown(cause: Throwable)

  /** The canonical log holds the boot state, but the writer failed and the runtime stops. */
  case WriterFailed(cause: Throwable)

  override def toString: String = this match
    case QuiescedBeforePromotion => "the runtime was quiesced before promotion"
    case Quiesced => "the runtime is quiesced"
    case NotWritten(cause) =>
      s"the boot state was not written to the canonical log: ${cause.getMessage}"
    case OutcomeUnknown(cause) =>
      s"the boot state may or may not be in the canonical log: ${cause.getMessage}"
    case WriterFailed(cause) =>
      s"the boot state is canonical, but the writer failed: ${cause.getMessage}"

/** The result of a quiesced runtime's attempt to write again. */
private[marcel] enum WriterResumption:
  case Resumed

  /** A later attempt can succeed. */
  case NotYet

  /** The log holds events of another writer, which only a new boot reads. */
  case LogMovedOn

private[marcel] enum WriterState:
  case AwaitingPromotion, Writer, Quiesced, QuiescedBeforePromotion

  def quiesced: WriterState = this match
    case Writer => Quiesced
    case AwaitingPromotion => QuiescedBeforePromotion
    case Quiesced | QuiescedBeforePromotion => this

  def isQuiesced: Boolean = this match
    case Quiesced | QuiescedBeforePromotion => true
    case AwaitingPromotion | Writer => false

  /** A quiesced runtime keeps its lease alive only while `quiesce` drains queued writes. */
  def shouldRenewLease(isQuiesceDraining: Boolean): Boolean = isQuiesceDraining || !isQuiesced

  def writeRefusal: Option[RuntimeException] = this match
    case Writer => None
    case AwaitingPromotion => Some(Runtime.AwaitingPromotionException)
    case Quiesced | QuiescedBeforePromotion => Some(Runtime.QuiescedException)

  def promotionStatus: PromotionStatus = this match
    case Writer => PromotionStatus.Promoted
    case AwaitingPromotion => PromotionStatus.AwaitingPromotion
    case Quiesced => PromotionStatus.Quiesced
    case QuiescedBeforePromotion => PromotionStatus.QuiescedBeforePromotion
