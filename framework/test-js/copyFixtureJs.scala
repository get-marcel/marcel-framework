package app

import marcel.i18n.*

import java.time.YearMonth

// `copy` expands only inside a manifest, so each platform's suite has its own.
enum JsBookingStatus:
  case Pending, AwaitingPayment, Confirmed

case class Schema()

object Copy:
  val save = copy("Save")
  val cancel = copy("Cancel")
  val greeting = copy("Hello, {name}!")
  val bookingCount = plural(one = "{n} booking", other = "{n} bookings")
  val tableCount = plural(one = "{n} table", other = "{n} tables")
  val bookingsAt = plural(one = "{n} booking at {where}", other = "{n} bookings at {where}")
  val reviewMonth = copy("Review: {period}", "period" -> param[YearMonth](DateFormat.MonthYear))
  val subjectReview = copy(
    "Review {subject} in {period}",
    "subject" -> param[String],
    "period" -> param[YearMonth](DateFormat.MonthYear)
  )

  given jsBookingStatus: EnumCopy[JsBookingStatus] = enumCopy[JsBookingStatus]

  // Always the final declaration in this object.
  val definitions = CopyCatalog.complete[Schema](
    save,
    cancel,
    greeting,
    bookingCount,
    tableCount,
    bookingsAt,
    reviewMonth,
    subjectReview,
    jsBookingStatus
  )
