package app

import marcel.codec.EnumCodec
import marcel.i18n.*

import java.time.{LocalDate, YearMonth}

/** A minimal generated app, exactly where a generated app puts it: `package app`, an `object Copy`
  * closed by `CopyCatalog.complete[Schema](...)`.
  *
  * It exists so the framework can test the two things that only hold at that address: the
  * completeness macro's positive path (an object it accepts), and `CopyCatalogPrinter` reading
  * `app.Copy.definitions` back out by reflection the way `marcel i18n` does from a packaged jar.
  */
enum FixtureStatus derives EnumCodec:
  case Pending, AwaitingPayment, Confirmed

enum FixtureCurrency derives EnumCodec:
  case BRL, USD

case class Schema()

// Keep outside the specs' unit: the refusal must hold across units.
object TranslatedFixture:
  def statusLabel: Translated = labelOf(FixtureStatus.Pending)

  def labelOf(status: FixtureStatus): Translated =
    Messages.source.label(status)(using Copy.fixtureStatus)

object Copy:
  val signIn = copy("Sign in")
  val greeting = copy("Hello, {name}!")
  val bookingCount = plural(one = "{n} booking", other = "{n} bookings")
  val openAction = copy("Open", context = "verb")
  val openStatus = copy("Open", context = "status")
  val unicodeCelebration = copy("🏆 Café winner — Loading… 🎉 🎊")

  // The rest are what the specs consume. They live HERE and not in the specs because `copy` and
  // `plural` only expand inside a manifest: an English sentence a manifest does not carry is a
  // sentence `marcel i18n` never sees, and the compiler is what makes that impossible.
  val slotTaken = copy("That slot is taken.")
  val booked = copy("{who} booked {when}")
  val nameTwice = copy("{name}, is that you, {name}?")
  val everyArgValue = copy("{a} {b} {c} {d} {e} {f} {g} {h}")
  val atMostGuests = copy("At most {max} guests")
  val tooManyGuests = copy("Too many guests")
  val guestCount = plural(one = "{n} guest", other = "{n} guests")
  val bookingsAt = plural(one = "{n} booking at {where}", other = "{n} bookings at {where}")

  // The rejections, invariant messages and policy reasons the framework's own specs render. Same
  // reason as above: an app-authored sentence exists in a manifest or it does not exist.
  val seasonClosed = copy("Bookings are closed for the season.")
  val tableNeedsGuest = copy("a table must seat at least one guest")
  val dueAfterProjectStart = copy("dueAt must be after the project start")
  val tableIsFull = copy("Table is full")
  val tableHoldsUpTo = copy("{table} seats {limit}, and this would make {count}")
  val boom = copy("boom")
  val createBranch = copy("create branch")
  val updateBranch = copy("update branch")
  val deleteBranch = copy("delete branch")
  val ticketsAreNeverDeleted = copy("tickets are never deleted")
  val firstReason = copy("first")
  val secondReason = copy("second")
  val atMost = copy("At most {max}")
  val memberLeft = copy("that member left the team")
  val noActiveMember = copy("no active member")
  val teamHasNoAdmin = copy("this team has no admin")
  val nobodyIsAnAdmin = copy("nobody is an admin")
  val nobodyHere = copy("nobody here")
  val noneMatch = copy("none")
  val noAdmin = copy("no admin")
  val activityUnavailable = copy("This activity is no longer available.")
  val intervalStartKeyLookalike = copy("interval endpoint|Start")

  val reviewMonth = copy("Review: {period}", "period" -> param[YearMonth](DateFormat.MonthYear))
  val subjectReview = copy(
    "Review {subject} in {period}",
    "subject" -> param[String],
    "period" -> param[YearMonth](DateFormat.MonthYear)
  )
  val monthlyVisits = copy(
    "{visits} visits in {period}",
    "visits" -> param[Int],
    "period" -> param[YearMonth](DateFormat.ShortMonthYear)
  )
  val dueOn = copy("Due {due}", "due" -> param[LocalDate])
  val monthWithComputedFormat = copy(
    "Scheduled for {period}",
    "period" -> param[YearMonth]({
      println("Choosing a month format")
      DateFormat.ShortMonthYear
    })
  )

  given fixtureScope: EnumCopy[ScopeFixtures.FixtureScope] = enumCopy[ScopeFixtures.FixtureScope]
  given appRole: EnumCopy[ScopeFixtures.AppRole] = enumCopy[ScopeFixtures.AppRole]
  given ownerAndMember: EnumCopy[ScopeFixtures.OwnerAndMember] =
    enumCopy[ScopeFixtures.OwnerAndMember]
  given thingsScope: EnumCopy[ScopeFixtures.ThingsScope] = enumCopy[ScopeFixtures.ThingsScope]
  given organizerScope: EnumCopy[ScopeFixtures.OrganizerScope] =
    enumCopy[ScopeFixtures.OrganizerScope]
  given builderScope: EnumCopy[ScopeFixtures.BuilderScope] = enumCopy[ScopeFixtures.BuilderScope]
  given viewOnly: EnumCopy[ScopeFixtures.ViewOnly] = enumCopy[ScopeFixtures.ViewOnly]
  given testScope: EnumCopy[ScopeFixtures.TestScope] = enumCopy[ScopeFixtures.TestScope]
  given appScope: EnumCopy[ScopeFixtures.AppScope] = enumCopy[ScopeFixtures.AppScope]
  given onlyManageMembers: EnumCopy[ScopeFixtures.OnlyManageMembers] =
    enumCopy[ScopeFixtures.OnlyManageMembers]
  given collidingScope: EnumCopy[ScopeFixtures.CollidingScope] =
    enumCopy[ScopeFixtures.CollidingScope]
  given adminScope: EnumCopy[ScopeFixtures.AdminScope] = enumCopy[ScopeFixtures.AdminScope]
  given fixtureStatus: EnumCopy[FixtureStatus] = enumCopy[FixtureStatus]
  given fixtureCurrency: EnumCopy[FixtureCurrency] =
    enumCopy[FixtureCurrency].withLabels(FixtureCurrency.BRL -> "Brazilian real")

  // Always the final declaration in this object.
  val definitions = CopyCatalog.complete[Schema](
    signIn,
    greeting,
    bookingCount,
    openAction,
    openStatus,
    unicodeCelebration,
    slotTaken,
    booked,
    nameTwice,
    everyArgValue,
    atMostGuests,
    tooManyGuests,
    guestCount,
    bookingsAt,
    seasonClosed,
    tableNeedsGuest,
    dueAfterProjectStart,
    tableIsFull,
    tableHoldsUpTo,
    boom,
    createBranch,
    updateBranch,
    deleteBranch,
    ticketsAreNeverDeleted,
    firstReason,
    secondReason,
    atMost,
    memberLeft,
    noActiveMember,
    teamHasNoAdmin,
    nobodyIsAnAdmin,
    nobodyHere,
    noneMatch,
    noAdmin,
    activityUnavailable,
    intervalStartKeyLookalike,
    reviewMonth,
    subjectReview,
    monthlyVisits,
    dueOn,
    monthWithComputedFormat,
    fixtureScope,
    appRole,
    ownerAndMember,
    thingsScope,
    organizerScope,
    builderScope,
    viewOnly,
    testScope,
    appScope,
    onlyManageMembers,
    collidingScope,
    adminScope,
    fixtureStatus,
    fixtureCurrency
  )
