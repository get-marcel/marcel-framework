---
name: "frontend-tyrian"
description: "Use when creating or editing the Scala.js Tyrian frontend (`js/App.scala` and `js/pages/XxxPage.scala`) — pages, forms, edit forms bound to a row, lists, navigation, page-as-sum-type architecture, PageEffect typed shell communication, lift extensions, controlled and typed number/date/money/time inputs, HTML5 constraints layered on top of CommandSpec.validate, per-field error highlighting, and Tyrian 0.14 pitfalls (no disabled := Boolean, form+onSubmit, ZERO hand-written JavaScript)."
---

# frontend-tyrian (reference)

Tyrian patterns and pitfalls used by the other skills. **Not a
standalone workflow.** Toolchain versions are owned by the framework's
project directives; app code must not pin or override them.

> **Every literal below that a person reads stands for a `shared/Copy.scala` definition.**
> The snippets spell literals to keep the pattern in view. Read the `i18n` skill once
> before writing a page: it owns how real code renders copy, enum labels and values.

The skeleton's `js/App.scala`, `js/AppRoutes.scala` and
`js/pages/HomePage.scala` show the canonical shape: `Page` enum (every
case declares its auth tier), `PageMsg` enum, the route table,
`viewPublic`/`viewAuthed` + `updatePublic`/`updateAuthed` dispatch,
per-page Model/Msg/init/update/view, `MarcelTyrianApp` shell trait.
**Read those files** instead of re-deriving the architecture — they are heavily
commented and current. This skill covers what is NOT in the skeleton:
the inviolable rules, lift idiom, and the pitfalls.

Beside this file, `references/page-access.md` has the page model, the auth tier of
each page and the logout rule, and `references/library-docs.md` says where to check
a Tyrian, Scala or Scala.js API.

A page file imports `marcel.page.*` (handles, `Link`, `PageEffect`),
`marcel.ui.*`, `tyrian.*` and `tyrian.Html.*`, plus each framework subpackage it
names: `marcel.core.*`, `marcel.entity.*`, `marcel.values.*`, `marcel.forms.*`
(`FormSchema`, `FormPath`), `marcel.policy.*` (`Viewer`, page tiers) and
`marcel.routes.*` (`Routes`, `NativePage`). The build rejects an unused import.
Snippets below leave that header out. `js/App.scala` adds `marcel.shell.*`, and
a widget or port file `marcel.interop.*`.

After a framework upgrade, if a custom shell `view` or developer fixture no longer
compiles because `AuthState`, `Model.auth`, `cursor`, `snapshotArrived` or
`slicesInFlight` is missing, follow `UPGRADING-AUTHORIZED-SHELL.md` beside this skill.

After a framework upgrade, if Date reset code still compiles but leaves native partial
segments, or styling expects a direct-child date input, follow `UPGRADING-DATE-RESETS.md` beside this skill.

After a framework upgrade, if Month reset code still compiles but leaves native partial
segments, cached initial state is reused as a reset, or styling expects a direct-child month input,
follow `UPGRADING-MONTH-RESETS.md` beside this skill.

After a framework upgrade, if a button with `busy` still compiles but no longer reacts to
clicks, or a `disabled:` style no longer applies while a form submits, follow
`UPGRADING-BUSY-BUTTONS.md` beside this skill.

## Auth tiers and the loading gate (framework-owned)

Every `Page` case binds its model type and extends exactly one tier
marker — forgetting either is a compile error:

<!-- compile-check-js -->
```scala
object TieredPages:
  object MemberPage:
    final case class Model(isEditing: Boolean)

  enum Page[+M]:
    case Home(model: HomePage.Model) extends Page[HomePage.Model], PublicPage
    case Member(userId: RefTo[User], model: MemberPage.Model)
        extends Page[MemberPage.Model], AuthedPage
    case About extends Page[Nothing], PublicPage
```

Every stateful case has a field named `model` whose type matches
`Page[M]`. Updates return that model, and the framework puts it back in
the current case while retaining fields such as `userId`. A stateless
case extends `Page[Nothing]` and does not receive page messages. The
framework shell holds the sum as `Page[Any]`; use that type in
`initialPage`, `routes`, `pageTiers`, `handleLifecycle`, `initPage`, and
`pageSubscriptions`.

- **Public pages** render for everyone and receive `viewer: Viewer`
  (`Viewer.Anonymous | Viewer.LoggedIn(user)`; `viewer.actor` gives the
  `Option[User]` for `canRun` checks).
- **Authed pages** render after a current server-validated view admits the
  user and receive `user: User` directly. Anonymous visitors follow the
  shell's native entry flow. A credential alone does not prove admission.
- **Loading belongs to the shell.** Anonymous cached history may paint a
  public page while validation is pending. Protected pages, initialization,
  subscriptions and updates wait for the current authorized view. Once
  validated, an empty query result means zero rows. Brand the loading screen by overriding
  `loadingView` in `App` (optional; framework default is fine). The one
  typed exception: slices of `@unbounded` entities return
  `Slice.Pending` while hydrating — render them with
  `.fold(skeleton)(rows => ...)` or `SliceView(slice)(render)`, never a
  hand-rolled loading flag (see the `partial-entities` skill).

## ⚠️ INVIOLABLE: pages in their own files

Each `object XxxPage` lives at `js/pages/XxxPage.scala`. **NEVER define
`object HomePage`, `object ProjectPage` etc. inline in `App.scala`.**
The `App.scala` file is the shell only (Page enum, PageMsg enum,
router, viewPublic / viewAuthed / updatePublic / updateAuthed).

Why:
1. App.scala becomes large and unreadable.
2. If a legacy `pages/HomePage.scala` survives with a different Msg,
   you get invisible duplication (the compiler picks one silently).
3. Page tests expect `XxxPage.Msg.YyyMsg` — they need the stable name.

If you inherited an App.scala with inline pages, **move them out**
before continuing.

## ⚠️ Commands dispatch ONLY through handles

Every page update returns `(Model, PageEffect[Msg, Schema, AuthContext])`.
Use `PageEffect.None` for a model-only update, `PageEffect.Run(cmd)` for
browser work, and the named shell effects for command/query dispatch,
navigation, logout, presence, toasts and errors. A toast is
`PageEffect.Toast(ToastIntent.success(t(Copy.saved)))` (also `message`,
`error`, `warning`, `info`); the shell owns its queue. `PageEffect.batch(first,
second)` returns two effects at once, such as a toast and a navigation. Never
return a separate `Cmd` beside the effect. `PageEffect.map` lifts any messages
carried by a `Run` effect when `App.scala` wraps the page module.

Raw `PageEffect.Command` is framework-private. A page dispatches a command
through exactly two surfaces, both declared as fields of the page Model:

- **`CommandFormHandle`** for forms: `CreateItemCommand.form.clearOnConfirm`.
  Owns typed field state, parse + validate + local authorize, per-field
  errors, and the submit lock. `.clearOnConfirm` empties the fields when
  the server confirms (create-style); omit for edit-style forms.
- **`ActionHandle`** for button-shaped commands (delete, approve, toggle):
  `RemoveTagCommand.action`. Same lock/reqId semantics, no form.

<!-- compile-check-js -->
```scala
object ItemsPage:
  final case class Model(
      newItem: CommandFormHandle[Schema, AuthContext, CreateItemCommand] =
        CreateItemCommand.form.clearOnConfirm,
      removeTag: ActionHandle[Schema, AuthContext, RemoveTagCommand] =
        RemoveTagCommand.action
  )

  enum Msg:
    case NameEdited(observation: Input.Observation)
    case SubmitNewItem
    case RemoveTagClicked(tag: String)

  def update(
      m: Model,
      db: Db,
      viewer: Viewer,
      authContext: AuthContext,
      msg: Msg
  ): (Model, PageEffect[Msg, Schema, AuthContext]) = msg match
    case Msg.NameEdited(observation) =>
      (m.copy(newItem = m.newItem.setInput(_.name, observation)), PageEffect.None)
    case Msg.SubmitNewItem =>
      val (form, effect) = m.newItem.submit(viewer.actor, db, authContext)
      (m.copy(newItem = form), effect)
    case Msg.RemoveTagClicked(tag) =>
      val (handle, effect) =
        m.removeTag.run(RemoveTagCommand(tag), viewer.actor, db, authContext)
      (m.copy(removeTag = handle), effect)
```

The validation that runs here is the SAME function the server runs —
instant feedback without a roundtrip. **Lifecycle completion is
framework-owned**: the shell unlocks the handle and attaches server
rejection errors to it automatically. There is nothing to wire, no way
to leave a button spinning forever, and a double-click while pending is
a no-op (no duplicate commits).

## Edit forms: bind to the row

A form that edits an existing row submits a command whose argument is a
`Patch` (`edit-patches` skill). Name the row
with `editing` when the form is created, and read the form through
`bind(db)` in `view` and at the top of `update`: the bound form shows each
field the person has not edited as the row is now, so a change saved
elsewhere appears in it. Address the shape's fields with `FormPath.within`
and the `*Path` controls. Submit sends only the edited fields. Its confirmed
save drops every edit that submission carried, a plain argument's (a
checkbox) too, and keeps the edits made while it was in flight. The form
stays open showing the saved row, and the next save sends only what was
edited after it: no `clearOnConfirm`, nothing to re-seed in
`commandConfirmed`. A required `Boolean` argument with no default has to be
set again before the next save.

<!-- compile-check-js -->
```scala
object ItemPage:
  final case class Model(edit: CommandFormHandle[Schema, AuthContext, UpdateItemCommand])

  def init(itemId: RefTo[Item]): Model = Model(UpdateItemCommand.form.editing(_.item, itemId))

  val name = FormPath.within[UpdateItemCommand](_.item)(_.name)
  val notes = FormPath.within[UpdateItemCommand](_.item)(_.notes)

  enum Msg:
    case Edited(field: String, observation: Input.Observation)
    case Save

  def update(
      m: Model,
      db: Db,
      viewer: Viewer,
      authContext: AuthContext,
      msg: Msg
  ): (Model, PageEffect[Msg, Schema, AuthContext]) =
    m.edit.bind(db) match
      case SliceOne.Found(form) =>
        msg match
          case Msg.Edited(field, observation) =>
            (m.copy(edit = form.setInput(field, observation)), PageEffect.None)
          case Msg.Save =>
            val (saved, effect) = form.submit(viewer.actor, db, authContext)
            (m.copy(edit = saved), effect)
      case SliceOne.Pending | SliceOne.Absent => (m, PageEffect.None)

  def view(m: Model, db: Db): Html[Msg] =
    m.edit.bind(db) match
      case SliceOne.Found(form) =>
        Html.form(onSubmit(Msg.Save))(
          FormUi.inputPath(form, name, onInput = Msg.Edited(name.name, _)),
          FormUi.fieldErrorsPath(form, name),
          FormUi.textareaPath(form, notes, onInput = Msg.Edited(notes.name, _)),
          FormUi.fieldErrorsPath(form, notes),
          FormUi.formErrors(form),
          FormUi.submitButton(form, idle = "Save", busy = "Saving…")
        )
      case SliceOne.Pending => p(text("Loading…"))
      case SliceOne.Absent => p(text("This item is no longer available."))
```

A Save with no edit (or only edits typed back to the row's value) emits
nothing and returns the form with no edits. A page that reacts to Save itself,
such as closing an inline editor, branches first:
`if form.hasEdits then form.submit(...) else (m.copy(isEditing = false), PageEffect.None)`.

When the command refuses a save because someone else changed the same data
(`whenDataChangedSinceSeen`), the page needs no code, on an edit form or any
other command form: the framework shows the command's message, the field's
errors show its current value, the person's text stays, a field they left alone
takes the newer value, and a second Save confirms. So render the errors of
every editable field, and `bind(db)` in `update` as above, which is what
records the value the person saw. For a reference or a JSON field it only says
that the value changed: name the current one, such as the assignee's name, from
`form.conflict.flatMap(_.current(field))`.

`form.conflict` also lets a page do more: `form.conflictMessage` is the
command's message, and `form.useCurrent(field)` replaces what the person typed
with the current value, for a "Use the current value" button beside the field.

`Absent` is rare (someone deleted the row while it was open); a short message
is enough. Never seed an edit form with `setValue`/`setDraft` from the row:
a seeded field counts as edited and writes back the value it showed. A
select on an edit form shows the row's current value, so its choices include
that value ("Selects in command forms").

After a framework upgrade, if `form.values`, `touched` or `initialValues` no
longer compile, or a change touches an edit page that seeds its form from the
row with `setValue`, follow `UPGRADING-PER-FIELD-PATCHES.md` beside the
`app-contract` skill.

## ⚠️ Render form controls with `FormUi`, not raw markup

`marcel.ui.FormUi` binds a control directly to the handle AND carries the
minimum accessibility a form needs — so you never hand-roll it wrong.
`FormUi.input`/`select`/`textarea` derive the field `id`/`name`, set
`aria-invalid` + `aria-describedby` when that field has an error, and
lock themselves while submitting; `FormUi.fieldErrors`/`formErrors`
render into a `role="alert"` container whose `id` matches the
`aria-describedby`; `FormUi.submitButton` ignores clicks, sets `aria-busy` and
swaps in a spinner while in flight. The keyboard focus stays in the form, and
a refusal moves it to the first field with an error. Color, file, slider and
select controls are disabled while in flight, so they lose the focus and get it
back afterwards. Use it as the DEFAULT. The view of the page above:

<!-- compile-check-js -->
```scala
object ItemsPageView:
  import ItemsPage.{Model, Msg}

  def view(m: Model): Html[Msg] =
    Html.form(onSubmit(Msg.SubmitNewItem))(
      FormUi.input(m.newItem, _.name, placeholder = "Name", onInput = Msg.NameEdited(_)),
      FormUi.fieldErrors(m.newItem, _.name),
      FormUi.formErrors(m.newItem),
      FormUi.submitButton(m.newItem, idle = "Save", busy = "Saving…")
    )
```

`onSubmit` calls `preventDefault`, so the page never reloads and Enter submits
without a hand-written key handler.

Only hand-roll a control when the design genuinely can't be expressed
through `FormUi`/`marcel.ui` (a bespoke widget). When you do, you OWN the
accessibility the components would have given you — see the checklist
below.

`FormUi.sliderPath` and `FormUi.slider` already render one linked field alert.
Place either helper in the form without a second `FormUi.fieldErrors` call for
that field. Register the field once with `form.registerSlider(field, rules,
SliderRangeEvaluator.browser)` when the page model is initialized; later
`withSliderRules` calls keep the registered evaluator and recheck the draft.
Apply each `SliderObservation` to the latest form model with
`currentForm.setSliderInput(field, observation)`. This carries native
`badInput` evidence; `setDraft(field, observation.raw)` does not.

## RawDb / cursor / optimistic state are framework-internal

The shell owns the initial authorized view, positioned WS updates and
optimistic dispatch + rollback. **Never write shell protocol messages,
`decode[RawDb]`, `Optimistic.dispatch`,
`ClientReqId(...)`, or `c.spec.name.value` in app code** — those are
inside `marcel.shell.MarcelTyrianApp` and you don't touch them. Dispatch through
`CommandFormHandle.submit` or `ActionHandle.run`; the shell does the roundtrip.

## Show a record's history

Read a record's history through a Repository function over
`db.<entity>.history(ref)`, like `TaskRepository.dueDateChanges` in the
`entity-history` skill. Fold it like any slice: a skeleton
while `Pending`, the rows when `Found`, the empty state when `Absent`.
`User` rows never reach the browser, so name who changed it from the
app's `UserProfile` (`users-and-auth` skill):

<!-- compile-check-js -->
```scala
// js/pages/TaskPage.scala
import marcel.i18n.fmt
import scala.annotation.unused

object TaskPage:

  case class Model(taskId: RefTo[Task])

  enum Msg:
    case NoOp

  def view(model: Model, db: Db, @unused user: User, @unused authContext: AuthContext): Html[Msg] =
    given Db = db
    TaskRepository
      .dueDateChanges(model.taskId)
      .fold(SliceView.skeleton(3))(
        changes => ul(changes.toList.map(dueDateChangeRow)*),
        p(text("The due date has never changed."))
      )

  private def dueDateChangeRow(change: DueDateChange)(using Db): Html[Msg] =
    val changedBy = change.changedById.flatMap(UserProfileRepository.nameOf).getOrElse("System")
    val dueAt = change.dueAtChange.after.fold("No due date")(fmt.dateTime)
    li(text(s"${fmt.dateTime(change.at)} · $changedBy · $dueAt"))
```

## Subscriptions: declare the owner in `App.scala`

A page module owns the timer, browser event, or resource it uses
(`GamePage.subscriptions` is the countdown page below). `App.scala` only
dispatches and lifts its messages:

<!-- compile-check-skip: an override, which compiles only inside the App object -->
```scala
override def pageSubscriptions(page: Page[Any]): Sub[IO, PageMsg] = page match
  case Page.Game(model) => GamePage.subscriptions(model).map(PageMsg.Game(_))
  case _ => Sub.None
```

The shell starts a page subscription only after the data, locale, and auth gate
opens and the page is visible. It cancels the subscription on navigation, 404,
or loss of authorization. A WebSocket reconnect does not hide a working page,
so its subscriptions continue too. Every page identity is scoped to the current
navigation epoch: page A and page B may both call their timer `"countdown-clock"`,
and revisiting A creates a fresh timer.

A resource with a lifetime — camera stream, geolocation watch, observer, a
library widget drawing into an element — never lives in page code. It goes
behind one of the two escape hatches: a custom imperative widget in
`js/widgets/` when it owns DOM, a port in `js/ports/` when it does not. The
`js-integration` skill.

Use app-global state and subscriptions only for behavior that must survive page
navigation, such as a media player or app-wide stopwatch:

<!-- compile-check-skip: the whole App object; it needs every shell member -->
```scala
enum AppMsg:
  case Tick(now: Instant)

case class AppState(observedAt: Instant)

object App
    extends MarcelTyrianApp[
      App.Page,
      App.PageMsg,
      AppState,
      AppMsg,
      Schema,
      AuthContext
    ]:
  val initialAppState = AppState(Instant.EPOCH)

  override def appSubscriptions(appState: AppState): Sub[IO, AppMsg] =
    Sub.every[IO](1.second, "app-clock").map: date =>
      AppMsg.Tick(Instant.ofEpochMilli(date.getTime().toLong))

  override def updateApp(
      appState: AppState,
      msg: AppMsg
  ): (AppState, Cmd[IO, AppMsg]) = msg match
    case AppMsg.Tick(now) => (appState.copy(observedAt = now), Cmd.None)

  override def viewApp(
      appState: AppState,
      db: TypedDb[Schema],
      viewer: Viewer,
      authContext: AuthContext,
      currentUrl: Option[InternalUrl],
      pageContent: Html[AppViewMsg[PageMsg, AppMsg]]
  ): Html[AppViewMsg[PageMsg, AppMsg]] =
    div(
      // NavLink(..., currentUrl); controls emit AppViewMsg.App(...)
      appHeader(appState, viewer, currentUrl),
      pageContent // already emits AppViewMsg.Page(PageMsg.X)
    )
```

App-global state is created once for the browser runtime. It survives page
navigation, reconnects, the framework 404, and authentication changes handled
without a reload. It resets on a full reload; `PageEffect.Logout` performs a full
navigation to login, so logout resets it too. App subscriptions wait for the
initial data, locale, and auth gate, then survive navigation and 404. An app
without global state uses `Unit` / `Nothing`, as the skeleton does.

### Subscription identity is a resource contract

Tyrian 0.14 reconciles subscriptions only by their string id. While an id stays
present, it retains the originally acquired observable AND its original `toMsg`
closure; rebuilding a `Sub` with the same id does not replace either. Therefore:

- Map timer notifications to the raw observed time. Read the current deadline
  and other current state in `update`, which always receives the latest model.
- Keep an id stable while the resource and message mapping are stable.
- If an event target, observable input, or captured mapping meaning changes,
  include that semantic key/generation in the local id, such as
  `s"room-events/${model.roomId.value}"`.
- IDs are local to their declared scope. The shell namespaces app IDs separately
  and adds the page epoch to page IDs; framework WebSocket/retry IDs are untouched.

### Countdown and progress bar: derive from a deadline

Never subtract one on each tick. Browsers throttle timers in background tabs and
busy frames arrive late, so decrementing drifts. Store an absolute deadline;
each tick samples the current time and derives the remainder:

<!-- compile-check-js -->
```scala
import cats.effect.IO
import java.time.Instant
import scala.concurrent.duration.*

object GamePage:
  enum Countdown:
    case Idle
    case Running(totalMillis: Long, deadline: Instant, observedAt: Instant)
    case Finished

  final case class Model(countdown: Countdown, isCelebrating: Boolean = false)

  enum Msg:
    case StartIntroClicked
    case StartRoundClicked
    case Started(total: FiniteDuration, now: Instant)
    case Tick(now: Instant)
    case CelebrationAnimationFinished

  def remainingMillis(deadline: Instant, observedAt: Instant): Long =
    math.max(0L, java.time.Duration.between(observedAt, deadline).toMillis)

  def secondsRemaining(deadline: Instant, observedAt: Instant): Long =
    (remainingMillis(deadline, observedAt) + 999L) / 1000L

  def progressPercent(totalMillis: Long, deadline: Instant, observedAt: Instant): Double =
    if totalMillis <= 0L then 0.0
    else
      math.min(
        100.0,
        remainingMillis(deadline, observedAt).toDouble * 100.0 / totalMillis.toDouble
      )

  def subscriptions(model: Model): Sub[IO, Msg] = model.countdown match
    case Countdown.Running(_, _, _) =>
      Sub.every[IO](100.millis, "countdown-clock").map: date =>
        Msg.Tick(Instant.ofEpochMilli(date.getTime().toLong))
    case _ => Sub.None

  def update(model: Model, msg: Msg): (Model, PageEffect[Msg, Schema, AuthContext]) = msg match
    case Msg.StartIntroClicked =>
      (model, PageEffect.Run(Cmd.Run(IO(Instant.now()), Msg.Started(3.seconds, _))))
    case Msg.StartRoundClicked =>
      (model, PageEffect.Run(Cmd.Run(IO(Instant.now()), Msg.Started(30.seconds, _))))
    case Msg.Started(total, now) =>
      val deadline = now.plusMillis(total.toMillis)
      (model.copy(countdown = Countdown.Running(total.toMillis, deadline, now)), PageEffect.None)
    case Msg.Tick(now) =>
      val next = model.countdown match
        case Countdown.Running(totalMillis, deadline, _) =>
          if remainingMillis(deadline, now) == 0L then Countdown.Finished
          else Countdown.Running(totalMillis, deadline, now)
        case other => other
      (model.copy(countdown = next), PageEffect.None)
    case Msg.CelebrationAnimationFinished =>
      (model.copy(isCelebrating = false), PageEffect.None)

  def countdownView(totalMillis: Long, deadline: Instant, observedAt: Instant): Html[Msg] =
    div(
      p(text(secondsRemaining(deadline, observedAt).toString)),
      Progress(progressPercent(totalMillis, deadline, observedAt))
    )

  def celebrationView: Html[Msg] =
    div(
      _class := "animate-celebrate",
      onEvent[Tyrian.Event, Msg](
        "animationend",
        _ => Msg.CelebrationAnimationFinished
      ).noPreventDefault.noStopPropagation
    )()
```

The 3-second introduction uses a deadline sampled locally. For a shared 30-second
round, store the server-provided deadline in the page model: the browser displays
the derived remainder, while the server decides whether a submitted answer is on
time. The client timer is never authority.

A 100 ms tick makes the number and `Progress` responsive without updating the
whole page on every animation frame. CSS can smooth the bar between ticks.

Animation completion is suitable for visual cleanup, such as removing a
celebration. Tyrian 0.14 has no named `onAnimationEnd` helper; `celebrationView`
uses its typed generic event handler. Do not use animation completion to enforce a round deadline. Reduced-motion
styles or an interrupted animation must not stall domain behavior.

## Lift extensions: eliminate `.map` boilerplate

The skeleton's `App.scala` uses `.map(PageMsg.Home(_))` directly. With
≥2 pages it pays to add a `lift` extension per page next to the
`PageMsg` enum:

<!-- compile-check-js -->
```scala
extension (h: Html[HomePage.Msg])
  def lift: Html[PageMsg] = h.map(PageMsg.Home(_))
extension (effect: PageEffect[HomePage.Msg, Schema, AuthContext])
  def lift: PageEffect[PageMsg, Schema, AuthContext] = effect.map(PageMsg.Home(_))
```

Then a `viewPublic` (or `viewAuthed`) arm reads
`case Page.Home(pm) => HomePage.view(pm, db, viewer, authContext).lift`. A
message case that carries a page parameter, such as `PageMsg.ItemDetail(ref, _)`,
maps in the arm itself: `.map(PageMsg.ItemDetail(ref, _))`, as the comment
above the skeleton's `viewAuthed` shows.

## Navigation links

### App pages

Every link to a page of this app comes from the route table. The table is
`AppRoutes.table` in `js/AppRoutes.scala` (a `val` without a type annotation),
and each entry names its case (`Route[Page.OrderDetail](...)`). `App.routes`
only hands it to the shell; call `urlFor` on `AppRoutes.table`.

- Write each address in `shared/AppPaths.scala` as a `transparent inline def`,
  such as `transparent inline def orderDetail = "/orders" / arg[RefTo[Order]]`,
  and pass it to the route (`Route[Page.OrderDetail](AppPaths.orderDetail)`).
  The compiler checks the table through it; a `val` or a plain `inline def`
  does not compile there. Public pages use the same address (Public pages:
  title, link preview and search).
- An entry is `Route.static[Page.Orders](AppPaths.orders)(page)` or
  `Route[Page.OrderDetail](address)(build)(extract)`, where `extract`
  (`_.orderId`) reads the URL params back from the case. A case without
  fields is named by its singleton type:
  `Route.static[Page.About.type](AppPaths.about)(Page.About)`, and likewise
  `urlFor[Page.About.type]` and `pageCase[Page.About.type]`.
- A URL opens the first route it matches, so list a literal route before a
  parameterized one that could match it (`/orders/new` before
  `/orders/:id`). A table where an earlier route can take a later route's
  URLs does not compile. Two routes that differ only in a parameter
  (`/items/:number`, `/items/:slug`) need a literal to tell them apart
  (`/items/by-slug/:slug`).
- A route cannot start with a word the app server owns; the compile error
  names the word. Start the route with another word (`/equipment/:id`, not
  `/assets/:id`). A route may start with a parameter (`/:slug`), but a URL
  whose first segment is one of those words always goes to the app server, so
  a `/:slug` page with that slug cannot open.
- `AppRoutes.table.urlFor[Page.Orders]` is the link to a static route;
  `urlFor[Page.OrderDetail](orderId)` takes the route's URL params, checked by
  the compiler.
- `Link(url)(...)` renders it. `cls` sets the class and `attrs` adds other
  attributes; an `href` in `attrs` is ignored.
- Menus go in `viewApp`. It receives the page views' `db`, `viewer` and
  `authContext`, so an entry may depend on who is signed in (manager-only
  entries, Sign in or Sign out), and `currentUrl: Option[InternalUrl]`, the
  page being shown (`None` on the framework 404). `NavLink(url, currentUrl)(...)`
  marks the entry `aria-current="page"` (plus `activeCls`) on exactly that page;
  `alsoActiveOn = List(AppRoutes.table.pageCase[Page.OrderDetail])` keeps it
  lit on related pages.
- `PageEffect.Navigate(AppRoutes.table.urlFor[Page.OrderDetail](orderId))`
  opens a page from `update`, exactly as opening its URL does: the route's
  builder runs, and an `entity[...]` row that is gone lands on `.onMissing`.
- Every other target is a typed value too. `Link(target)(...)` renders it and
  the browser follows it itself (honouring `target` and modifier keys);
  `PageEffect.Navigate(target)` loads it in this tab from `update`, such as a
  checkout URL a command returned:

  | Target | Value | From `update` |
  |---|---|---|
  | Another site | `UrlString("https://wa.me/5511999999999")`; the literal is checked at compile time, parse a runtime value once with `UrlString.parse` | `PageEffect.Navigate` |
  | Email, phone | `customer.email` (`mailto:`), `customer.phone` (`tel:`), from `Email` and `PhoneNumber` fields | link only |
  | Static page | `StaticUrl(AppPaths.landing)` (see Static pages) | `PageEffect.Navigate` |
  | Framework page | `NativePage.Login`, `NativePage.Register`, `NativePage.People` (see Framework pages) | `PageEffect.Navigate` |
  | Stored file | `receipt.file`, a `StoredFileRef` entity field; `file.url` is an `img` `src` | `PageEffect.Navigate` |
  | File the page builds | `DownloadFile(fileName, DownloadContent.Text(csv, TextMediaType.Csv))`, or `DownloadContent.Bytes(bytes, BinaryMediaType.Pdf)` | link only |

  Browsers block a new tab opened outside a click, so to open one for a URL
  `update` received, put it in the model and render
  `Link(checkoutUrl, attrs = List(target := "_blank"))(...)`.
- A string URL in page code, or in a public member of a data type a hatch file
  declares, fails `marcel app verify` with `FRONTEND_STRING_URL`: `href := ...`,
  `attribute("href", ...)`, `Nav.pushUrl(...)` and `Nav.loadUrl(...)`. A
  string bypasses the route table, so a renamed route breaks it silently.

<!-- compile-check-js -->
```scala
import marcel.entity.*
import marcel.values.*
import marcel.page.*
import tyrian.Html.*

object CustomerLinks:
  def view[M](
      customerEmail: Email,
      customerPhone: PhoneNumber,
      receipt: StoredFileRef,
      ordersCsv: String
  ): Html[M] =
    div(
      Link(customerEmail)(text("Email")),
      Link(customerPhone)(text("Call")),
      Link(receipt, attrs = List(target := "_blank"))(text("Receipt")),
      Link(
        DownloadFile(
          NonEmptyString.unsafe("orders.csv"),
          DownloadContent.Text(ordersCsv, TextMediaType.Csv)
        )
      )(text("Export CSV"))
    )
```

<!-- compile-check-js -->
```scala
import marcel.entity.*
import marcel.policy.*
import marcel.routes.*
import marcel.values.*
import marcel.page.*
import tyrian.Html.*

object ShopPages:
  enum Page[+M]:
    case Orders(model: Unit) extends Page[Unit], PublicPage
    case OrderDetail(orderId: String, model: Unit) extends Page[Unit], PublicPage
    case Account(model: Unit) extends Page[Unit], AuthedPage

// An app writes these in shared/AppPaths.scala.
object ShopPaths:
  transparent inline def orders = "/orders"
  transparent inline def orderDetail = "/orders" / arg[String]
  transparent inline def account = "/account"

object ShopRoutes:
  import ShopPages.Page

  val table = Routes[Page[Any]](
    Route.static[Page.Orders](ShopPaths.orders)(Page.Orders(())),
    Route[Page.OrderDetail](ShopPaths.orderDetail)(orderId =>
      Page.OrderDetail(orderId, ())
    )(_.orderId),
    Route.static[Page.Account](ShopPaths.account)(Page.Account(()))
  )

object ShopMenu:
  import ShopPages.Page

  // Called from `viewApp` with its `viewer` and `currentUrl`.
  def view[M](viewer: Viewer, currentUrl: Option[InternalUrl]): Html[M] =
    val accountEntry = viewer match
      case Viewer.LoggedIn(_) =>
        List(NavLink(ShopRoutes.table.urlFor[Page.Account], currentUrl)(text("Account")))
      case Viewer.Anonymous => List(Link(NativePage.Login)(text("Sign in")))
    nav(
      (List(
        NavLink(
          ShopRoutes.table.urlFor[Page.Orders],
          currentUrl,
          activeCls = "text-primary",
          alsoActiveOn = List(ShopRoutes.table.pageCase[Page.OrderDetail])
        )(text("Orders")),
        Link(UrlString("https://wa.me/5511999999999"))(text("WhatsApp"))
      ) ++ accountEntry)*
    )

object OrdersPage:
  import ShopPages.Page

  enum Msg:
    case Reopened(orderId: String)
    case CheckoutStarted(checkoutUrl: UrlString)
    case ReportReady(report: StoredFileRef)

  def view(orderIds: List[String]): Html[Msg] =
    ul(
      orderIds.map(orderId =>
        li(Link(ShopRoutes.table.urlFor[Page.OrderDetail](orderId))(text(orderId)))
      )
    )

  def update(msg: Msg): PageEffect[Msg, Schema, AuthContext] = msg match
    case Msg.Reopened(orderId) =>
      PageEffect.Navigate(ShopRoutes.table.urlFor[Page.OrderDetail](orderId))
    case Msg.CheckoutStarted(checkoutUrl) => PageEffect.Navigate(checkoutUrl)
    case Msg.ReportReady(report) => PageEffect.Navigate(report)
```

Unknown URLs land on the framework 404 (or the page from the table's
`.onUnmatched`).

### Public pages: title, link preview and search

`shared/AppPublicPages.scala` lists the pages meant for people outside the
app, each with its title, description and optional image. From that one
declaration the server fills in the HTML a search engine or a link preview
reads, serves `sitemap.xml` and `robots.txt`, and the browser tab follows the
page's title. An app with no public pages leaves the list empty.

Both entry points use the declaration through
`override def publicPages: marcel.routes.PublicPages = AppPublicPages.all`. A
new app already has this line in the `AppMain` object of `jvm/AppMain.scala`
and in the `App` object of `js/App.scala`; an older app adds it to both.

<!-- compile-check -->
```scala
import java.time.Instant
import marcel.entity.*
import marcel.routes.*

case class Recipe(
    id: RefTo[Recipe],
    createdAt: Instant,
    updatedAt: Instant,
    name: String,
    summary: String,
    photo: Option[StoredFileRef]
) extends Entity[Recipe] derives MarcelCodec, MarcelEntity
object Recipe extends MarcelEntityCompanion[Recipe]

object RecipePaths:
  transparent inline def home = "/"
  transparent inline def newRecipe = "/recipes/new"
  transparent inline def recipe = "/recipes" / arg[RefTo[Recipe]]

object RecipePublicPages:
  val all: PublicPages = PublicPages(
    DescribedPage(RecipePaths.home)(
      PageInfo(
        title = "Family recipes",
        description = "Recipes tested at home.",
        image = Some(PageImage.Asset("share.png"))
      )
    ),
    UndescribedPage(RecipePaths.newRecipe),
    DescribedPage(RecipePaths.recipe)(recipe =>
      PageInfo(
        title = recipe.name,
        description = recipe.summary,
        image = recipe.photo.map(PageImage.Stored(_))
      )
    )
  )
```

- The function receives the row for `arg[RefTo[E]]` and for `entity[E]`, and
  the value itself for any other param. It is pure and sees nothing else, so
  put what the title needs on that entity.
- A URL belongs to the first address in the list that fits it, as in the route
  table. `/recipes/new` also fits `/recipes/:id`, so it is listed first, here
  with `UndescribedPage(address)`: that page keeps the title of
  `web/index.html`.
- `marcel app verify` compares the list with `AppRoutes.table`.
  `PUBLIC_PAGE_ROUTE_MISMATCH` names an address without a route, a page that
  requires login, an address listed twice or after one that takes its URLs, or
  a route whose URLs a described address would take.
  `PUBLIC_PAGES_UNREADABLE` means an entry is not written in place inside
  `PublicPages(...)`, and `PUBLIC_PAGES_NOT_CONNECTED` that `AppMain` or `App`
  lacks the line above.
- The app's own sentences come from `Copy`: `title = Message(Copy.homeTitle)`.
- The server reads the row as an anonymous visitor. A row the read policy
  hides from that visitor gives no title, stays out of the sitemap and tells
  search engines to skip the URL, so a page meant for the public needs a read
  rule that lets anyone see its rows.
- Whether a page opens without signing in is still its `PublicPage` or
  `AuthedPage` tier. List only `PublicPage` cases here.
- The published app also sends the content of a described page as HTML, drawn by
  the same view with the rows an anonymous visitor may read, and the browser
  then takes that page over. The live queries the view reads (`watch`) are
  answered first, as for an anonymous visitor, and so are queries that depend on
  their results, for up to three rounds. A page with a query that refuses that
  visitor is drawn by the browser instead. So is one that needs more rounds, or
  whose view or query throws, which the app log names. So keep `js.*` and
  `dom.*` calls out of views and of `App`'s initial values, in ports and widgets.
- The sitemap lists fixed pages and pages whose only param is a `RefTo` or an
  `entity`. Other pages get their title and preview but are not listed.
- Crawlers read `robots.txt` only at the root of a domain. An app served under
  a longer path needs its `sitemap.xml` submitted to the search engine by hand.
- `web/index.html` keeps the app's own title, description and image. Pages
  outside the list show them.
- An image is `PageImage.Asset("share.png")` for `web/assets/share.png`,
  `PageImage.Stored(ref)` for an uploaded file anyone may read, or
  `PageImage.External(url)`.

### Static pages: landing page, pricing, terms

A page that shows the same thing to everyone and needs nothing from the app is a
`StaticPage`. The build writes its HTML once, it opens without the app's
JavaScript, and a CDN in front of the app can answer it. Use `DescribedPage`
instead when the page shows app data, a form or who is signed in.

List it in `shared/AppPublicPages.scala`, and leave it out of `AppRoutes.table`
and of the `Page` enum:

<!-- compile-check -->
```scala
import marcel.routes.*

object SchoolPaths:
  transparent inline def landing = "/"
  transparent inline def exercises = "/exercises"

object SchoolPublicPages:
  val all: PublicPages = PublicPages(
    StaticPage(SchoolPaths.landing)(
      PageInfo("Learn grammar", "Exercises for your entrance exam.")
    )
  )
```

Give it a view in `js/AppStaticViews.scala`. That object must have this name, and
no other file of the app may name it:

<!-- compile-check-js -->
```scala
import marcel.page.*
import marcel.routes.*
import tyrian.Html
import tyrian.Html.*

object LandingPage:
  def view: Html[Nothing] =
    main(_class := "mx-auto max-w-2xl px-6 py-16")(
      h1(_class := "text-display")("Learn grammar"),
      p(id := "example")("I only said that I loved you."),
      Link(to = NativePage.Login)(text("Sign in"))
    )

object AppStaticViews extends StaticViews:
  def all: List[StaticView] = List(
    StaticView("/", scripts = List("landing.js"), styles = List("landing.css"))(LandingPage.view)
  )
```

- The view is `Html[Nothing]`: it has no `db`, `viewer` or messages, so
  `onClick(...)` does not compile there. Text may come from `Copy`.
- `scripts` and `styles` are files under `web/assets/`, by their path there. A
  script loads as a module after the content is on the page. Put small
  interactions in it. The page also gets `app.css`, but not `app.js` or
  `web/boot.js`. Other `<script>` tags of `web/index.html` stay.
- Point `src` and `href` at files as `assets/photo.jpg`. The build adds a hash
  of the content to each one, and stops when the file does not exist.
- Link to it with `Link(to = StaticUrl(AppPaths.landing))(...)`, from the app or
  from another static page. A static page links to the app with
  `AppRoutes.table.urlFor`, as any page.
- When `/` is static, give the app's `initialPage` another address, such as
  `/exercises`. People who sign in go there.
- `STATIC_PAGE_MISMATCH` from `marcel app verify` names a static page without a
  view, one that shares its address with a route, or a view or `StaticUrl`
  without a static page.
  `PUBLIC_PAGES_UNREADABLE` names a `StaticView` or `StaticUrl` whose address
  is computed: write one of `shared/AppPaths.scala` in place.
- In the AppContract a static page is a `navigation` with the page's address as
  its `route`, `public` access, and no `shows`, `triggers` or `uses`.
- In `marcel dev`, a save that changes the page's code takes a few seconds more
  to appear on a static page, which reloads by itself.

### Framework pages

The framework serves sign-in, sign-up and People itself. Link to them with
`Link(NativePage.Login)`, `Link(NativePage.Register)` or
`Link(NativePage.People)`, such as a "Sign in" link on a public page. To open
one from `update`, return `PageEffect.Navigate(NativePage.People)`:

<!-- compile-check-js -->
```scala
import marcel.routes.NativePage
import marcel.page.PageEffect

object SettingsPage:
  final case class Model()

  enum Msg:
    case PeopleClicked

  def update(model: Model, msg: Msg): (Model, PageEffect[Msg, Schema, AuthContext]) =
    msg match
      case Msg.PeopleClicked =>
        (model, PageEffect.Navigate(NativePage.People))
```

Both resolve the page under the app's `/apps/<uuid>/` prefix and load the
full document.

Page update dispatchers use one combined match and return the current
model, never a `Page`:

<!-- compile-check-js -->
```scala
def updatePublic[M](
    page: Page[M] & PublicPage,
    appState: AppState,
    db: Db,
    viewer: Viewer,
    authContext: AuthContext,
    msg: PageMsg
): (M, PageEffect[PageMsg, Schema, AuthContext]) =
  (page, msg) match
    case (Page.Home(model), PageMsg.Home(pageMsg)) =>
      val (nextModel, effect) = HomePage.update(model, db, viewer, authContext, pageMsg)
      (nextModel, effect.map(PageMsg.Home(_)))
    case _ => throw new MatchError((page, msg))
```

Only `PageEffect.Navigate(AppRoutes.table.urlFor[Page.ItemDetail](ref))` changes page identity.
Returning a different model type or a `Page` from an update is a compile
error.

After a framework upgrade, if the app fails to compile on the old routing API
(`PageEffect.To`, `PageEffect.Navigate(Page.X(...))`, a route without its
case), a `viewApp` override, a UI kit link component,
`CalendarLinks.icsDataUrl` or the `PercentEncoding` import, or
`marcel app verify` reports `FRONTEND_STRING_URL` at page code that sets a
link URL as a string, follow `UPGRADING-TYPED-LINKS.md` beside this skill.

After a framework upgrade, if `marcel app verify` reports
`FRONTEND_STRING_URL` at `Nav.pushUrl` or `Nav.loadUrl`, or at a public member
of a hatch data type, or a test fails to compile on a match of
`PageEffect.Navigate(...)`, follow `UPGRADING-TYPED-NAVIGATION.md` beside this
skill.

After a framework upgrade, if the route table fails to compile because a route
starts with a path the app server owns, follow
`UPGRADING-RESERVED-ROUTES.md` beside this skill.

After a framework upgrade, if app code or a test names a framework route by a
string URL (`commands/`, `queries/`, `db`, an auth API such as
`auth/change-password`), or `app.css.src` has a relative `url(...)`, follow
`UPGRADING-MARCEL-PATHS.md` beside this skill.

After a framework upgrade, if a test fails on a page URL spelled with `#/`,
from `toUrl`, a rendered link's `href` or `fromUrl`, follow `UPGRADING-PATH-URLS.md`
beside this skill.

## Controlled String inputs and explicit replacement

Standalone `Input` owns its editing String and replacement identity in `Input.Value`.
Initialize once with `Input.Value.empty` or `Input.Value.initial(text)`. Apply each
`Input.Observation` to the current owner with `updated`; clear or replace with that
owner's `reset(next)`. Read the String through `.value`. Initializing a fresh Value
or assigning a cached initial value is not a reset.

<!-- compile-check-js -->
```scala
object StringInputExample:
  import marcel.ui.Input
  import tyrian.Html

  final case class Model(query: Input.Value = Input.Value.empty)
  enum Msg:
    case Changed(observation: Input.Observation)

  def update(model: Model, observation: Input.Observation): Model =
    model.copy(query = model.query.updated(observation))

  def clear(model: Model): Model = model.copy(query = model.query.reset())

  def view(model: Model): Html[Msg] =
    Input(model.query, "query", onInput = Some(Msg.Changed.apply))
```

A form keeps the String only in `CommandFormHandle`. `FormUi.input`/`inputPath`,
`phone`/`phonePath`, `textarea`/`textareaPath` and `money`/`moneyPath` emit
`Input.Observation`; use
`currentForm.setInput(field, observation)`. An observation matching an existing draft preserves feedback and confirmation.
Use `chooseValue` for a pick in a radio group, a combobox or a toggle group,
`setDraft`/`setValue` for programmatic replacement and `currentForm.reset` for
reset, including a same-value replacement before the next render. The observation
has no public String accessor; read the updated Value or form when text is needed.
`Input.Observation(text)` explicitly declares a text edit from another source; it
does not request replacement. Standalone `Textarea` and `MoneyInput` use the same
`Input.Value` and `Input.Observation` contract. Their `onInput` receives text edits
only; a required standalone editor shows the browser's rejection in its own alert.

Form text controls show the configured String default only when their raw draft
is absent. Explicit empty and invalid text stay visible; clearing an optional
field does not restore its default. Rendering reads that field without parsing
siblings or changing `edits`, `defaultDrafts` or edit state. `valueOf` remains a
raw draft read, so it can be empty while an unedited default is displayed.
These helpers and `setInput` require `FormSchema[A]`; generic form wrappers pass it
with `using`.

`Command` and `Combobox` query fields use the same `Input.Value`, nominal callback,
and stable `queryId`. Keep the query owner in the page model, read `.value` when
filtering outside the component, and use its current `updated`/`reset` operations.
Selection remains a separate typed value.

Every Input needs a stable element id unique across the page. Its parameters,
including `attrs`, apply to the native input. A caller `Html.setKey` applies to the
stable wrapper and leaves internal replacement identity intact.

After a framework upgrade, if spacing, sibling/peer styles, CSS selectors or chained
root attributes on Input, FormUi.input/phone, Command or Combobox query editors
break, follow `UPGRADING-INPUT-WRAPPERS.md` beside this skill.

After a framework upgrade, if Textarea spacing, sibling/peer styles or direct-child
selectors break, follow `UPGRADING-TEXTAREA-WRAPPERS.md` beside this skill.

## File selection, reading and known content

A file control uses `FileContent(fileName, mediaType, bytes: Vector[Byte])`, never
an `Input` String or a browser fake path. `FileContent` is readable local data,
including an empty file; it is not a `StoredFileRef`. Its codec carries bytes as
base64 for a command. Selection does not upload or persist them. The `app-assets`
skill covers the handler's `StoredFileRef.upload`, which stores them.

Standalone code keeps one `FileInput.State`. Apply events to the current owner,
call `validate` on an action, then consult `result(isRequired)`; Reading and failed
reads remain `Left` even for optional fields. The component derives translated,
linked feedback from this state after blur, native validation or explicit validate.
There is no separate error list or reader command for the page to maintain.

<!-- compile-check-js -->
```scala
object StandaloneFileExample:
  import marcel.ui.FileInput

  final case class Model(file: FileInput.State = FileInput.State.empty)

  def update(model: Model, event: FileInput.Event): Model =
    model.copy(file = model.file.updated(event))

  def replace(model: Model, content: Option[FileContent]): Model =
    model.copy(file = model.file.reset(content))

  def view(model: Model): Html[FileInput.Event] =
    div(
      Label("attachment")(text("Attachment")),
      FileInput(model.file, "attachment", identity, isRequired = true)
    )

  def selected(model: Model): (Model, Either[FileInputError, Option[FileContent]]) =
    val checked = model.file.validate
    (model.copy(file = checked), checked.result(isRequired = true))
```

For a command field typed `FileContent` or `Option[FileContent]`, register with
`withFileInput`, render `FormUi.file`, and apply its event through the current
`updateFileInput`. `FormUi.filePath` and the registration/update methods also take
`FormPath`. The schema owns required/optional; both submit overloads reject an
unfinished or failed read, even while errors are quiet or have been cleared.
The file helper already renders its linked alert, so do not add a second
`FormUi.fieldErrors` for that field.

<!-- compile-check-js -->
```scala
object CommandFileExample:
  final case class Args(attachment: FileContent) derives MarcelCodec

  def register(form: CommandFormHandle[Any, Unit, Args]): CommandFormHandle[Any, Unit, Args] =
    form.withFileInput(_.attachment)

  def update(form: CommandFormHandle[Any, Unit, Args], event: FileInput.Event): CommandFormHandle[Any, Unit, Args] =
    form.updateFileInput(_.attachment, event)

  def view(form: CommandFormHandle[Any, Unit, Args]): Html[FileInput.Event] =
    div(
      Label("attachment")(text("Attachment")),
      FormUi.file(form, _.attachment, identity, elemId = "attachment")
    )
```

`State.initial` initializes only; replace or clear the current editor with
`state.reset(Some(content))` or `state.reset()`, including same-value resets. For
forms, `setValue`, `setDraft` and `reset` synchronize known content with the native
selection. Registration preserves the handle's existing `defaultDrafts`; it does
not promote the live draft to a reset default. Repeated registration preserves a
current read, result and feedback. Clear-on-confirm forms retain the existing
eager clearing while pending and restore all fields, including file bytes, on
rejection. `acceptHint` is a picker hint, not content validation. Keep the native
id unique for its label; caller keys belong to the outer wrapper.

Use this control for local single-file content. It does not provide streaming
uploads or a large-file transfer guarantee.

## Layer HTML5 input constraints on every field

`CommandSpec.validate` is the canonical defense (re-runs server-side,
can't be bypassed). HTML5 input attrs are the FIRST layer of the same
defense — `required`, `type="email"|"tel"|"url"`,
`min`/`max`/`step`, `maxLength`, `inputmode`, `autocomplete`. Apply
them on every input that needs them. They're not optional UX polish.
Edits still reach your model as typed. When the form submits, the browser
checks these constraints, fires `invalid` on each failing field and blocks the
submit. Inside `Html.form(onSubmit(...))`, `FormUi.input`, `phone`, `money`
and `textarea` forward that event through `onInput`. Apply it with
`currentForm.setInput` and render `FormUi.fieldErrors` beside the field.
The form shows its own schema error when available, or a translated message
for the browser's reason. The browser can still show its own message. An
`invalid` listener you pass in `attrs` replaces this forwarding.
Use `.noPreventDefault` on a caller listener to allow the browser's validation
message.

After a framework upgrade, if direct-child or sibling selectors stop matching
a checkbox, radio, standalone select, or standalone text or money editor, follow
`UPGRADING-NATIVE-FEEDBACK-WRAPPERS.md` beside this skill.

Numbers and dates use the typed controls below, never a raw
`type="number"` or `type="date"`. Pass `required = true` to `marcel.ui.Input`,
or write `required(isRequired)` on a raw `input(...)` (see Boolean HTML attrs).

**Page state holds parsed values or the framework's editing type for native numeric, temporal
and selection controls.** Number, date, month, and time inputs use `NumberInput.State`, `DateInput.State`,
`MonthInput.State`, and `TimeInput.State` because native invalid evidence and validation timing are
unavailable in their wire strings. Other typed controls cross into `Option[T]`
at the element boundary. `view` and later `update` branches read
that structured field. Storing the string and calling `LocalDate.parse(m.day)`, `m.limit.toInt`,
`LocalTime.parse(m.at)`, or `Status.valueOf(m.filter)` downstream makes a
cleared or incomplete control throw during render and takes the page down.

- Standalone numbers: keep `NumberInput.State` and apply each `NumberInput.Event`
  to the current owner with `state.updated(event)`. Read the draft as
  `Either[NumberInputError, Option[BigDecimal]]`; it reports only unreadable
  text. `NumberHints` sets the native min, max and step and validates nothing,
  so `update` checks any limit on the parsed value. Clear with `state.reset()`
  or replace with `state.reset(Some(value))`; assigning cached initial state
  does not reset the native editor.
- Command-form numbers: every numeric schema field is ready to render with
  `FormUi.number` plus `FormUi.fieldErrors`; apply events with
  `currentForm.setNumberInput(selector, event)`. The field's type is the only
  rule source: `Int` and `Long` reject fractions with `MUST_BE_WHOLE_NUMBER`,
  and `NonNegativeInt`, `PositiveInt` or `BoundedInt` report their own codes.
  The input renders those rules as native min and step hints. Put limits that
  depend on state, such as a maximum equal to the current balance, in the
  command's `validate`, which runs in the browser and on the server. Both
  submit paths check every numeric field, rendered or not. `registerSlider`
  turns a field into a slider instead.
  Numeric schema defaults seed the draft; `setValue` changes the draft, while
  `form.reset` restores the original seeds.
- Days: `marcel.ui.DateInput` hands `update` a `DateInput.Event`. Apply it
  with `model.day.updated(event)` to the current `DateInput.State` and pass
  current `DateBounds` when rendering. A command form uses `FormUi.date` and
  `form.setDateInput`, with `DateBounds` configured on the form so submit
  rechecks current limits. `Ignored` leaves the current state unchanged. Initialize standalone
  state once, then clear with `currentState.reset()` or restore with
  `currentState.reset(Some(initialDate))`. Reset a command form with `currentForm.reset`.
  Assigning a cached initial state or a fresh form is initialization, not a reset intent.
  Date renders a stable `span.contents` around the input; ids, names and supplied attributes
  remain on the input. A date in year zero uses a text editor so the value stays visible.
- Months: `marcel.ui.MonthInput` hands `update` a `MonthInput.Event`. Apply it
  with `model.month.updated(event)` to the current `MonthInput.State` and pass
  current `MonthBounds` when rendering. A command form uses `FormUi.month` and
  `form.setMonthInput`, with `withMonthBounds` configured on the form. Blur and
  Enter check local required, month, bounds and schema constraints; submit checks
  the complete record. Reset the current standalone state with `state.reset()`
  or `state.reset(Some(initialMonth))`, and a command form with `form.reset`.
  Form reset drops every edit, including values set through `setValue`, and
  restores the defaults; a bound edit form shows its row again.
  Native observations preserve the input and focus; explicit replacements discard
  its segments. Months in year zero or earlier use a text editor. Keep provisional
  input free of side effects.
- Time: `marcel.ui.TimeInput` hands `update` a `TimeInput.Event`. Apply it
  with `model.time.updated(event)` to the current `TimeInput.State` and pass
  current `TimeRules` when rendering. Initialize once with `State.initial(draft)`;
  use `TimeDraft.fromValue(value)` for typed initialization. Replace or clear the current
  state with `state.reset(draft)` or `state.reset()`, and show current feedback with
  `state.validate`. Programmatic raw drafts use `TimeDraft.Text(raw)`. The default step is
  `TimeStep.Any`; choose `TimeStep.Minute` or `TimeStep.every(duration)` for a
  grid. Values with nanoseconds use a text fallback so their precision remains
  visible. A command form uses `FormUi.time` and `form.setTimeInput`, with
  `TimeRules` configured on the form so submit rechecks current limits and step.
- Intervals: an interval command field renders both ends through its
  `FormUi` control and applies each event with the matching `form.set…Input`;
  a `DateTimeInterval` uses `FormUi.dateTimeInterval` and
  `form.setDateTimeIntervalInput`, and the other three follow the same naming.
  `FormUi.dateInterval` and `FormUi.monthInterval` take the end from the
  field's type: a `DateInterval.Inclusive` field asks for the last day (a
  holiday of whole days), a `DateInterval.Exclusive` one for the day the
  interval ends (a check-out), and the month pair likewise.
  The field shows one error for the whole span through `FormUi.fieldErrors`.
  Never split an interval command field into two page-model fields. A span
  outside a command form (a report filter) keeps one control state per end
  (`DateInput.State`), builds the value once with the interval's own
  constructor (`DateInterval.Inclusive.of(first, last)`) where the query is issued, and
  shows `t(error.code.message)` for its `IntervalError` instead of issuing
  the query.
- Colors: keep `ColorInput.State` for standalone selection and forward both the new state and
  focus command returned by `currentState.updated(event)`. Initialize typed `HexColor` values
  with `State.initial`; external drafts use `State.fromDraft`. Replace the current owner with
  `reset` or `resetDraft`, and consult `result` before using a selection. A command form binds
  `HexColor` or `Option[HexColor]` with `FormUi.color` and `FormUi.fieldErrors`. Forward both
  results of `currentForm.updateColorInput(selector, event)` from the page update. The control
  distinguishes no selection from black and stages a candidate until explicit confirmation.
  The form owns accepted values, defaults, reset and validation; no registration is needed.
- Money: `marcel.ui.MoneyInput` uses `Input.Value` for its localized draft. Apply
  `Input.Observation` with the current value's `updated`; replace or clear with
  `reset`. It shows invalid nonempty drafts inline,
  including incomplete amounts. `MoneyText.parse(raw, locale)` distinguishes
  empty input from a structured failure and produces typed cents on success.
  Seed typed values with `MoneyText.format`; never scale or round by hand.
- Controls without a typed `marcel.ui` wrapper parse inside the
  `onInput`/`onChange` lambda with a total function — for example
  `onInput(raw => Msg.SetStatus(Status.values.find(_.toString == raw)))` — never a throwing `parse`.

Form fields are the deliberate exception: the `CommandFormHandle` owns their
editing strings and native invalid evidence until submit, then the shared `FormSchema` parses and
validates them. Keep one copy of that state in the handle. For a
`MoneyCents[Currency]` selector use `FormUi.money` with `onInput` passing the
observation to `currentForm.setInput`. Invalid drafts stay visible,
produce translated field errors on submit, and block the command even when optional.
Initialize domain values with `form.setValue(_.price, price)` and optional
values with `form.setValue(_.salePrice, salePrice)`. The form
locale was captured when `spec.form` was created. A `PositiveDuration` or
`NonNegativeDuration` selector uses `FormUi.duration(form, _.length,
DurationUnit.Hours, onInput = ...)` with `setDurationInput`: the person types
a number in the unit the page picks, decimals allowed (`1,5` hours), and a
value stored in another unit shows converted. Name the unit in the label.
Show a stored duration with `fmt.duration(length.value)`. A `LocalTime` command field
derives `FormInputKind.Time`; render it through `FormUi.time` and send its
`TimeInput.Event` to `form.setTimeInput`. The default `TimeRules` accepts every
valid `LocalTime`, including seconds and nanoseconds; configure a step if the
form needs a grid. Do not mirror either field into a parallel page-model
string or typed value.

After a framework upgrade, if a time control passes `min`, `max`, or `step`
through `attrs`, follow `UPGRADING-TIME-ATTRS.md` beside this skill.

After a framework upgrade, if `form.set`, `MoneyInput` or
`FormUi.money` no longer compile, or a prefilled price has the wrong units,
follow `UPGRADING-MONEY-DRAFTS.md` beside this skill.

After a framework upgrade, if FormUi.time direct-child, sibling/peer styles or DOM traversal
stop finding the input or its alert, follow `UPGRADING-TIME-WRAPPERS.md` beside this skill.

After a framework upgrade, if MoneyInput or FormUi.money spacing, sibling/peer
styles or direct-child selectors stop working, follow `UPGRADING-MONEY-WRAPPERS.md` beside this skill.

After a framework upgrade, if `registerNumber`, `withNumberRules`,
`NumberRules` or `NumberRuleEvaluator` no longer compiles, follow `UPGRADING-SCHEMA-NUMBERS.md` beside this skill.

After a framework upgrade, if a duration field reports `INVALID_DURATION`,
`PositiveDuration.minutes` no longer compiles, or `marcel app verify` expects a
`marcel.values.NonNegativeDuration` or `marcel.values.PositiveDuration` where the app has a
`Long`, follow `UPGRADING-DURATIONS.md` beside this skill.

After a framework upgrade, if an `Instant` form field reports `INVALID_DATE_TIME`
for an epoch-milliseconds draft, or shows epoch digits instead of a date and time,
follow `UPGRADING-DATETIME-DRAFTS.md` beside this skill.

## Every input MUST be associated with its label

A label that merely sits next to an input is not associated with it.
The association has to be programmatic, or the field is inaccessible:
screen readers can't announce it, and `getByLabel(...)` (Playwright's
recommended locator) never resolves — it waits the full timeout and
the test dies. This is a real, repeated bug: a `field` helper that
writes `label(\`for\` := "name")` but renders an input WITHOUT
`id := "name"` produces an ORPHAN label. The `for` points at an id
that doesn't exist, so nothing is associated — worse than no `for` at
all.

**Prefer nesting the input inside the label** — that associates by
construction, with no `for`/`id` pair to keep in sync:

<!-- compile-check-js -->
```scala
object NestedLabelField:
  def field[M](labelText: String, errorId: String, error: Option[String])(
      control: Html[M]
  ): Html[M] =
    div(_class := "space-y-1.5")(
      label(_class := "block text-label")(
        span(_class := "mb-1 block")(text(labelText)),
        control
      ),
      error
        .map(message =>
          p(id := errorId, _class := "text-body text-destructive", attribute("role", "alert"))(
            text(message)
          )
        )
        .getOrElse(Html.empty)
    )
```

This helper only renders the error. When `error` is set, the control must also
carry `aria-invalid` and `aria-describedby` set to the same `errorId`;
`FormUi.input` with `FormUi.fieldErrors` wires both.

If the label and control have separate wrappers, the label's `for` must match the
native input's stable id:

<!-- compile-check-js -->
```scala
object LinkedStringInputExample:
  import marcel.ui.Input
  import tyrian.Html
  import tyrian.Html.*

  def field(value: Input.Value): Html[Input.Observation] =
    div()(
      label(`for` := "name")(text("Name")),
      Input(value, "name", onInput = Some(identity[Input.Observation]))
    )
```

A label with `for="coupleName"` paired with an Input whose `elemId` is
`"other-field"` is orphaned, even though the code compiles.

Quick self-check after writing any form: for every `label(\`for\` :=
X)`, grep that some input in the same field has `id := X`. If the
helper takes the control as an opaque child, nest it instead so the
question can't come up.

## Reflect per-field errors on the field, not just a banner

The form handle already keys errors by field — local validation errors
land there at `submit`, and SERVER rejections land there later (the
shell routes them into the originating handle). A missing `name` should
mark the name input, not just dump "Name is required." in a global
banner.

`FormUi.input` + `FormUi.fieldErrors` do all of this for you — the value,
the error, `role="alert"`, AND the `aria-invalid`/`aria-describedby` linkage
tying the field to its message — so prefer them, as `ItemsPageView` does.

For a custom layout, keep the framework control and its linked error helper inside
your own markup. Pass editor attributes through `attrs` so they reach the native input:

<!-- compile-check-js -->
```scala
object CustomInputLayoutExample:
  def field[M, A, B](
      form: CommandFormHandle[?, ?, A],
      path: FormPath[A, B],
      onInput: Input.Observation => M
  )(using FormSchema[A]): Html[M] =
    div(_class := "space-y-1")(
      FormUi.inputPath(
        form,
        path,
        cls = "border-2",
        onInput = onInput,
        attrs = List(attribute("autocomplete", "off"))
      ),
      FormUi.fieldErrorsPath(form, path)
    )
```

`m.newItem.setInput(field, observation)` clears that field's error when its String changes.
For `ActionHandle`, surface `m.remove.lastError` near the button.
Form-level rejections (conflict, permission, transport failure) land in
`m.newItem.formErrors` — give them a visible home too. EVERY actionable
handle must render its errors somewhere in the view; a handle whose
errors have no home is a silent failure.

## Minimum accessibility (non-negotiable)

`marcel.ui.*` and `FormUi` already satisfy all of this — the checklist
only bites when you hand-roll markup (raw `div`/`button`/`input`), which
is where it's routinely dropped. When you hand-roll, replicate what the
components would have given you:

1. **Errors are announced.** Any error message container (per-field or
   banner) carries `attribute("role", "alert")`. A bare
   `p.text-destructive` is invisible to a screen reader. Prefer
   `FormUi.fieldErrors`/`formErrors`.
2. **Fields point at their error.** A field with an error sets
   `aria-invalid="true"` and `aria-describedby="<id>-error"` matching the
   error container's `id` (automatic with `FormUi.input`).
3. **Async actions communicate pending.** A button that dispatches a
   command sets `aria-busy="true"` while `handle.submitting`/`pending`,
   so the in-flight state is announced. Pass that state to `busy` of
   `marcel.ui.Button`, as `FormUi.submitButton` does: the button ignores
   clicks and keeps the keyboard focus. Do not use `disabled` for it, since
   a disabled button loses the focus.
4. **Every control has an accessible name.** Inputs are label-associated
   (previous section). An icon-only button (no visible text) needs
   `attribute("aria-label", "…")` — e.g. a ✕ close or 🗑 delete.
5. **Selection state is exposed, not just painted.** A toggle/segmented
   control built from buttons sets `aria-pressed`; a chosen tab sets
   `aria-selected`/`aria-current`. Color or a border alone is not a
   state a screen reader can read. Prefer `Toggle`/`ToggleGroup`/`Tabs`,
   which set these.
6. **Keyboard works.** Anything clickable is a real `button`/`a`
   (focusable + Enter/Space), never an `onClick` on a `div`/`span`. Don't
   remove the focus ring without replacing it (see the `ui-design`
   skill). When the focused button leaves the page, alone or with its row,
   form, dialog or popover, the framework moves the focus to a near place:
   the next or previous row, a heading in what replaced the button, what had
   the focus when the form, dialog or popover appeared, what replaced the
   button, the row it was in, a control beside it, or the heading above, so
   give each section a heading. Opening another page is the exception: it
   starts with no focus.

This is a floor, not a full audit — no ARIA authoring beyond the above,
and no automated a11y test suite is required.

## ⚠️ Dispatch is NOT confirmation — success derives from the handle

`form.submit` / `handle.run` only DISPATCH the command. The server can
still reject it (validation, uniqueness conflict, permission, offline).
Never declare success at dispatch time:

<!-- compile-check-skip: the BROKEN example is not meant to compile -->
```scala
// ❌ BROKEN — parallel boolean flips the moment the command is EMITTED.
// A server rejection lands its errors on a form that is no longer
// rendered: the user sees the success screen while nothing was saved.
case class Model(form: ..., submitted: Boolean = false)
case Msg.Submit =>
  val (form, out) = m.form.submit(viewer.actor, db, authContext)
  (m.copy(form = form, submitted = true), out)
def view(m: Model) = if m.submitted then successView else formView(m)
```

The handle already carries the whole lifecycle — derive every UI state
from it; a parallel `submitted`/`saved`/`done` boolean in the model is
always wrong:

<!-- compile-check-js -->
```scala
object LeadPage:
  final case class Model(
      form: CommandFormHandle[Schema, AuthContext, SubmitLeadCommand] =
        SubmitLeadCommand.form.clearOnConfirm
  )

  enum Msg:
    case Submit

  def update(
      m: Model,
      db: Db,
      viewer: Viewer,
      authContext: AuthContext,
      msg: Msg
  ): (Model, PageEffect[Msg, Schema, AuthContext]) = msg match
    case Msg.Submit =>
      val (form, effect) = m.form.submit(viewer.actor, db, authContext)
      (m.copy(form = form), effect)

  def view(m: Model, successView: Html[Msg], formView: Html[Msg]): Html[Msg] =
    if m.form.confirmed then successView else formView
```

- `handle.submitting` / `handle.pending` — in flight (label/lock the button).
- `handle.confirmed` — one-shot success, set by the shell when the server
  confirms, cleared by the next `submit`/`run` or field edit (`setInput`,
  `setDraft`, `setValue`, the other `set*Input`). `clearConfirmed`
  dismisses it manually (e.g. closing a "Saved ✓" hint).
- Rejections land on the handle (previous section) — the form stays on
  screen so they have somewhere to render.

Navigation after success (or any richer post-confirmation behavior)
goes in the `commandConfirmed` hook in `App.scala`, guarded by the
command via `confirmed.is` — never by reading `handle.lastReqId` (the
shell clears it before the hook runs). Pair it with the originating
handle's `confirmed` flag: the unlock just set it, and without that
ownership guard a confirmation arriving after the user navigated away
and back would fire on a fresh model that never dispatched anything:

<!-- compile-check-skip: an override, which compiles only inside the App object -->
```scala
override def commandConfirmed[M](
    page: Page[M],
    confirmed: ConfirmedCommand
): Option[(M, PageEffect[PageMsg, Schema, AuthContext])] =
  page match
    case Page.Booking(pm) if confirmed.is(CreateBookingCommand) && pm.create.confirmed =>
      Some((pm.copy(step = BookingPage.Step.Success), PageEffect.None))
    case _ => None
```

The hook can update only the current page's model. Use
`PageEffect.Navigate(AppRoutes.table.urlFor[Page.ItemDetail](ref))` when confirmation should enter
another page; the shell then runs initialization, changes the page epoch,
and updates browser history.

## ⚠️ Boolean HTML attrs (`disabled`, `checked`, `readonly`, `required`)

In Tyrian 0.14, `disabled := someBoolean` **does NOT compile**: HTML has
presence/absence, not `disabled="false"`. On a raw Tyrian element write
`disabled(isLocked)`, `required(isRequired)` or `readOnly(isLocked)`; each
renders the bare attribute when true and nothing when false. `marcel.ui`
components take `disabled = …` and `required = …` parameters.

`checked` is the exception: set the DOM property with `checked := isOn`. The
`checked(isOn)` attribute stops moving a checkbox once the user has toggled it.
`marcel.ui.Checkbox` already sets the property; `Switch` is a button that
renders its state as `aria-checked` and `data-state`.

<!-- compile-check-js -->
```scala
object RawCheckbox:
  def view[M](isOn: Boolean, onToggle: M): Html[M] =
    input(`type` := "checkbox", checked := isOn, onClick(onToggle))
```

Usually leave a submit button enabled: `form.submit` runs validation, puts field
errors on the handle, and emits nothing when invalid. For a "can't click" look,
drive the classes and keep the click path live so `validate` still runs:

<!-- compile-check-js -->
```scala
object SendButton:
  def view[M](isDraftEmpty: Boolean): Html[M] =
    Button(
      buttonType = ButtonType.Submit,
      cls = if isDraftEmpty then "opacity-50 cursor-not-allowed" else ""
    )(text("Send"))
```

## ⚠️ ZERO hand-written JavaScript anywhere in the app

This is hard, no-loopholes. The agent has been caught moving JS hacks
between locations to skirt narrower wordings — the rule is
location-independent. ALL of the following are equally forbidden:

- `js.eval(...)` with a string of JS.
- `<script>...</script>` blocks with custom logic in `web/index.html`
  or any other HTML file.
- Standalone `.js` files you wrote in `web/` (an unmodified vendored build
  under `web/assets/vendor/` is a dependency — the `js-integration` skill).
- Inline DOM-event handlers like `onclick="..."` in HTML attributes.
- `@JSExportTopLevel` Scala functions that exist only to be called
  from a `<script>` block.

The JavaScript in the app is what the skeleton ships (`boot.js`, the
framework-managed `tailwind.config.js`) plus **unmodified third-party builds
vendored under `web/assets/vendor/`**, loaded from `web/index.html` before
`app.js` and wrapped in a typed facade — the `js-integration` skill. You
write none: editing a vendored file or adding a shim beside it is
hand-written JS. Inline scripts do not execute under the app's Content
Security Policy.
Every focus, scroll, animation, observer, listener — written in Scala.

**For DOM side effects that the model can't express** (focus, scroll
position, writing the clipboard), the framework ships the port — the page
names a Scala value and nothing from `org.scalajs.dom`:

<!-- compile-check-js -->
```scala
import marcel.interop.*

object ShareCodePage:
  final case class Model(code: String, isSearchOpen: Boolean)

  enum Msg:
    case SearchOpened, CopyClicked, PasteClicked
    case Pasted(reply: ClipboardReply)

  def update(m: Model, msg: Msg): (Model, PageEffect[Msg, Schema, AuthContext]) = msg match
    case Msg.SearchOpened =>
      val focus = ElementPort.run(ElementCommand.Focus("search-input"))
      (m.copy(isSearchOpen = true), PageEffect.Run(focus))
    case Msg.CopyClicked =>
      (m, PageEffect.Run(ClipboardPort.run(ClipboardCommand.Write(m.code))))
    case Msg.PasteClicked =>
      (m, PageEffect.Run(ClipboardPort.request(ClipboardCommand.Read)(Msg.Pasted(_))))
    case Msg.Pasted(_) => (m, PageEffect.None)
```

`ElementPort` does `Focus`, `Blur`, `ScrollIntoView` and `SelectText` on an
element the page rendered, and waits for one Tyrian has not painted yet. `run`
is for a reply the page has nothing to do with; `request` names a message when
it does. `marcel app verify` rejects the
`Cmd.SideEffect(IO { dom… })` shape this used to prescribe. Setting input
values is NOT one of these — use controlled inputs.

**For reacting to state changes** (auto-scroll on new message, focus
when a value flips), the answer is ALWAYS the Tyrian update cycle:
store the old value in the Model, compare in `update`, and call the port when
it changes (`ElementPort.run(ElementCommand.ScrollIntoView("last-message"))`). NEVER `MutationObserver`, NEVER `setInterval` polling, NEVER
`addEventListener` on document/body for app-driven state. DOM-observer hacks
end in orphaned observers when Tyrian's vdom replaces nodes — and bypass type
checking, dead-code elimination, and source maps.

For a *user* DOM event Tyrian's built-in handlers don't cover, the listener is
a browser resource with a lifetime, so it is a `SubscriptionPort` returned from
`subscriptions` only in the states that want it. The framework ships the two
the guidance used to reach for:

<!-- compile-check-js -->
```scala
import cats.effect.IO
import marcel.interop.*

object PaletteShortcuts:
  enum Msg:
    case KeyPressed(press: KeyPress)

  def subscriptions(isPaletteOpen: Boolean): Sub[IO, Msg] =
    if isPaletteOpen then KeyPressPort.subscribe.map(Msg.KeyPressed(_)) else Sub.None
```

`KeyPressPort` emits every keydown with its modifiers, so a page matches the
combination it wants in `update`; `ViewportResizePort` emits `ViewportSize`.
Anything else — an observer, a media element, a third-party listener — is your
own port or widget (`js-integration`). NOT raw `addEventListener`, and not
`Sub.fromEvent` from the page: naming `dom.window` as its target is exactly
what the boundary check rejects.

**Imperative code with a lifetime or state** — a browser API (camera,
geolocation, observer, audio, WebRTC) or a third-party library (chart, map,
editor, decoder) — goes behind one of the two escape hatches: a custom
imperative widget in `js/widgets/` when it owns DOM, a port in `js/ports/`
when it does not. The page sees typed Scala values only, and
`marcel app verify` fails the build when it sees anything else:
the `js-integration` skill.

## Class attribute: `_class` (not `class`)

`class` is a Scala reserved word. Tyrian provides `\`class\``, `cls`,
`className`, and `_class` — pick one and be consistent. The skeleton
uses `_class`: `div(_class := "list")`.

## Annotate not-yet-used page params with `@unused`

A page's `view`/`update` carry the framework-supplied params (`m`, `db`,
`viewer`/`user`, `authContext`, `msg`) whether or not the current page
body reads them. The build runs with `-Wconf:any:error -Wunused:all`, so a param
you don't reference yet is a **compile error**, not a warning. Annotate
the ones you don't use with `@scala.annotation.unused` (the skeleton's
`HomePage.scala` shows this on `db`/`viewer`/`authContext`), and drop the
annotation once the real body reads the param:

<!-- compile-check-js -->
```scala
object GreetingPage:
  final case class Model(greeting: String)

  enum Msg:
    case NoOp

  def view(
      m: Model,
      @scala.annotation.unused db: Db,
      @scala.annotation.unused viewer: Viewer,
      @scala.annotation.unused authContext: AuthContext
  ): Html[Msg] = p(text(m.greeting))
```

The `App.scala` shell dispatchers (`viewPublic`/`viewAuthed`/…) do NOT
need this — they implement abstract members of `MarcelTyrianApp`, and
Scala 3 exempts override/implementation params from `-Wunused`.

## `Html.empty` for "render nothing"

When a branch or `Option.getOrElse` must yield an `Html[M]` but you want
nothing there, use `Html.empty` (from `marcel.ui.*`). `text("")` does NOT
work in that position — it is a `tyrian.Text` (`Elem[Nothing]`), not an
`Html[M]`, so it fails to typecheck wherever `Html[M]` is required:

<!-- compile-check-js -->
```scala
object OrderBadges:
  final case class Order(isPaid: Boolean, note: Option[String])

  def statusBadge[M](order: Order): Html[M] =
    if order.isPaid then Badge()(text("Paid")) else Html.empty

  def noteLine[M](order: Order): Html[M] =
    order.note.map(note => p(text(note))).getOrElse(Html.empty)
```

## Selects in command forms

`FormUi.select` takes a `NonEmptyList` of choices typed as the field's value:
`SelectOption(member.userId, member.name)` for a `RefTo[User]` field, an enum
case for an enum field. An optional field takes the type inside its `Option`.
Label the blank entry with `placeholder`, never with a `""`-valued choice. The
blank entry clears an optional field; pass `canClear = false` to keep an
optional field from being cleared.

A select field's value is one of the enabled choices, or blank. A value
missing from the choices, even the schema default or an edit form's row value,
shows the placeholder as a rejected selection until the user chooses again.
Compute the choices in one function and pass its result twice: to
`FormUi.select` in the view, and to `form.submit(_.field, choices)` in the
update. That `submit` refuses a value missing from the choices with a field
error and sends no command. Plain `form.submit` checks nothing about choices,
so a form with a select always submits with its choices.

The page decides each state of the choices before it calls either one. Data
loading (a live query `Pending`) and an empty list (`NonEmptyList.fromList`
returning `None`) are the page's branches, not the select's. Every action
backed by a choice list needs a message for the empty case. Cover it with a
scenario test whose setup leaves no candidate (`tests` skill).

A select over an editable field of the row (an assignee that is not the
owner field, a task's category) belongs to an edit form over a patch. Build
its choices from the row the form binds, read from the same `db`. With no other candidate, show a message and no form. Otherwise
the choices hold the row's current value, labelled for a former member when
it is no longer a candidate, and a Save without another choice emits nothing.

<!-- compile-check-js -->
```scala
import cats.data.NonEmptyList

object EditTaskAssignee:
  final case class Model(
      taskId: RefTo[TeamTask],
      assign: CommandFormHandle[Schema, AuthContext, AssignTaskCommand]
  )

  def init(taskId: RefTo[TeamTask]): Model =
    Model(taskId, AssignTaskCommand.form.editing(_.task, taskId))

  val assignee = FormPath.within[AssignTaskCommand](_.task)(_.assigneeId)

  enum Msg:
    case AssigneeChosen(observation: Select.Observation[String])
    case Save

  def assignees(
      roster: List[RosterMember],
      task: TeamTask
  ): Option[NonEmptyList[SelectOption[RefTo[User]]]] =
    val currentLabel = roster.find(_.userId == task.assigneeId).fold("A former member")(_.name)
    val others = roster.filterNot(_.userId == task.assigneeId)
    NonEmptyList
      .fromList(others.map(member => SelectOption(member.userId, member.name)))
      .map(SelectOption(task.assigneeId, currentLabel) :: _)

  def team(task: TeamTask): Live[List[RosterMember]] =
    TeamRosterQuery.watch(TeamRosterQuery(task.teamId))

  def view(model: Model, db: Db): Html[Msg] =
    (model.assign.bind(db), model.taskId.resolve(using db)) match
      case (SliceOne.Found(form), Some(task)) =>
        team(task).fold[Html[Msg]](p(text("Loading the team…"))) { roster =>
          assignees(roster, task) match
            case None => p(text("No other team member can take this task."))
            case Some(choices) =>
              Html.form(onSubmit(Msg.Save))(
                FormUi.selectPath(
                  form,
                  assignee,
                  choices,
                  required = true,
                  onInput = Msg.AssigneeChosen(_)
                ),
                FormUi.fieldErrorsPath(form, assignee),
                FormUi.submitButton(form, idle = "Save", busy = "Saving…")
              )
        }
      case (SliceOne.Absent, _) => p(text("This task is no longer available."))
      case _ => p(text("Loading…"))

  def update(model: Model, db: Db, msg: Msg): (Model, PageEffect[Msg, Schema, AuthContext]) =
    (model.assign.bind(db), model.taskId.resolve(using db)) match
      case (SliceOne.Found(form), Some(task)) =>
        msg match
          case Msg.AssigneeChosen(observation) =>
            (model.copy(assign = form.setSelectInput(assignee, observation)), PageEffect.None)
          case Msg.Save =>
            val roster = team(task).fold(List.empty[RosterMember])(identity)
            assignees(roster, task) match
              case Some(choices) =>
                val offered = NonEmptyList.one(form.choicesFor(assignee, choices))
                val (assign, effect) = form.submit(offered)
                (model.copy(assign = assign), effect)
              case None => (model, PageEffect.None)
      case _ => (model, PageEffect.None)
```

Reassigning the row's owner or moving it to another lifecycle state is its
own command, never a patch: the owner field and the lifecycle status never go
in a shape. Its form starts that field blank and shows the current value as
text outside the select; never prefill the value it replaces. Filter the
candidates before `NonEmptyList.fromList` so the current value is never a
choice; filtering the resulting `Option` keeps it whenever another candidate
exists:

<!-- compile-check-js -->
```scala
import cats.data.NonEmptyList

object TransferTask:
  def otherOwners(
      roster: List[RosterMember],
      currentOwner: RefTo[User]
  ): Option[NonEmptyList[SelectOption[RefTo[User]]]] =
    NonEmptyList.fromList(
      roster
        .filterNot(_.userId == currentOwner)
        .map(member => SelectOption(member.userId, member.name))
    )
```

A form with more than one select passes each field's choices, built with
`form.choicesFor`:
`form.submit(NonEmptyList.of(form.choicesFor(_.assigneeId, assignees),
form.choicesFor(_.reviewerId, reviewers)))`. With an actor check, pass
`actor, db, authContext` after the choices.

After a framework upgrade, if `FormUi.select` needs a `NonEmptyList` of typed
choices, or `unavailableLabel` or `FormUi.enumOptions` no longer exists,
follow `UPGRADING-SELECT-CHOICES.md` beside this skill.

For an enum field, `FormUi.enumChoices(form, _.status)` lists every case with
its translated label, typed as the enum; pass the same value to `submit`.
`FormUi.select` reports a `Select.Observation[String]` carrying a typed choice
or the browser's required-field rejection. In the page update, apply it to
the current handle with `form.setSelectInput(_.status, observation)`. A native
required-field rejection updates feedback and leaves the draft intact.
`SelectError.InvalidSelection` remains a field error and blocks submission
until the user chooses again. Keep
`FormUi.fieldErrors(form, _.status)` beside the control. Standalone `Select`
keeps `Select.State` with `onChange` and a plain `List` of options, since an
empty filter is valid, and renders its own translated error when that state
is `Left`.

A command-args field typed as a Scala 3 `enum` (with `derives EnumCodec`
on the enum) keeps its enum type end-to-end — the form derives a
`FieldDef.Enum` (a select over the case names), the wire carries the case
name, and the value decodes straight back to the enum. Don't downgrade an
enum to `Int`/`String` just to get a form field; model it as the enum.

## Common compile failures

- JVM import (`java.nio`, `http4s`) in `js/` or `shared/`
- Tyrian/scalajs import without `//> using target.platform scala-js` at
  the top of the file
- `org.scalajs.dom` or `scala.scalajs.js` in a page — `FRONTEND_BOUNDARY_VIOLATION`
  from `marcel app verify`. Call the framework's port, or put the
  code in a hatch (`js-integration`)
- Missing case in `enum Page` or `enum PageMsg`
- A stateful Page case whose `model` field type differs from its `Page[M]` type
- Returning `Page.X(...)` from an update or confirmation instead of the current model
- Matching shell protocol or retry messages in app code. Page UI and
  subscriptions emit `PageMsg`; app-global UI and subscriptions emit
  `AppMsg` through `AppViewMsg.App`. Neither app-facing surface exposes
  the shell's internal messages.

## Reference

- Tyrian docs: https://tyrian.indigoengine.io/documentation/
- Use the Context7 MCP for live API checks (`/websites/tyrian_indigoengine_io`).
