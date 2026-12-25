package marcel.test

import cats.data.NonEmptySet
import io.circe.{Json, parser}
import io.circe.syntax.*
import marcel.core.*
import marcel.policy.*
import marcel.values.*
import marcel.appaccess.*
import marcel.auth.{AuthPageText, PageTextContext}
import marcel.i18n.{CopyText, FrameworkCopy, Message, Messages}
import munit.FunSuite

import java.nio.charset.StandardCharsets
import java.nio.file.Files
import java.time.Instant
import java.util.concurrent.TimeUnit

import AppAccessFixtures.*

/** Runs the shipped people page in node on the server's real directory JSON. */
class PeoplePageSpec extends FunSuite:

  private val bia = Email.unsafe("bia@example.com")
  private val cy = Email.unsafe("cy@example.com")
  private val dee = Email.unsafe("dee@example.com")
  private val decidingPerson = Email.unsafe("o.brien+x@example.com")
  private val at = Instant.parse("2026-10-02T09:00:00Z")
  private val memberRole = LabeledRole(member, "Membro")
  private val leadRole = LabeledRole(lead, "Líder")

  private def entry(
      email: Email,
      standing: AccessStanding,
      roles: List[LabeledRole] = Nil,
      delivery: Option[InvitationDelivery] = None,
      applications: List[ApplicationRecord] = Nil,
      actions: List[PersonAction] = Nil
  ): PersonEntry = PersonEntry(email, standing, roles, delivery, applications, actions)

  private def directory(
      people: List[PersonEntry],
      assignableRoles: List[LabeledRole] = List(memberRole)
  ): Json =
    PeopleDirectory(people, canInvite = true, assignableRoles).asJson

  private val pageScript: String =
    val stream = getClass.getClassLoader.getResourceAsStream("marcel-auth/people.js")
    val raw = new String(stream.readAllBytes(), StandardCharsets.UTF_8)
    stream.close()
    AuthPageText.substitute(raw, Messages.source, PageTextContext.JavaScript) match
      case Right(script) => script
      case Left(failure) => throw AssertionError(failure.render)

  private def copy(text: CopyText[EmptyTuple]): String = Messages.source(Message(text))

  private val isNodeAvailable: Boolean =
    try
      val probe = new ProcessBuilder("node", "--version").redirectErrorStream(true).start()
      probe.waitFor(10, TimeUnit.SECONDS) && probe.exitValue() == 0
    catch case _: java.io.IOException => false

  private val harness: String = """
const fs = require('fs');
const [scriptPath, scenarioPath] = process.argv.slice(2);
const scenario = JSON.parse(fs.readFileSync(scenarioPath, 'utf8'));
class El {
  constructor(tag) {
    this.tag = tag; this.children = []; this.style = {}; this.className = '';
    this.textContent = ''; this.listeners = {}; this.disabled = false; this.checked = false;
  }
  appendChild(child) { this.children.push(child); return child; }
  append(...children) { children.forEach((child) => this.children.push(child)); }
  replaceChildren(...children) { this.children = children; }
  addEventListener(type, listener) { this.listeners[type] = listener; }
  descendants() { return this.children.flatMap((child) => [child, ...child.descendants()]); }
  querySelectorAll(selector) {
    const all = this.descendants();
    if (selector === 'button') return all.filter((node) => node.tag === 'button');
    if (selector === 'input:checked:not(:disabled)') {
      return all.filter((node) => node.tag === 'input' && node.checked && !node.disabled);
    }
    throw new Error('unsupported selector ' + selector);
  }
  close() {}
  showModal() {}
}
const byId = {};
global.document = {
  documentElement: { lang: 'en' },
  getElementById: (id) => (byId[id] = byId[id] || new El('#' + id)),
  createElement: (tag) => new El(tag)
};
global.location = { origin: 'http://app.test', pathname: '/auth/people' };
global.window = { location: { href: '' } };
const calls = [];
global.fetch = async (path, init) => {
  calls.push({ path, method: init.method, body: init.body === undefined ? null : init.body });
  const response = scenario.responses[Math.min(calls.length - 1, scenario.responses.length - 1)];
  return {
    status: response.status,
    ok: response.status >= 200 && response.status < 300,
    json: async () => response.body
  };
};
const realSetTimeout = setTimeout;
global.setTimeout = (callback) => realSetTimeout(callback, 0);
const pause = () => new Promise((resolve) => realSetTimeout(resolve, 20));
const personItem = (email) =>
  byId['people'].children.find((item) => item.children[0].children[0].textContent === email);
const buttonOf = (email, label) =>
  personItem(email).descendants().find((node) => node.tag === 'button' && node.textContent === label);
const rolesIn = (containerId) =>
  byId[containerId].descendants().filter((node) => node.tag === 'label')
    .map((label) => {
      const [box, text] = label.children;
      return {
        value: box.value, label: text.textContent, checked: box.checked, disabled: box.disabled
      };
    });
const run = async () => {
  eval(fs.readFileSync(scriptPath, 'utf8'));
  for (let i = 0; i < 40; i++) await pause();
  const dialogs = [];
  let invitePicker = [];
  for (const step of scenario.steps) {
    if (step.op === 'click') {
      buttonOf(step.person, step.label).listeners.click();
      if (step.twice) buttonOf(step.person, step.label).listeners.click();
    } else if (step.op === 'toggle') {
      const box = byId['confirm-roles'].descendants().find((node) => node.value === step.role);
      box.checked = !box.checked;
    } else if (step.op === 'snapshotDialog') {
      dialogs.push({
        title: byId['confirm-title'].textContent,
        body: byId['confirm-body'].textContent,
        roles: rolesIn('confirm-roles')
      });
    } else if (step.op === 'invite') {
      invitePicker = rolesIn('invite-roles');
      byId['invite-roles'].descendants().find((node) => node.value === step.role).checked = true;
      byId['invite-email'].value = step.email;
      await byId['invite-form'].listeners.submit({ preventDefault: () => {} });
    } else if (step.op === 'confirm') {
      await byId['confirm-button'].onclick();
    }
    for (let i = 0; i < 40; i++) await pause();
  }
  const people = byId['people'].children.map((item) => ({
    email: item.children[0].children[0].textContent,
    badges: item.children[0].children.slice(1).map((node) => ({
      text: node.textContent, className: node.className
    })),
    buttons: item.descendants().filter((node) => node.tag === 'button').map((node) => node.textContent),
    roles: item.children.filter((node) => node.tag === 'div' && node.className === 'meta')
      .map((node) => node.textContent),
    history: item.descendants().filter((node) => node.tag === 'details')
      .flatMap((node) => node.children.slice(1).map((line) => line.textContent))
  }));
  console.log(JSON.stringify({
    calls, dialogs, people, invitePicker,
    error: byId['error-message'].textContent,
    errorShown: byId['error-message'].style.display === 'block'
  }));
  process.exit(0);
};
run().catch((failure) => { console.error(String(failure.stack)); process.exit(1); });
"""

  private def click(person: Email, label: String, twice: Boolean = false): Json =
    Json.obj(
      "op" -> "click".asJson,
      "person" -> person.value.asJson,
      "label" -> label.asJson,
      "twice" -> twice.asJson
    )
  private def op(name: String, fields: (String, Json)*): Json =
    Json.obj(("op" -> name.asJson) +: fields*)
  private def reply(status: Int, body: Json): Json =
    Json.obj("status" -> status.asJson, "body" -> body)

  private final case class PageRun(raw: Json):
    private val cursor = raw.hcursor
    def calls: List[(String, String, Json)] =
      cursor
        .downField("calls")
        .as[List[Json]]
        .getOrElse(Nil)
        .map(call =>
          val fields = call.hcursor
          (
            fields.get[String]("method").getOrElse(""),
            fields.get[String]("path").getOrElse(""),
            fields
              .get[Option[String]]("body")
              .toOption
              .flatten
              .flatMap(parser.parse(_).toOption)
              .getOrElse(Json.Null)
          )
        )
    def requests(method: String): List[(String, Json)] =
      calls.collect { case (`method`, path, body) => (path, body) }
    def people: List[Json] = cursor.downField("people").as[List[Json]].getOrElse(Nil)
    def person(email: Email): Json =
      people.find(_.hcursor.get[String]("email") == Right(email.value)).getOrElse(Json.Null)
    def badges(email: Email): List[(String, String)] =
      person(email).hcursor
        .downField("badges")
        .as[List[Json]]
        .getOrElse(Nil)
        .map(badge =>
          (
            badge.hcursor.get[String]("text").getOrElse(""),
            badge.hcursor.get[String]("className").getOrElse("")
          )
        )
    def buttons(email: Email): List[String] =
      person(email).hcursor.get[List[String]]("buttons").getOrElse(Nil)
    def roles(email: Email): List[String] =
      person(email).hcursor.get[List[String]]("roles").getOrElse(Nil)
    def history(email: Email): List[String] =
      person(email).hcursor.get[List[String]]("history").getOrElse(Nil)
    def dialogs: List[Json] = cursor.downField("dialogs").as[List[Json]].getOrElse(Nil)
    def invitePicker: List[(String, String)] =
      cursor
        .downField("invitePicker")
        .as[List[Json]]
        .getOrElse(Nil)
        .map(role =>
          (
            role.hcursor.get[String]("label").getOrElse(""),
            role.hcursor.get[String]("value").getOrElse("")
          )
        )
    def error: Option[String] =
      Option.when(cursor.get[Boolean]("errorShown").contains(true))(
        cursor.get[String]("error").getOrElse("")
      )

  private def runPage(responses: List[Json], steps: List[Json] = Nil): PageRun =
    assume(isNodeAvailable, "node is not installed")
    val directoryPath = Files.createTempDirectory("people-page")
    val harnessFile = directoryPath.resolve("harness.js")
    val scriptFile = directoryPath.resolve("people.js")
    val scenarioFile = directoryPath.resolve("scenario.json")
    Files.writeString(harnessFile, harness)
    Files.writeString(scriptFile, pageScript)
    Files.writeString(
      scenarioFile,
      Json.obj("responses" -> responses.asJson, "steps" -> steps.asJson).noSpaces
    )
    val process = new ProcessBuilder(
      "node",
      harnessFile.toString,
      scriptFile.toString,
      scenarioFile.toString
    ).redirectErrorStream(true).start()
    val output = new String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8)
    assert(process.waitFor(60, TimeUnit.SECONDS), "page run timed out")
    assertEquals(process.exitValue(), 0, output)
    PageRun(parser.parse(output.linesIterator.toList.last).fold(throw _, identity))

  private val failed = copy(FrameworkCopy.peopleDeliveryFailed)
  private val pending = copy(FrameworkCopy.peopleDeliveryPending)
  private val delivered = copy(FrameworkCopy.peopleDeliveryDelivered)

  private val everyKindOfEntry = directory(
    List(
      entry(
        bia,
        AccessStanding.Invited,
        List(memberRole),
        Some(InvitationDelivery.Failed),
        actions = List(PersonAction.ResendInvitation, PersonAction.Remove)
      ),
      entry(
        cy,
        AccessStanding.Active,
        List(leadRole, memberRole),
        actions = List(PersonAction.ChangeRoles, PersonAction.Remove)
      ),
      entry(
        dee,
        AccessStanding.NeverAdmitted,
        applications = List(
          ApplicationRecord(at, ApplicationResult.Blocked, Some(decidingPerson), at),
          ApplicationRecord(at, ApplicationResult.BlockLifted, None, at)
        ),
        actions = List(PersonAction.Approve)
      )
    )
  )

  test("the directory is encoded with plain strings for every enum the page reads"):
    val first = everyKindOfEntry.hcursor.downField("people").downN(0)
    assertEquals(first.get[String]("delivery"), Right("Failed"))
    assertEquals(first.get[String]("standing"), Right("Invited"))
    assertEquals(first.get[List[String]]("actions"), Right(List("ResendInvitation", "Remove")))
    assertEquals(
      first.downField("roles").as[List[Json]],
      Right(List(Json.obj("scope" -> member.value.asJson, "label" -> "Membro".asJson)))
    )
    val third = everyKindOfEntry.hcursor.downField("people").downN(2)
    assertEquals(third.downField("applications").downN(0).get[String]("result"), Right("Blocked"))
    assertEquals(
      third.downField("applications").downN(1).get[Option[String]]("decidedBy"),
      Right(None)
    )
    assertEquals(
      third.downField("applications").downN(0).get[Long]("decidedAt"),
      Right(at.toEpochMilli)
    )

  test("the page shows delivery badges, warns on failure and renders the history"):
    val page = runPage(List(reply(200, everyKindOfEntry)))
    assertEquals(page.badges(bia), List(("Invited", "badge"), (failed, "badge warn")))
    assertEquals(page.buttons(bia), List("Send again", "Remove"))
    assertEquals(page.buttons(cy), List("Change roles", "Remove"))
    assertEquals(page.roles(bia), List("Membro"))
    assertEquals(page.roles(cy), List("Líder, Membro"))
    assertEquals(page.history(dee).size, 2)
    assert(page.history(dee).head.contains("by o.brien+x@example.com"), page.history(dee).head)
    assert(page.history(dee)(1).contains(copy(FrameworkCopy.peopleDecidedByModeChange)))
    assertEquals(page.error, None)

  test("the page refreshes while an invitation email is pending and then stops"):
    val waiting = directory(
      List(entry(bia, AccessStanding.Invited, delivery = Some(InvitationDelivery.Pending)))
    )
    val sent = directory(
      List(entry(bia, AccessStanding.Invited, delivery = Some(InvitationDelivery.Sent)))
    )
    val settles = runPage(List(reply(200, waiting), reply(200, waiting), reply(200, sent)))
    assertEquals(settles.requests("GET").size, 3)
    assertEquals(settles.badges(bia).last._1, delivered)
    val neverSettles = runPage(List(reply(200, waiting)))
    assertEquals(neverSettles.requests("GET").size, 11)
    assertEquals(neverSettles.badges(bia).last._1, pending)

  test("the invite picker shows role labels and the invitation sends the chosen scope"):
    val withRoles = directory(Nil, assignableRoles = List(leadRole, memberRole))
    val page = runPage(
      List(reply(200, withRoles), reply(204, Json.Null), reply(200, withRoles)),
      List(op("invite", "role" -> member.value.asJson, "email" -> bia.value.asJson))
    )
    assertEquals(page.invitePicker, List(("Líder", lead.value), ("Membro", member.value)))
    assertEquals(
      page.requests("POST"),
      List(
        (
          "http://app.test/__marcel/auth/api/people",
          Json.obj("email" -> bia.value.asJson, "roles" -> List(member.value).asJson)
        )
      )
    )

  test("changing roles shows roles outside the actor's authority as fixed"):
    val page = runPage(
      List(reply(200, everyKindOfEntry), reply(204, Json.Null), reply(200, everyKindOfEntry)),
      List(
        click(cy, "Change roles"),
        op("snapshotDialog"),
        op("toggle", "role" -> member.value.asJson),
        op("confirm")
      )
    )
    val roles = page.dialogs.head.hcursor.downField("roles").as[List[Json]].getOrElse(Nil)
    assertEquals(
      roles.map(role =>
        (
          role.hcursor.get[String]("value"),
          role.hcursor.get[String]("label"),
          role.hcursor.get[Boolean]("checked"),
          role.hcursor.get[Boolean]("disabled")
        )
      ),
      List(
        (Right(member.value), Right("Membro"), Right(true), Right(false)),
        (Right(lead.value), Right("Líder"), Right(true), Right(true))
      )
    )
    assertEquals(
      page.requests("PUT").map(_._2),
      List(Json.obj("roles" -> List.empty[String].asJson))
    )

  test("restoring pre-checks only roles the actor can give and says so when there are none"):
    val removed = directory(
      List(
        entry(
          cy,
          AccessStanding.Removed,
          List(leadRole, memberRole),
          actions = List(PersonAction.Restore)
        ),
        entry(dee, AccessStanding.Removed, List(leadRole), actions = List(PersonAction.Restore))
      )
    )
    val page = runPage(
      List(reply(200, removed), reply(204, Json.Null), reply(200, removed)),
      List(
        click(cy, "Restore"),
        op("snapshotDialog"),
        op("confirm"),
        click(dee, "Restore"),
        op("snapshotDialog")
      )
    )
    val first = page.dialogs.head.hcursor
    assertEquals(first.get[String]("body"), Right(copy(FrameworkCopy.peopleRestoreBody)))
    assertEquals(
      first.downField("roles").as[List[Json]].getOrElse(Nil).map(_.hcursor.get[Boolean]("checked")),
      List(Right(false), Right(true))
    )
    assertEquals(
      page.requests("POST").map(_._2),
      List(Json.obj("confirmedRoles" -> List(member.value).asJson))
    )
    assertEquals(
      page.dialogs(1).hcursor.get[String]("body"),
      Right(copy(FrameworkCopy.peopleRestoreBodyNoRoles))
    )

  test("a double click sends one request and a failed action still refreshes the list"):
    val page = runPage(
      List(reply(200, everyKindOfEntry), reply(422, Json.obj()), reply(200, everyKindOfEntry)),
      List(click(bia, "Send again", twice = true))
    )
    assertEquals(
      page.requests("POST").map(_._1),
      List("http://app.test/__marcel/auth/api/people/bia%40example.com/invitation")
    )
    assertEquals(page.requests("GET").size, 2)
    assertEquals(page.error, Some(copy(FrameworkCopy.serverError)))

  test("a request the server calls malformed shows the invalid input message"):
    val page = runPage(
      List(reply(200, everyKindOfEntry), reply(400, Json.obj()), reply(200, everyKindOfEntry)),
      List(click(bia, "Send again"))
    )
    assertEquals(page.error, Some(copy(FrameworkCopy.peopleInvalidInput)))

  test("an error code for the last manager is explained"):
    val error = Json.obj(
      "errors" -> List(Json.obj("code" -> "WOULD_LEAVE_NO_MANAGER".asJson)).asJson
    )
    val page = runPage(
      List(reply(200, everyKindOfEntry), reply(422, error), reply(200, everyKindOfEntry)),
      List(click(bia, "Send again"))
    )
    assertEquals(page.error, Some(copy(FrameworkCopy.wouldLeaveNoManager)))

  test("an action the page does not know fails visibly instead of becoming a restore"):
    val unknown = everyKindOfEntry.hcursor
      .downField("people")
      .downN(0)
      .downField("actions")
      .withFocus(_ => List("Frobnicate").asJson)
      .top
      .getOrElse(Json.Null)
    val page = runPage(List(reply(200, unknown)))
    assertEquals(page.error, Some(copy(FrameworkCopy.serverError)))

  private def labelKeys(mapName: String): Set[String] =
    val start = pageScript.indexOf(s"const $mapName = {")
    assert(start >= 0, s"no $mapName in people.js")
    val block = pageScript.substring(start, pageScript.indexOf("};", start))
    block.linesIterator.drop(1).map(_.trim.takeWhile(_ != ':')).filter(_.nonEmpty).toSet

  private def namesOf(values: Array[? <: reflect.Enum]): Set[String] =
    values.map(_.toString).toSet

  test("every value the server can send has a label in the page"):
    assertEquals(labelKeys("actionLabels"), namesOf(PersonAction.values))
    assertEquals(labelKeys("standingLabels"), namesOf(AccessStanding.values))
    assertEquals(labelKeys("deliveryLabels"), namesOf(InvitationDelivery.values))
    assertEquals(labelKeys("historyLabels"), namesOf(ApplicationResult.values))

  test("every refusal a people operation can answer with has an error label"):
    val roles = NonEmptySet.one(owner)
    val refusals: List[AccessRefusal] =
      List(
        AuthorityRefusal.CannotInvite,
        AuthorityRefusal.CannotDecideApplications,
        AuthorityRefusal.CannotManagePeople,
        AuthorityRefusal.CannotViewPeople,
        AuthorityRefusal.TargetOutsideAuthority(roles),
        AuthorityRefusal.RolesOutsideAuthority(roles)
      ).map(AccessRefusal.Unauthorized(_)) ++
        AccessStanding.values.toList.map(AccessRefusal.Conflict(_)) ++
        List(
          AccessRefusal.InvitationLimitReached,
          AccessRefusal.InvitationsUnavailable,
          AccessRefusal.WouldLeaveNoManager
        )
    val codes = refusals.map(_.toOperationError).map {
      case OperationError.Permission(code, _, _) => code
      case OperationError.Conflict(_, code, _, _) => code
      case other => fail(s"unexpected error shape: $other")
    }
    assertEquals(labelKeys("errorLabels"), codes.toSet)
