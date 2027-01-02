// Fixture for `<!-- compile-check-js -->` examples in skeleton skill docs.
// The check compiles this with the real Marcel Scala.js library, Tyrian, and the skeleton's own
// `shared/` sources — so `Schema`, `Db` and `AuthContext` in a page snippet are the real types a
// generated app names, not stand-ins.

package app

import cats.data.NonEmptyList
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.forms.*
import marcel.policy.*
import marcel.read.*
import marcel.values.*
import marcel.page.*
import marcel.effects.Clock
// Fails if a marcel subpackage named `app` hides the app's own package.
import app.Copy

import java.time.Instant

object SkillSnippetJsFixture

final case class AppState()

enum Page[+M]:
  case Home(model: HomePage.Model) extends Page[HomePage.Model], PublicPage
  case About extends Page[Nothing], PublicPage

enum PageMsg:
  case Home(m: HomePage.Msg)

object HomePage:
  final case class Model()

  enum Msg:
    case NoOp

  def update(
      model: Model,
      db: Db,
      viewer: Viewer,
      authContext: AuthContext,
      msg: Msg
  ): (Model, PageEffect[Msg, Schema, AuthContext]) = (model, PageEffect.None)

enum ChatRole:
  case User, Assistant

final case class ChatMessage(role: ChatRole, content: String)

// Mirrors the server-query skill's shared spec for its page snippet.
final case class SearchProductsArgs(term: NonEmptyString) derives MarcelCodec

final case class ProductHit(name: String, priceCents: MoneyCents["USD"]) derives MarcelCodec

final case class SearchResult(hits: List[ProductHit]) derives MarcelCodec

object SearchProductsQuerySpec extends AuthedQuery[SearchProductsArgs, SearchResult]:
  def access = AccessRule.authenticated[Schema, SearchProductsArgs]

// Keep equal to the live-query skill's spec; its page snippet reads it.
final case class ConfirmedAppointmentCountQuery(from: Instant, until: Instant) derives MarcelCodec

object ConfirmedAppointmentCountQuery extends AuthedLiveQuery[ConfirmedAppointmentCountQuery, Int]:
  def access = AccessRule.authenticated[Schema, ConfirmedAppointmentCountQuery]

// Keep equal to the guide's history example; frontend-tyrian's page reads it.
final case class Task()

final case class DueDateChange(
    at: Instant,
    changedById: Option[RefTo[User]],
    dueAtChange: FieldChange[Option[Instant]]
)

object TaskRepository:
  def dueDateChanges(taskId: RefTo[Task])(using db: Db): SliceOne[NonEmptyList[DueDateChange]] =
    SliceOne.Pending

// Stands in for a Repository read of the users-and-auth skill's UserProfile.
object UserProfileRepository:
  def nameOf(userId: RefTo[User])(using db: Db): Option[String] = None

final case class CreateItemCommand(name: String) derives MarcelCodec

object CreateItemCommand extends Authed[CreateItemCommand]:
  def access = AccessRule.authenticated[Schema, CreateItemCommand]
  def validate(args: CreateItemCommand, db: Db, clock: Clock) = Nil
  def optimisticHint(args: CreateItemCommand, db: Db) = Nil

final case class Item(
    id: RefTo[Item],
    createdAt: Instant,
    updatedAt: Instant,
    name: String,
    notes: Option[String]
) extends Entity[Item] derives MarcelCodec, MarcelEntity

final case class ItemDetails(name: String, notes: Option[String]) extends PatchShape[Item]
    derives PatchSchema

final case class UpdateItemCommand(item: Patch[ItemDetails]) derives MarcelCodec

object UpdateItemCommand extends Authed[UpdateItemCommand]:
  def access = AccessRule.authenticated[Schema, UpdateItemCommand]
  override def whenDataChangedSinceSeen(conflict: Conflict[UpdateItemCommand]) = Overwrite
  def validate(args: UpdateItemCommand, db: Db, clock: Clock) = Nil
  def optimisticHint(args: UpdateItemCommand, db: Db) = List(EventDraft.updateEntity(args.item))

final case class RosterMember(userId: RefTo[User], name: String) derives MarcelCodec

final case class TeamTask(
    id: RefTo[TeamTask],
    createdAt: Instant,
    updatedAt: Instant,
    teamId: String,
    assigneeId: RefTo[User]
) extends Entity[TeamTask] derives MarcelCodec, MarcelEntity:
  def assignee(using db: Db): Option[User] = assigneeId.resolve

final case class TaskAssignee(assigneeId: RefTo[User]) extends PatchShape[TeamTask]
    derives PatchSchema

final case class TeamRosterQuery(teamId: String) derives MarcelCodec

object TeamRosterQuery extends AuthedLiveQuery[TeamRosterQuery, List[RosterMember]]:
  def access = AccessRule.authenticated[Schema, TeamRosterQuery]

final case class AssignTaskCommand(task: Patch[TaskAssignee]) derives MarcelCodec

object AssignTaskCommand extends Authed[AssignTaskCommand]:
  def access = AccessRule.authenticated[Schema, AssignTaskCommand]
  override def whenDataChangedSinceSeen(conflict: Conflict[AssignTaskCommand]) = Overwrite
  def validate(args: AssignTaskCommand, db: Db, clock: Clock) = Nil
  def optimisticHint(args: AssignTaskCommand, db: Db) = List(EventDraft.updateEntity(args.task))

final case class RemoveTagCommand(tag: String) derives MarcelCodec

object RemoveTagCommand extends Authed[RemoveTagCommand]:
  def access = AccessRule.authenticated[Schema, RemoveTagCommand]
  def validate(args: RemoveTagCommand, db: Db, clock: Clock) = Nil
  def optimisticHint(args: RemoveTagCommand, db: Db) = Nil

final case class SubmitLeadCommand(email: String) derives MarcelCodec

object SubmitLeadCommand extends Public[SubmitLeadCommand]:
  def access = AccessRule.public[Schema, SubmitLeadCommand]
  def validate(args: SubmitLeadCommand, db: Db, clock: Clock) = Nil
  def optimisticHint(args: SubmitLeadCommand, db: Db) = Nil
