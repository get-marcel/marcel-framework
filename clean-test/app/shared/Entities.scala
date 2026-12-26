package app

import io.circe.Json
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.read.*
import marcel.rules.*
import marcel.values.*

import java.time.{Instant, LocalDate, LocalTime, YearMonth}

// Every entity declares the runtime-owned `id`, `createdAt`, and `updatedAt` fields and extends
// `Entity[Self]`. `update` and `delete` are reserved for the framework's value extensions.
//
// `@ownedBy("ownerId")` makes a required `RefTo[User]` runtime-stamped and immutable. Pair it with
// `WriteRule.ownedBy[E]`; ownership annotation alone does not authorize writes.
//
// Domain primitives validate without rewriting. Marcel forms trim; other raw-string boundaries
// must trim before parsing presence-carrying strings.
//
// App timestamps are `Instant` and entities derive `MarcelCodec`: storage uses epoch millis, while
// Circe's default `Codec.AsObject` emits ISO strings that fail `FieldDef.DateTime` self-checks.
//
// `RefTo[E]` fields end in `Id` so the macro can derive their resolved accessor. Stored Scala enums
// derive `EnumCodec`; ordinary sum derivation emits tagged objects instead of the required string.
//
// `@uniqueKeys` is enforced by the writer before append; handlers must not catch or emulate it.

// `@unbounded` entities never ship whole to the browser; their client API exposes hydrated slices
// rather than `.all` or `.where`.

// Declare lifecycle edges with `Transitions`; the writer then enforces them on every write path.
// A declaration publishes no endpoint, so each exposed transition still needs a registered handler.

@ownedBy("ownerId")
// marcel-contract:start ShoppingItem
// Generated from .studio/app-contract.json; local edits will be replaced.
// Entity: Shopping item
// Definition: One thing a person wants to buy.
// marcel-contract:end
case class ShoppingItem(
    id: RefTo[ShoppingItem],
    createdAt: Instant,
    updatedAt: Instant,
    ownerId: RefTo[User],
    name: NonEmptyString,
    isBought: Boolean
) extends Entity[ShoppingItem] derives MarcelCodec, MarcelEntity:
  def owner(using db: Db): Option[User] = ownerId.resolve

object ShoppingItem extends MarcelEntityCompanion[ShoppingItem]

case class NewShoppingItem(
    name: NonEmptyString,
    isBought: Boolean
) derives MarcelCodec

// Scala 3 named tuples require at least two elements; use a case class for a single-entity schema.
case class Schema(shoppingItems: ShoppingItem)

type Db = TypedDb[Schema]

// One precomputed value drives both read visibility and command authorization.
type AuthContext = AppAccess.AuthContext

type Authed[A] = CommandSpec[Schema, AuthContext, A, User]
type Public[A] = CommandSpec[Schema, AuthContext, A, Unit]

type AuthedQuery[A, R] = QuerySpec[Schema, AuthContext, A, User, R]
type PublicQuery[A, R] = QuerySpec[Schema, AuthContext, A, Unit, R]

type AuthedLiveQuery[A, R] = LiveQuerySpec[Schema, AuthContext, A, User, R]
type PublicLiveQuery[A, R] = LiveQuerySpec[Schema, AuthContext, A, Unit, R]
