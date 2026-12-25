package marcel.test

import java.time.Instant

import marcel.effects.{PresenceRegistry, PresenceSecret}
import munit.FunSuite

/** Unit coverage for the in-memory presence registry — the core state machine behind the native
  * `connections` capability. The registry is a process-global, so each test clears it first (and
  * these must not run in parallel in one JVM).
  *
  * `bind` returns a [[PresenceRegistry.BindResult]] carrying the wake generation; `unbind` takes
  * that generation back and no-ops when it predates the current one (a restored zombie connection's
  * finalizer — see the wake-reset tests below). `gen` is the shorthand for the current generation
  * when a test doesn't care about staleness.
  */
class PresenceRegistrySpec extends FunSuite:

  override def beforeEach(context: BeforeEach): Unit = PresenceRegistry.clear()

  private val Grace = PresenceRegistry.GraceMillis
  private def gen: Long = PresenceRegistry.generation

  test("bind/unbind report only the 0<->1 transitions") {
    assert(PresenceRegistry.bind("ana").was0to1, "first bind is 0→1")
    assert(!PresenceRegistry.bind("ana").was0to1, "second bind is 1→2, not a transition")
    assert(!PresenceRegistry.unbind("ana", Instant.EPOCH, gen), "2→1 is not a transition")
    assert(PresenceRegistry.unbind("ana", Instant.EPOCH, gen), "1→0 is the offline transition")
  }

  test("isOnline / online reflect the refcount") {
    assert(!PresenceRegistry.isOnline("ana"))
    PresenceRegistry.bind("ana"): Unit
    PresenceRegistry.bind("bob"): Unit
    assert(PresenceRegistry.isOnline("ana"))
    assertEquals(PresenceRegistry.online, Set("ana", "bob"))
    PresenceRegistry.unbind("bob", Instant.EPOCH, gen): Unit
    assertEquals(PresenceRegistry.online, Set("ana"))
  }

  test("multi-tab: same subject on two connections stays online until the last unbind") {
    PresenceRegistry.bind("ana"): Unit // tab A
    PresenceRegistry.bind("ana"): Unit // tab B
    assert(
      !PresenceRegistry.unbind("ana", Instant.EPOCH, gen),
      "closing one tab is not a transition"
    )
    assert(PresenceRegistry.isOnline("ana"), "still online with one tab left")
    assert(PresenceRegistry.unbind("ana", Instant.EPOCH, gen), "closing the last tab flips offline")
    assert(!PresenceRegistry.isOnline("ana"))
  }

  test("unbind past 1→0 never goes negative or re-reports a transition") {
    PresenceRegistry.bind("ana"): Unit
    assert(PresenceRegistry.unbind("ana", Instant.EPOCH, gen))
    assert(
      !PresenceRegistry.unbind("ana", Instant.EPOCH, gen),
      "a spurious extra unbind is not a transition"
    )
    assert(!PresenceRegistry.isOnline("ana"))
  }

  test("claim: pinned while online, then graced, then reaped") {
    PresenceRegistry.register("secretA", "ana", now = Instant.EPOCH)
    // Registered but not yet announced: claimable within the grace window.
    assertEquals(PresenceRegistry.claim("secretA", Instant.EPOCH), Some("ana"))
    PresenceRegistry.bind("ana"): Unit
    // Pinned while online: claimable even long past the grace window.
    assertEquals(PresenceRegistry.claim("secretA", Instant.ofEpochMilli(Grace * 10)), Some("ana"))
    // Goes offline at t=Grace*10 → grace re-armed to Grace*10 + Grace.
    PresenceRegistry.unbind("ana", Instant.ofEpochMilli(Grace * 10), gen): Unit
    assertEquals(
      PresenceRegistry.claim("secretA", Instant.ofEpochMilli(Grace * 10 + 1)),
      Some("ana"),
      "within grace"
    )
    assertEquals(
      PresenceRegistry.claim("secretA", Instant.ofEpochMilli(Grace * 12)),
      None,
      "past grace → reaped"
    )
    assertEquals(
      PresenceRegistry.claim("secretA", Instant.ofEpochMilli(Grace * 12)),
      None,
      "and gone"
    )
  }

  test("claim: unknown secret is None") {
    assertEquals(PresenceRegistry.claim("nope", Instant.EPOCH), None)
  }

  test("resetCountsOnWake zeroes counts, bumps the generation, keeps the secret→subject map") {
    PresenceRegistry.register("secretA", "ana", now = Instant.EPOCH)
    val before = PresenceRegistry.bind("ana")
    assert(PresenceRegistry.isOnline("ana"))
    PresenceRegistry.resetCountsOnWake()
    assert(!PresenceRegistry.isOnline("ana"), "counts cleared (dead sockets)")
    assertEquals(PresenceRegistry.generation, before.generation + 1, "generation bumped")
    // The secret still resolves (client re-announces the same one after wake).
    assertEquals(PresenceRegistry.claim("secretA", Instant.EPOCH), Some("ana"))
  }

  test("ghost scenario: without wake-reset a restored count never flips back offline") {
    // A microVM RAM restore revives `counts` for a subject whose TCP socket is already dead: the
    // registry says count=1 but no live connection backs it. Reproduce by binding and then NOT
    // unbinding (the socket "died" across the snapshot).
    PresenceRegistry.register("secretA", "ana", now = Instant.EPOCH)
    PresenceRegistry.bind("ana"): Unit // count 1 — captured live in the snapshot
    // (restore: the process comes back with count still 1, but the socket is gone)

    // The reconnecting client re-announces the same secret and binds a FRESH connection. Without a
    // reset this is a stale 1→2 (no online delta), and its later close is 2→1 (no offline delta) —
    // the subject is online forever. Assert that ghost first:
    assert(
      !PresenceRegistry.bind("ana").was0to1,
      "stale count makes the re-announce a no-delta 1→2"
    )
    assert(
      !PresenceRegistry.unbind("ana", Instant.EPOCH, gen),
      "and the close is a no-delta 2→1 — forever ghost"
    )
    assert(PresenceRegistry.isOnline("ana"), "subject wrongly stays online (the bug)")

    PresenceRegistry.resetCountsOnWake()
    assert(!PresenceRegistry.isOnline("ana"), "reset clears the ghost count")
    assertEquals(
      PresenceRegistry.claim("secretA", Instant.EPOCH),
      Some("ana"),
      "secret survives for re-announce"
    )

    // Post-reset the reconnect rebuilds cleanly: 0→1 online on announce, 1→0 offline on close.
    assert(PresenceRegistry.bind("ana").was0to1, "re-announce after reset is a real 0→1 online")
    assert(PresenceRegistry.isOnline("ana"))
    assert(
      PresenceRegistry.unbind("ana", Instant.EPOCH, gen),
      "closing the tab is a real 1→0 offline"
    )
    assert(!PresenceRegistry.isOnline("ana"), "no permanent ghost")
  }

  test("zombie finalizer: an unbind from before the wake-reset cannot touch a fresh binding") {
    // The restore revives the CONNECTION OBJECTS too, not just the counts: a zombie connection's
    // finalizer (dead-socket I/O error / watchdog) fires seconds AFTER the router's wake-reset,
    // carrying the pre-reset generation. Without the generation check it would decrement the
    // re-connected client's fresh count → spurious 1→0 offline until the next reconnect.
    val zombie = PresenceRegistry.bind("ana") // gen G, captured in the snapshot
    PresenceRegistry.resetCountsOnWake() // wake: counts cleared, gen G+1

    // The client re-connects and re-announces BEFORE the zombie's finalizer fires.
    val fresh = PresenceRegistry.bind("ana")
    assert(fresh.was0to1, "the re-announce is a real 0→1 online")
    assertEquals(fresh.generation, zombie.generation + 1, "fresh binding carries the new gen")

    // The zombie finalizer fires late, with its pre-reset generation: complete no-op.
    assert(
      !PresenceRegistry.unbind("ana", Instant.EPOCH, zombie.generation),
      "a stale-generation unbind reports no transition"
    )
    assert(PresenceRegistry.isOnline("ana"), "the fresh binding's count is untouched (still 1)")

    // The real connection closing later is still a genuine 1→0 offline.
    assert(
      PresenceRegistry.unbind("ana", Instant.EPOCH, fresh.generation),
      "current-gen unbind still works"
    )
    assert(!PresenceRegistry.isOnline("ana"))
  }

  test("zombie finalizer: a stale unbind does not re-arm the grace window either") {
    // A stale unbind must have ZERO effect — including grace. The subject went offline at the
    // wake-reset; its secret's claimability must expire on the post-wake clock, not be extended by
    // a dead connection's late finalizer.
    PresenceRegistry.register("secretA", "ana", now = Instant.EPOCH)
    val zombie = PresenceRegistry.bind("ana")
    PresenceRegistry.resetCountsOnWake()
    // Late zombie unbind at t=Grace*10 — were it not stale, it would re-arm grace to Grace*11.
    assert(!PresenceRegistry.unbind("ana", Instant.ofEpochMilli(Grace * 10), zombie.generation))
    assertEquals(
      PresenceRegistry.claim("secretA", Instant.ofEpochMilli(Grace * 10)),
      None,
      "the secret expired on its original clock — the stale unbind did not extend it"
    )
  }

  test("double wake-reset: bindings from before either reset stay invalidated") {
    val old = PresenceRegistry.bind("ana") // gen G
    PresenceRegistry.resetCountsOnWake() // gen G+1
    PresenceRegistry.resetCountsOnWake() // gen G+2 (e.g. two restores back to back)
    val fresh = PresenceRegistry.bind("ana")
    assert(fresh.was0to1)
    assertEquals(fresh.generation, old.generation + 2)
    assert(
      !PresenceRegistry.unbind("ana", Instant.EPOCH, old.generation),
      "two-generations-old is stale"
    )
    assert(
      !PresenceRegistry.unbind("ana", Instant.EPOCH, old.generation + 1),
      "one-generation-old is stale too"
    )
    assert(PresenceRegistry.isOnline("ana"), "fresh binding untouched by both stale unbinds")
    assert(PresenceRegistry.unbind("ana", Instant.EPOCH, fresh.generation))
    assert(!PresenceRegistry.isOnline("ana"))
  }

  test("PresenceSecret.fromClient enforces the entropy/shape rule") {
    assert(PresenceSecret.fromClient("short").isLeft, "too short")
    assert(PresenceSecret.fromClient("has spaces and !!").isLeft, "not base64url")
    assert(PresenceSecret.fromClient("x" * 300).isLeft, "too long")
    val ok = "A1b2C3d4E5f6G7h8I9j0Kk" // 22 base64url chars
    assert(PresenceSecret.fromClient(ok).isRight, "a ≥128-bit base64url value is accepted")
  }
