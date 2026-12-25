package marcel.simulator

/** Each snippet must NOT compile, and the tests assert the message TEXT — the messages are what a
  * coder agent reads.
  */
class ScenarioDslRejectionSpec extends munit.FunSuite:

  test("an unbound name in `ref` is a compile error"):
    val errors = compileErrors("""
      ScenarioFixtures.withOwner
        .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
        .command("owner", CreateServiceCommand("Corte", 30), creates = "corte".as[Service])
        .command("owner", AssignServiceCommand(ref("prof"), ref("corte")))
    """)
    assert(errors.contains("""Scenario name ("prof" : String) is not bound"""), errors)
    assert(
      errors.contains(
        """Values bound at this point: marcel.simulator.Acts[("owner" : String)]"""
      ),
      errors
    )
    assert(errors.contains("""(("corte" : String) Bound"""), errors)

  test("a `ref` of the wrong entity type is a compile error"):
    val errors = compileErrors("""
      ScenarioFixtures.withOwner
        .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
        .command("owner", CreateServiceCommand("Corte", 30), creates = "corte".as[Service])
        .command("owner", AssignServiceCommand(ref("corte"), ref("ana")))
    """)
    assert(
      errors.contains(
        """Scenario name ("corte" : String) is not bound to a value of """ +
          """marcel.core.RefTo[marcel.simulator.Professional]"""
      ),
      errors
    )

  test("an unbound actor is a compile error"):
    val errors = compileErrors("""
      ScenarioFixtures.withOwner.command("cliente", CreateProfessionalCommand("Ana"))
    """)
    assert(errors.contains("""("cliente" : String) is not an actor in this scenario"""), errors)

  test("a `capture` of a user ref binds a value, not an actor"):
    val errors = compileErrors("""
      ScenarioFixtures.withOwner
        .capture("me")(world => world.value("owner"))
        .command("me", CreateProfessionalCommand("Ana"))
    """)
    assert(errors.contains("""("me" : String) is not an actor in this scenario"""), errors)
    assert(errors.contains("is a value, not an actor"), errors)

  test("a captured user ref cannot be a viewer either"):
    val errors = compileErrors("""
      ScenarioFixtures.withOwner
        .capture("me")(world => world.value("owner"))
        .expect("the capture cannot view")(world => world.viewedBy("me").db)
    """)
    assert(errors.contains("""("me" : String) is not an actor in this scenario"""), errors)

  test("a query answering a user ref binds a value, not an actor"):
    val errors = compileErrors("""
      ScenarioFixtures.withOwner
        .query("owner", WhoAmIQuery(), as = "me")
        .command("me", CreateProfessionalCommand("Ana"))
    """)
    assert(errors.contains("""("me" : String) is not an actor in this scenario"""), errors)
    assert(errors.contains("is a value, not an actor"), errors)

  test("an actor bound to something other than a User is a compile error"):
    val errors = compileErrors("""
      ScenarioFixtures.withOwner
        .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
        .command("ana", CreateServiceCommand("Corte", 30))
    """)
    assert(errors.contains("""("ana" : String) is not an actor in this scenario"""), errors)

  test("`pipe` of a sub-scenario whose requirement is unmet is a compile error"):
    val errors = compileErrors("""
      ScenarioFixtures.empty.pipe(ScenarioFixtures.seedSalon)
    """)
    assert(
      errors.contains("""Required: marcel.simulator.SalonApp.SalonScenario[Values]"""),
      errors
    )
    assert(
      errors.contains("""constraint <: marcel.simulator.Acts[("owner" : String)]"""),
      errors
    )

  test("rebinding a name already in the environment is a compile error"):
    val errors = compileErrors("""
      ScenarioFixtures.withOwner
        .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
        .command("owner", CreateServiceCommand("Corte", 30), creates = "ana".as[Service])
    """)
    assert(errors.contains("A name this step binds is already bound in this scenario"), errors)
    assert(errors.contains("This step binds:"), errors)
    assert(errors.contains("""Creates[("ana" : String)"""), errors)

  test("registering over a name already in the environment is a compile error"):
    val errors = compileErrors("""
      ScenarioFixtures.withOwner.register("outro@x.com", as = "owner")
    """)
    assert(errors.contains("""Scenario name ("owner" : String) is already bound"""), errors)

  test("a name that is not a literal is a compile error"):
    val errors = compileErrors("""
      val whoever = "owner"
      ScenarioFixtures.withOwner.command(whoever, CreateProfessionalCommand("Ana"))
    """)
    assert(errors.contains("""(whoever : String) is not an actor in this scenario"""), errors)

  test("`ref` outside a command payload is a compile error"):
    val errors = compileErrors("""
      val stray: marcel.core.RefTo[Professional] = ref("ana")
      val _ = stray
    """)
    assert(errors.contains("`ref(...)` only works inside a command payload"), errors)

  test("an unbound name inside an assertion is a compile error"):
    val errors = compileErrors("""
      ScenarioFixtures.withOwner.expect("x")(world => { val _ = world.value("nope"); () })
    """)
    assert(errors.contains("""Scenario name ("nope" : String) is not bound"""), errors)

  test("`entityFor` of an unbound name is a compile error"):
    val errors = compileErrors("""
      ScenarioFixtures.withOwner.expect("x")(world => { val _ = world.entityFor("nope"); () })
    """)
    assert(errors.contains("""Scenario name ("nope" : String) is not bound"""), errors)

  test("`entityFor` at the wrong entity type is a compile error"):
    val errors = compileErrors("""
      ScenarioFixtures.withOwner
        .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
        .expect("x")(world => { val wrong: Service = world.entityFor("ana"); val _ = wrong; () })
    """)
    assert(errors.contains("""Scenario name ("ana" : String) is not bound"""), errors)

  test("a collective accessor on a single binding is a compile error"):
    val errors = compileErrors("""
      ScenarioFixtures.withOwner
        .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
        .expect("x")(world => { val _ = world.entitiesFor("ana"); () })
    """)
    assert(
      errors.contains(
        """Scenario name ("ana" : String) is not bound to a value of List[marcel.core.RefTo[E]]"""
      ),
      errors
    )

  test("two names bound to the same entity type in one step is a compile error"):
    val errors = compileErrors("""
      ScenarioFixtures.withOwner.command(
        "owner",
        CreateStaffedServiceCommand("Ana", "Bia", 30),
        creates = ("ana".as[Professional], "bia".as[Professional])
      )
    """)
    assert(errors.contains("One step cannot bind two names to the same entity type"), errors)
    assert(errors.contains("""creates = "...".asAllOf[...]"""), errors)
    assert(errors.contains("This step binds:"), errors)
    assert(errors.contains("""Creates[("bia" : String)"""), errors)

  test("mixing `.as` and `.asAllOf` on the same entity type in one step is a compile error"):
    val errors = compileErrors("""
      ScenarioFixtures.withOwner.command(
        "owner",
        OpenWeekCommand(marcel.core.RefTo("x"), 2),
        creates = ("first".as[Slot], "slots".asAllOf[Slot])
      )
    """)
    assert(errors.contains("One step cannot bind two names to the same entity type"), errors)
    assert(errors.contains("marcel.simulator.Slot"), errors)

  test("the same name twice in one step is a compile error"):
    val errors = compileErrors("""
      ScenarioFixtures.withOwner.command(
        "owner",
        CreateStaffedServiceCommand("Ana", "Corte", 30),
        creates = ("ana".as[Professional], "ana".as[Service])
      )
    """)
    assert(errors.contains("One step cannot bind the same name twice"), errors)
    assert(errors.contains("This step binds:"), errors)
    assert(errors.contains("""Creates[("ana" : String)"""), errors)

  test("an unbound name inside a `commandWith` payload closure is a compile error"):
    val errors = compileErrors("""
      ScenarioFixtures.withOwner
        .commandWith("owner")(world => CreateProfessionalCommand(world.entityFor("nope").name))
    """)
    assert(errors.contains("""Scenario name ("nope" : String) is not bound"""), errors)

  test("a `commandWith` closure reading a name at the wrong entity type is a compile error"):
    val errors = compileErrors("""
      ScenarioFixtures.withOwner
        .command("owner", CreateServiceCommand("Corte", 30), creates = "corte".as[Service])
        .commandWith("owner")(world =>
          CancelBookingCommand(world.value("corte"), "000000")
        )
    """)
    assert(errors.contains("""Scenario name ("corte" : String) is not bound"""), errors)

  test("`ref` inside a `commandWith` closure is a compile error pointing at the world"):
    val errors = compileErrors("""
      ScenarioFixtures.withOwner
        .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
        .commandWith("owner")(_ => AssignServiceCommand(ref("ana"), ref("ana")))
    """)
    assert(errors.contains("`ref(...)` only works inside a command payload"), errors)
    assert(errors.contains("""write `world.value("name")`"""), errors)

  test("an unbound actor on `commandWith` is a compile error"):
    val errors = compileErrors("""
      ScenarioFixtures.withOwner
        .commandWith("cliente")(world => CreateProfessionalCommand(world.entityFor("owner").email.value))
    """)
    assert(errors.contains("""("cliente" : String) is not an actor in this scenario"""), errors)

  test("a `commandWith` step rebinding a name already in the environment is a compile error"):
    val errors = compileErrors("""
      ScenarioFixtures.withOwner
        .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
        .commandWith("owner", creates = "ana".as[Professional])(world =>
          CreateProfessionalCommand(world.entityFor("ana").name)
        )
    """)
    assert(errors.contains("A name this step binds is already bound in this scenario"), errors)

  test("`viewedBy` a name the scenario never registered is a compile error"):
    val errors = compileErrors("""
      ScenarioFixtures.withOwner.expect("x")(world => { val _ = world.viewedBy("cliente"); () })
    """)
    assert(errors.contains("""("cliente" : String) is not an actor in this scenario"""), errors)
    assert(errors.contains("`.register("), errors)

  test("`viewedBy` a name bound to something other than a User is a compile error"):
    val errors = compileErrors("""
      ScenarioFixtures.withOwner
        .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
        .expect("x")(world => { val _ = world.viewedBy("ana"); () })
    """)
    assert(errors.contains("""("ana" : String) is not an actor in this scenario"""), errors)

  test("`viewedBy(...).entityFor` of an unbound name is a compile error"):
    val errors = compileErrors("""
      ScenarioFixtures.withOwner
        .expect("x")(world => { val _ = world.viewedBy("owner").entityFor("nope"); () })
    """)
    assert(errors.contains("""Scenario name ("nope" : String) is not bound"""), errors)

  test("`viewedBy(...).entityFor` at the wrong entity type is a compile error"):
    val errors = compileErrors("""
      ScenarioFixtures.withOwner
        .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
        .expect("x")(world =>
          val wrong: Option[Service] = world.viewedBy("owner").entityFor("ana")
          val _ = wrong
          ()
        )
    """)
    assert(errors.contains("""Scenario name ("ana" : String) is not bound"""), errors)

  test("`value` of a name no query bound is a compile error"):
    val errors = compileErrors("""
      ScenarioFixtures.withOwner
        .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
        .query("owner", OpenSlotsQuery(ref("ana")), as = "grid")
        .expect("x")(world => { val _ = world.value("grade"); () })
    """)
    assert(errors.contains("""Scenario name ("grade" : String) is not bound"""), errors)
    assert(errors.contains("Values bound at this point:"), errors)

  test("`value` at the wrong result type is a compile error"):
    val errors = compileErrors("""
      ScenarioFixtures.withOwner
        .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
        .query("owner", OpenSlotsQuery(ref("ana")), as = "grid")
        .expect("x")(world =>
          val wrong: List[Professional] = world.value("grid")
          val _ = wrong
          ()
        )
    """)
    assert(errors.contains("""Scenario name ("grid" : String) is not bound"""), errors)

  test("reading a query result with `entityFor` is a compile error"):
    val errors = compileErrors("""
      ScenarioFixtures.withOwner
        .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
        .query("owner", OpenSlotsQuery(ref("ana")), as = "grid")
        .expect("x")(world => { val _ = world.entityFor("grid"); () })
    """)
    assert(errors.contains("""Scenario name ("grid" : String) is not bound to a"""), errors)

  test("reading an entity binding at the wrong value type is a compile error"):
    val errors = compileErrors("""
      ScenarioFixtures.withOwner
        .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
        .expect("x")(world =>
          val wrong: marcel.core.RefTo[Service] = world.value("ana")
          val _ = wrong
          ()
        )
    """)
    assert(errors.contains("""Scenario name ("ana" : String) is not bound"""), errors)

  test("a query binding over a name an entity already holds is a compile error"):
    val errors = compileErrors("""
      ScenarioFixtures.withOwner
        .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
        .query("owner", OpenSlotsQuery(ref("ana")), as = "ana")
    """)
    assert(errors.contains("is already bound in this scenario"), errors)

  test("a command binding over a name a query result already holds is a compile error"):
    val errors = compileErrors("""
      ScenarioFixtures.withOwner
        .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
        .query("owner", OpenSlotsQuery(ref("ana")), as = "grid")
        .command("owner", CreateServiceCommand("Corte", 30), creates = "grid".as[Service])
    """)
    assert(errors.contains("is already bound in this scenario"), errors)

  test("an unbound actor on a query step is a compile error"):
    val errors = compileErrors("""
      ScenarioFixtures.withOwner
        .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
        .query("cliente", OpenSlotsQuery(ref("ana")), as = "grid")
    """)
    assert(errors.contains("""("cliente" : String) is not an actor in this scenario"""), errors)

  test("`capture` over a name already bound is a compile error"):
    val errors = compileErrors("""
      ScenarioFixtures.withOwner
        .command("owner", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
        .capture("ana")(world => world.db.professionals.all.size)
    """)
    assert(errors.contains("is already bound in this scenario"), errors)

  test("reading a captured value at the wrong type is a compile error"):
    val errors = compileErrors("""
      ScenarioFixtures.withOwner
        .capture("before")(world => world.db.professionals.all.size)
        .expect("x")(world =>
          val wrong: String = world.value("before")
          val _ = wrong
          ()
        )
    """)
    assert(errors.contains("""Scenario name ("before" : String) is not bound"""), errors)

  test("`entityFor` of a captured value is a compile error"):
    val errors = compileErrors("""
      ScenarioFixtures.withOwner
        .capture("before")(world => world.db.professionals.all.size)
        .expect("x")(world => { val _ = world.entityFor("before"); () })
    """)
    assert(errors.contains("""Scenario name ("before" : String) is not bound to a"""), errors)

  test("a captured value is not an actor"):
    val errors = compileErrors("""
      ScenarioFixtures.withOwner
        .capture("before")(world => world.db.professionals.all.size)
        .command("before", CreateProfessionalCommand("Ana"))
    """)
    assert(errors.contains("""("before" : String) is not an actor in this scenario"""), errors)
