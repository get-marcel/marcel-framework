# Specs of the runtime and the first admin in framework 0.0.1

Two changes make specs that still compile fail when they run. Each one is the
spec's setup or its assertion, not the app: fix the spec, and keep what it
proves.

Done when `marcel build` passes and no test was removed or skipped.

1. **`ACCOUNT_OWNERSHIP_UNPROVEN` from `BootstrapFirstAdminCommand`.** A password
   does not prove who owns an email, so the bootstrap no longer makes an account
   that has only a password the first administrator. `.register` creates such an
   account. Delete that `.register` and let the bootstrap create the account and
   bind its name:

   <!-- compile-check-skip: a sketch over the app's own scopes -->
   ```scala
   Scenario
     .of(AppMain, AppPorts.fakes)
     .command(
       Anonymous,
       BootstrapFirstAdminCommand(
         Email.unsafe("owner@example.com"),
         hashedPassword = None,
         ownerScopes,
         claimByScopes = true
       ),
       creates = "owner".as[User]
     )
     .register("member@example.com", as = "member")
   ```

   A spec whose point is that a registered person becomes administrator now
   expects the refusal.
2. **`the runtime of these rows is closed`.** Rows are read from the database when
   the code asks for them, not copied when the runtime starts. Read and assert
   inside `use`:

   <!-- compile-check-skip: a sketch over the app's own Task entity -->
   ```scala
   Runtime.create(options).use(_.currentDb.map { state =>
     assertEquals(state.as[Schema].tasks.count, 1)
   })
   ```

   To compare two boots, decode the rows of each one inside its own `use`, such as
   `_.currentDb.map(_.as[Schema].tasks.all)`, and compare the lists.
