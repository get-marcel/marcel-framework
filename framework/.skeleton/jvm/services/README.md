# Aggregate services

This directory is the authoritative write side of the app's DDD root aggregates.

Unlike repositories (one per root, always), a service exists only for roots whose writes warrant
one: a blocking domain rule, non-trivial behavior, or more than one origin
(command/job/event/migration). When it does, name the file `<Root>Service.scala` and expose
`object <Root>Service`. Handlers should be thin adapters that call it, so a business rule is not
trapped in a single handler. Services are JVM-only; do not move authoritative write behavior to
`shared/`.

Read the `db-aggregates` skill before adding one. It contains the service and thin-handler
templates and the rules for effect ports and `WriteConstraint` pairing.
