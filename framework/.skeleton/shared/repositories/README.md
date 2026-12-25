# Aggregate repositories

This directory is the read side of the app's DDD root aggregates.

Every root aggregate gets exactly one `<Root>Repository.scala` here, exposing
`object <Root>Repository` with `(using db: Db)` methods. Put named queries, joins, sorts and derived
read values here instead of in handlers or pages. Repositories are shared so the same methods run
in JVM handlers and Tyrian views. They are read-only: no drafts, effects or authorization decisions.
Writes live in `jvm/services/`.

Read the `db-aggregates` skill before adding one. It contains the required file template and the
complete placement rules.
