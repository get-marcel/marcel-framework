package marcel.schema

import marcel.core.*
import marcel.policy.EntityRecordPolicy

/** Deterministic structural hash over an app's declared entity set. Stage C uses it to version-pin
  * a state snapshot: if the schema changed since a snapshot was written, the snapshot is discarded
  * and boot falls back to a full replay (the snapshot is a pure cache, never a second source of
  * truth).
  *
  * The hash folds only the structural facts that change how the projection reads rows — entity
  * name, the sorted set of declared fields (rendered via the stable `FieldDef`/`FieldConstraint`
  * `toString`), and the flags/constraints/workflow/ownership that affect schema shape. It does NOT
  * fold the circe codec or the `MarcelValidator` (no structural equality, and validation does not
  * reshape stored data). `EntityDef` itself has no structural equality, so we hash a canonical
  * rendered string rather than the def directly.
  *
  * Implemented with `MurmurHash3.stringHash` over the canonical string so it links on both
  * platforms without a JDK `MessageDigest` dependency.
  */
object SchemaHash:

  private def renderRecordPolicy(policy: EntityRecordPolicy): String =
    val references = policy.references
      .map { reference =>
        val captures = reference.capturedFields
          .map(value => s"${value.source}->${value.target}")
          .sorted
          .mkString(",")
        s"${reference.field}:${reference.mode}:$captures:${reference.onDelete}"
      }
      .sorted
      .mkString(",")
    val facts = policy.transitionFacts
      .map { fact =>
        s"${fact.transition}:${fact.entity.value}:${fact.subjectField}:" +
          s"${fact.fromField.getOrElse("-")}:${fact.toField.getOrElse("-")}"
      }
      .sorted
      .mkString(",")
    s"entity=${policy.entity.value};kind=${policy.kind};durable=${policy.durable};" +
      s"lifecycle=${policy.lifecycleField.getOrElse("-")};" +
      s"deletable=[${policy.deletableFrom.toList.sorted.mkString(",")}];" +
      s"references=[$references];facts=[$facts]"

  /** Render the structural identity of one entity as a canonical, order-stable string. Fields are
    * sorted by name so declaration order can't perturb the hash; field constraints are sorted by
    * their stable `toString`; uniqueness keys, workflow, and ownership are rendered verbatim from
    * their case-class `toString` (all plain data, stable across runs).
    */
  private def renderEntity(ed: EntityDef[?]): String =
    val fields = ed.fields.toList
      .sortBy(_._1)
      .map { case (name, fdef) => s"$name=${fdef.toString}" }
      .mkString(",")
    val constraints = ed.fieldConstraints.toList
      .sortBy(_._1)
      .map { case (name, cs) => s"$name=[${cs.map(_.toString).sorted.mkString(",")}]" }
      .mkString(",")
    val uniqueness = ed.uniqueness
      .map(_.toString)
      .sorted
      .mkString(",")
    val workflow = ed.workflow.map(_.toString).getOrElse("-")
    val ownership = ed.ownership.getOrElse("-")
    val frameworkFields = ed.frameworkFields.map(_.toString).getOrElse("-")
    val recordPolicy = renderRecordPolicy(ed.recordPolicy)
    s"name=${ed.name.value};fields=[$fields];constraints=[$constraints];" +
      s"unique=[$uniqueness];unbounded=${ed.unbounded};ephemeral=${ed.ephemeral};" +
      s"system=${ed.system};workflow=$workflow;ownership=$ownership;framework=$frameworkFields;" +
      s"recordPolicy=$recordPolicy"

  /** The canonical string for a whole entity set: each entity rendered, sorted by entity name,
    * joined. Sorting makes the hash independent of the order entities are passed in.
    */
  private def canonical(entities: List[EntityDef[?]]): String =
    entities
      .map(renderEntity)
      .sorted
      .mkString("\n")

  /** A stable hex hash of the entity set's structural identity. Two runs with the same declared
    * schema produce the same string; any field/flag/constraint/workflow/ownership change produces a
    * different one.
    */
  def of(entities: List[EntityDef[?]]): String =
    val str = canonical(entities)
    // Two independent seeds widen the 32-bit Murmur output to 64 bits, making accidental schema-
    // change collisions astronomically unlikely while staying JS-linkable (no MessageDigest).
    val h1 = scala.util.hashing.MurmurHash3.stringHash(str, 0x9747b28c)
    val h2 = scala.util.hashing.MurmurHash3.stringHash(str, 0x1b873593)
    f"$h1%08x$h2%08x"
