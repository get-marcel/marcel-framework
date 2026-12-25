package marcel.schema

import marcel.core.*
import marcel.effects.*
import marcel.entity.*
import marcel.evolution.MigrationRecord
import marcel.jobs.*

import marcel.appaccess.{AccessApplication, AppMembership, BuilderBootstrap}

/** Framework-injected entities: part of every runtime projection, never declared in an app
  * `Schema`, and never exposed through app-facing `/__marcel/db` visibility surfaces.
  */
object SystemEntities:
  val defs: List[EntityDef[?]] =
    List(
      MarcelEntity.of[MigrationRecord],
      MarcelEntity.of[User],
      MarcelEntity.of[AppMembership],
      MarcelEntity.of[AccessApplication],
      MarcelEntity.of[BuilderBootstrap],
      MarcelEntity.of[TrackedEffect],
      MarcelEntity.of[TrackedJob]
    )

  /** Admission rows protected from ordinary app commands and scheduled writes. */
  val admissionEntityNames: Set[EntityName] =
    Set(
      MarcelEntity.of[AppMembership].name,
      MarcelEntity.of[AccessApplication].name,
      MarcelEntity.of[BuilderBootstrap].name
    )

  /** The runtime's entity list: framework definitions first, and an app definition that shares a
    * system entity's name is dropped rather than allowed to reshape it.
    */
  def merged(appEntities: List[EntityDef[?]]): List[EntityDef[?]] =
    merged(defs, appEntities)

  def merged(
      systemDefs: List[EntityDef[?]],
      appEntities: List[EntityDef[?]]
  ): List[EntityDef[?]] =
    val systemNames = systemDefs.map(_.name).toSet
    systemDefs ++ appEntities.filterNot(entity => systemNames.contains(entity.name))

  def shadowingNames(
      systemDefs: List[EntityDef[?]],
      appEntities: List[EntityDef[?]]
  ): List[EntityName] =
    val systemDefByName = systemDefs.map(entity => entity.name -> entity).toMap
    appEntities
      .filter(appEntity => systemDefByName.get(appEntity.name).exists(!hasSameShape(_, appEntity)))
      .map(_.name)
      .distinct
      .sortBy(_.value)

  private def hasSameShape(systemDef: EntityDef[?], appEntity: EntityDef[?]): Boolean =
    systemDef.fields == appEntity.fields &&
      systemDef.frameworkFields == appEntity.frameworkFields &&
      systemDef.uniqueness == appEntity.uniqueness &&
      systemDef.fieldConstraints == appEntity.fieldConstraints &&
      systemDef.system == appEntity.system &&
      systemDef.ownership == appEntity.ownership &&
      systemDef.unbounded == appEntity.unbounded &&
      systemDef.ephemeral == appEntity.ephemeral
