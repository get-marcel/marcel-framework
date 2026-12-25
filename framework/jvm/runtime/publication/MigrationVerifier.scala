package marcel.runtime.publication

import marcel.runtime.*

import marcel.boot.*
import marcel.core.*
import marcel.evolution.*
import marcel.read.*
import marcel.rules.*
import marcel.server.*

import cats.effect.{IO, IOApp}

object MigrationVerifier extends IOApp.Simple:

  def run: IO[Unit] =
    for
      verifierEnv <- MigrationVerifierEnv.load()
      _ <- IO.delay(Secrets.initForMigrationVerification(verifierEnv.secrets))
      app <- GeneratedApp.load
      instant = verifierEnv.verifyInstant
      opts = app.opts
      defs = Runtime.entityDefsByName(opts.entities)
      eventHandlerKeys = opts.eventHandlers.groupMap(_.meta.eventType)(_.handlerKey)
      effectTypes = opts.effectHandlerRegistry.effectTypes
      jobTypes = opts.jobHandlers.map(_.jobType).toSet ++ Set(
        BuiltInJobTypes.EventHandling,
        BuiltInJobTypes.DelayedEmission,
        BuiltInJobTypes.CronExecution,
        BuiltInJobTypes.TemporalRuleExecution
      ) ++ Option.when(effectTypes.nonEmpty)(BuiltInJobTypes.EffectExecution)
      effectModes = opts.effectHandlerRegistry.deliveryModes
      _ <- IO.fromEither(
        WriteConstraints.registrationErrors(opts.writeConstraints, defs) match
          case Nil => Right(())
          case errors =>
            Left(
              new IllegalArgumentException(
                s"write constraint registry check failed: ${errors.mkString("; ")}"
              )
            )
      )
      result <- Runtime.foldPendingMigrations(
        initialDb = CommittedState(Map.empty, EventId.logStart, None).db,
        defs = defs,
        invariants = opts.invariants,
        constraints = opts.writeConstraints,
        migrations = opts.migrations,
        registry = MigrationRegistry.fromMigrations(opts.migrations),
        eventHandlerKeysByType = eventHandlerKeys,
        registeredEffectTypes = effectTypes,
        registeredJobTypes = jobTypes,
        effectDeliveryModes = Some(effectModes),
        clock = marcel.effects.FrozenClock.at(instant)
      )
      _ <- IO.println(
        s"[migration-check] OK instant=$instant migrations=${opts.migrations.size} events=${result._2.size}"
      )
    yield ()
