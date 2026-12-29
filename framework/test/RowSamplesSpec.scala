package marcel.test

import marcel.core.{EntityName, Event, FieldDef}
import marcel.evolution.SchemaEvolutionStep
import marcel.read.StoredScalar
import marcel.runtime.db.FrameworkRows

import cats.syntax.all.*
import munit.CatsEffectSuite

import scala.compiletime.constValueTuple
import scala.deriving.Mirror

class RowSamplesSpec extends CatsEffectSuite:
  private inline def casesOf[A](using sum: Mirror.SumOf[A]): Set[String] =
    constValueTuple[sum.MirroredElemLabels].toList.map(_.toString).toSet

  private val fields = RowSamples.entities.flatMap(entity =>
    entity.fields.toList.map((name, field) => (entity.name, name, field))
  )

  test("the framework stores what samples.json says"):
    (RowSamples.contents, RowSamples.contents).mapN { (contents, again) =>
      assertEquals(again, contents)
      val shipped = FrameworkRows.ofThisJvm.samples
      val stored = RowSamples.digests(contents)
      val changed = shipped.keySet.filter(entity => stored.get(entity) != shipped.get(entity))
      assert(
        changed.isEmpty,
        s"The rows of ${changed.map(_.value).mkString(", ")} changed. If this framework is " +
          "released, every app computes its tables from the log again at its next deploy. If that " +
          "is meant, run ./generate-row-samples.sh"
      )
      assertEquals(
        stored.keySet -- shipped.keySet,
        Set.empty[EntityName],
        "New samples: run ./generate-row-samples.sh"
      )
    }

  test("the samples have every kind of field, event and evolution step"):
    assertEquals(fields.map(_._3.productPrefix).toSet, casesOf[FieldDef])
    assertEquals(RowSamples.events.map(_.productPrefix).toSet, casesOf[Event])
    val steps = SampleSchema.migrations.flatMap(_.schemaEvolutions).flatMap(_.steps)
    assertEquals(steps.map(_.productPrefix).toSet, casesOf[SchemaEvolutionStep])

  test("the samples have rows of every entity, with every value of its enums"):
    RowSamples.contents.map { contents =>
      val values = contents.view.mapValues(_.flatMap(_.linesIterator).toSet).toMap
      RowSamples.entities.foreach(entity =>
        assert(
          values(entity.name).exists(_.startsWith("text ")),
          s"${entity.name.value} has no row"
        )
      )
      val missing = fields.collect { case (entity, name, FieldDef.Enum(_, _, cases, _)) =>
        cases
          .filterNot(text => values(entity).contains(RowSamples.textOf(StoredScalar.Text(text))))
          .map(text => s"${entity.value}.$name = $text")
      }
      assertEquals(missing.flatten, Nil)
    }
