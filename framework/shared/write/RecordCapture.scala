package marcel.write

import marcel.core.*
import marcel.policy.{CapturedField, RecordReferenceMode, RecordReferencePolicy}

import io.circe.Json
import marcel.i18n.{FrameworkCopy, Message}

/** Pure capture enrichment shared by the JVM runtime and Scala.js optimistic projection. */
object RecordCapture:

  def enrichEvents(
      defs: Map[EntityName, EntityDef[?]],
      initialState: RawDb,
      events: List[Event]
  ): Either[List[OperationError], List[Event]] =
    stampTransitionFacts(defs, initialState, events).flatMap { stamped =>
      stamped
        .foldLeft[Either[List[OperationError], (RawDb, List[Event])]](
          Right((initialState, Nil))
        ) { (accE, event) =>
          accE.flatMap { case (state, reversed) =>
            enrichOne(defs, state, event).map { enriched =>
              val next = Projection.applyEvent(state, enriched, defs)
              (next, enriched :: reversed)
            }
          }
        }
        .map(_._2.reverse)
    }

  /** Optimistic capture never invents a partial row. A create whose source is not hydrated is
    * omitted locally and arrives with the authoritative server patch.
    */
  def enrichOptimistic(
      defs: Map[EntityName, EntityDef[?]],
      initialState: RawDb,
      events: List[Event]
  ): List[Event] =
    val stamped = stampTransitionFacts(defs, initialState, events).getOrElse(events)
    stamped
      .foldLeft((initialState, List.empty[Event])) { case ((state, out), event) =>
        enrichOne(defs, state, event) match
          case Right(enriched) =>
            (Projection.applyEvent(state, enriched, defs), out :+ enriched)
          case Left(_) => (state, out)
      }
      ._2

  private def enrichOne(
      defs: Map[EntityName, EntityDef[?]],
      state: RawDb,
      event: Event
  ): Either[List[OperationError], Event] = event match
    case created @ Event.EntityCreated(_, entity, ref, data, _) =>
      defs.get(entity) match
        case None => Right(created)
        case Some(definition) =>
          val policy = definition.recordPolicy
          policy.references
            .foldLeft[Either[List[OperationError], Map[String, Json]]](Right(data)) {
              (dataE, reference) =>
                dataE
                  .flatMap(current => captureReference(state, definition, ref, current, reference))
            }
            .map(values => created.copy(data = values))
    case other => Right(other)

  private[marcel] final case class CaptureSourceFieldMissing(captured: CapturedField)

  private[marcel] def capturedValue(
      owner: EntityDef[?],
      captured: CapturedField,
      source: Map[String, Json]
  ): Either[CaptureSourceFieldMissing, Option[Json]] =
    source.get(captured.source) match
      case Some(value) => Right(Some(value))
      case None if owner.fields.get(captured.target).exists(!_.required) => Right(None)
      case None => Left(CaptureSourceFieldMissing(captured))

  private def captureReference(
      state: RawDb,
      owner: EntityDef[?],
      ownerRef: Ref,
      data: Map[String, Json],
      policy: RecordReferencePolicy
  ): Either[List[OperationError], Map[String, Json]] =
    if policy.mode != RecordReferenceMode.Capture then Right(data)
    else
      owner.fields.get(policy.field) match
        case Some(FieldDef.Ref(_, targetEntity, _)) =>
          data.get(policy.field).flatMap(_.asString) match
            case None => Right(data) // optional reference absent
            case Some(targetRef) =>
              state.get(targetEntity).flatMap(_.get(Ref(targetRef))) match
                case None =>
                  Left(
                    List(
                      OperationError.Reference(
                        targetEntity,
                        Ref(targetRef),
                        FrameworkErrors.CaptureSourceMissing,
                        Message(FrameworkCopy.captureSourceMissing),
                        Some(
                          s"cannot create ${owner.name.value}/${ownerRef.value}: capture source " +
                            s"${targetEntity.value}/$targetRef is missing"
                        )
                      )
                    )
                  )
                case Some(source) =>
                  val (missing, captured) = policy.capturedFields.partitionMap(field =>
                    capturedValue(owner, field, source).map(field.target -> _)
                  )
                  if missing.nonEmpty then
                    Left(
                      missing.map { case CaptureSourceFieldMissing(field) =>
                        OperationError.defect(
                          DefectCode.CaptureSourceFieldMissing,
                          s"capture source ${targetEntity.value}.${field.source} is missing"
                        )
                      }
                    )
                  else
                    Right(
                      captured.foldLeft(data) {
                        case (acc, (target, Some(json))) => acc.updated(target, json)
                        case (acc, (target, None)) => acc.removed(target)
                      }
                    )
        case _ => Right(data)

  private def stampTransitionFacts(
      defs: Map[EntityName, EntityDef[?]],
      initialState: RawDb,
      events: List[Event]
  ): Either[List[OperationError], List[Event]] =
    def loop(
        index: Int,
        state: RawDb,
        current: Vector[Event]
    ): Either[List[OperationError], Vector[Event]] =
      if index >= current.size then Right(current)
      else
        current(index) match
          case transitionEvent @ Event.FieldUpdated(_, entity, ref, data, _, Some(label)) =>
            defs.get(entity) match
              case None => loop(index + 1, state, current)
              case Some(definition) =>
                val requirements =
                  definition.recordPolicy.transitionFacts.filter(_.transition == label)
                val lifecycleField =
                  definition.recordPolicy.lifecycleField.orElse(definition.workflow.map(_.field))
                val from = lifecycleField
                  .flatMap(field => state.get(entity).flatMap(_.get(ref)).flatMap(_.get(field)))
                val to = lifecycleField.flatMap(data.get)
                val updatedE = requirements.foldLeft[Either[List[OperationError], Vector[Event]]](
                  Right(current)
                ) { (eventsE, requirement) =>
                  eventsE.flatMap { candidate =>
                    val matchIndices: Vector[Int] = candidate.zipWithIndex.flatMap {
                      case (Event.EntityCreated(_, factEntity, _, factData, _), factIndex)
                          if factEntity == requirement.entity &&
                            factData
                              .get(requirement.subjectField)
                              .flatMap(_.asString)
                              .contains(ref.value) =>
                        Some(factIndex)
                      case _ => None
                    }
                    matchIndices match
                      case Vector(factIndex) =>
                        val Event.EntityCreated(envelope, factEntity, factRef, factData, owner) =
                          candidate(factIndex): @unchecked
                        val stampedFrom = (requirement.fromField, from) match
                          case (Some(field), Some(value)) => factData.updated(field, value)
                          case _ => factData
                        val stamped = (requirement.toField, to) match
                          case (Some(field), Some(value)) => stampedFrom.updated(field, value)
                          case _ => stampedFrom
                        Right(
                          candidate.updated(
                            factIndex,
                            Event.EntityCreated(envelope, factEntity, factRef, stamped, owner)
                          )
                        )
                      case _ => Right(candidate) // writer reports exact cardinality atomically
                  }
                }
                updatedE.flatMap { updated =>
                  val nextState = Projection.applyEvent(state, transitionEvent, defs)
                  loop(index + 1, nextState, updated)
                }
          case event =>
            loop(index + 1, Projection.applyEvent(state, event, defs), current)

    loop(0, initialState, events.toVector).map(_.toList)
