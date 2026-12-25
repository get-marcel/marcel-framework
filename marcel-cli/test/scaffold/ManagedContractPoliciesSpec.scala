package marcel.cli.scaffold

import cats.data.NonEmptyList
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import munit.FunSuite

final class ManagedContractPoliciesSpec extends FunSuite:

  private val service = Entity(
    "service",
    "Serviço",
    "Service",
    "Serviço oferecido.",
    fields = List(Field("name", "Nome", ValueShape.Text())),
    visibility = Visibility.Public
  )

  private val bookingStatus = ContractEnum(
    "booking-status",
    "Situação",
    "BookingStatus",
    "Onde o agendamento está.",
    NonEmptyList.of(
      EnumValue("confirmed", "Confirmado", "Confirmed", "Aceito."),
      EnumValue("cancelled", "Cancelado", "Cancelled", "Desfeito.")
    )
  )

  private val booking = Entity(
    "booking",
    "Agendamento",
    "Booking",
    "Compromisso aceito.",
    fields = List(
      Field(
        "serviceId",
        "Serviço",
        ValueShape.Reference("service"),
        referenceSemantics = Some(
          ReferenceSemantics.Capture(NonEmptyList.of(CapturedField("name", "serviceName")))
        )
      ),
      Field(
        "customerId",
        "Cliente",
        ValueShape.Reference("user"),
        referenceSemantics = Some(ReferenceSemantics.Identity())
      ),
      Field("serviceName", "Nome do serviço", ValueShape.Text()),
      Field("status", "Situação", ValueShape.EnumRef("booking-status"))
    ),
    lifecycle = Some(
      Lifecycle(
        "status",
        "booking-status",
        "confirmed",
        List(
          Transition(
            "cancel",
            NonEmptyList.of("confirmed"),
            "cancelled",
            "BookingCancelCommand",
            facts = List(TransitionFact("booking-cancellation", "bookingId"))
          )
        )
      )
    ),
    recordKind = RecordKind.LifecycleRecord,
    visibility = Visibility.Authenticated
  )

  private def identityReference(id: String, title: String, entityId: String): Field =
    Field(
      id,
      title,
      ValueShape.Reference(entityId),
      referenceSemantics = Some(ReferenceSemantics.Identity())
    )

  private val ownedCancellation = Entity(
    "booking-cancellation",
    "Cancelamento",
    "BookingCancellation",
    "Fato de cancelamento.",
    fields = List(identityReference("cancelledById", "Quem cancelou", "user")),
    ownership = Some(Ownership("cancelledById")),
    recordKind = RecordKind.ImmutableRecord,
    visibility = Visibility.Authenticated
  )

  private val cancellation = ownedCancellation.copy(fields =
    identityReference("bookingId", "Agendamento", "booking") :: ownedCancellation.fields
  )

  private val publicCancellation = UseCase.Command(
    "cancel-booking",
    "Cancelar agendamento",
    "CancelBookingCommand",
    description = Some("Registra o cancelamento."),
    effects = NonEmptyList.of(Effect.Create("booking-cancellation")),
    access = Access.Public
  )

  private val contract = ContractFixtures.initializedDocument.copy(
    model = ContractModel(List(service, booking, cancellation), List(bookingStatus)),
    domains = List(Domain("main", None, None, List(publicCancellation), Nil, Nil))
  )

  test("renders classifications, captures, and lifecycle facts for every contract entity") {
    val rendered =
      ManagedContractPolicies.renderBody(ContractFixtures.loadedContract(contract))
    assert(rendered.contains("\nimport marcel.core.*\nimport marcel.policy.*\n\n"), rendered)
    assert(rendered.contains("entity = EntityName(\"service\")"), rendered)
    assert(rendered.contains("RecordKind.LifecycleRecord"), rendered)
    assert(rendered.contains("RecordReferenceMode.Capture"), rendered)
    assert(rendered.contains("CapturedField(\"name\", \"serviceName\")"), rendered)
    assert(rendered.contains("field = \"customerId\""), rendered)
    assert(rendered.contains("TransitionFactPolicy("), rendered)
    assert(rendered.contains("transition = \"cancel\""), rendered)
  }

  test("an owned entity the scaffolder leaves pending keeps its policy and is marked pending") {
    val rendered =
      ManagedContractPolicies.renderBody(ContractFixtures.loadedContract(contract))
    assert(rendered.contains("entity = EntityName(\"bookingCancellation\")"), rendered)
    assert(
      rendered.contains("  ).withPending(Set(EntityName(\"bookingCancellation\")))\n"),
      rendered
    )
  }

  test("an owned entity the scaffolder registers is not marked pending") {
    val rendered = ManagedContractPolicies.renderBody(
      ContractFixtures.loadedContract(
        ContractFixtures.initializedDocument.copy(model =
          ContractModel(entities = List(ownedCancellation))
        )
      )
    )
    assert(rendered.contains("entity = EntityName(\"bookingCancellation\")"), rendered)
    assert(!rendered.contains("withPending"), rendered)
  }

  test("a contract whose entities the scaffolder all registers marks none pending") {
    val rendered = ManagedContractPolicies.renderBody(
      ContractFixtures.loadedContract(
        ContractFixtures.initializedDocument.copy(model = ContractModel(entities = List(service)))
      )
    )
    assert(!rendered.contains("withPending"), rendered)
  }

  test("an empty contract renders an empty registry") {
    val rendered = ManagedContractPolicies.renderBody(ContractFixtures.emptyContract)
    assert(rendered.contains("EntityPolicyRegistry.of()"), rendered)
    assert(rendered.contains("package app\n\nimport marcel.policy.*\n\nobject"), rendered)
  }
