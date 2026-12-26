// Generated from .studio/app-contract.json by marcel app scaffold. Do not edit.
// format: off
package app

import marcel.core.*
import marcel.policy.*

object ContractPolicies:
  val registry: EntityPolicyRegistry = EntityPolicyRegistry.of(
    EntityRecordPolicy(
      entity = EntityName("shoppingItem"),
      kind = RecordKind.CurrentState,
      durable = true,
      lifecycleField = None,
      deletableFrom = Set.empty,
      references = Nil,
      transitionFacts = Nil
    )
  )

given EntityPolicyRegistry = ContractPolicies.registry
