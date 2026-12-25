// Generated from .studio/app-contract.json by marcel app scaffold. Do not edit.
// format: off
package app

import marcel.policy.*

object ContractPolicies:
  val registry: EntityPolicyRegistry = EntityPolicyRegistry.of()

given EntityPolicyRegistry = ContractPolicies.registry
