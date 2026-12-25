# Upgrading an app built before the access policy

This guide moves the entry an older app chose in `AppMain` into the contract's
`accessPolicy`.

Done when `marcel app scaffold` and `marcel app verify` pass and `AppMain`
overrides neither `allowPublicRegistration` nor `firstAdminScopes`.

1. Read the overrides in `AppMain`, then add their values to the contract's
   `accessPolicy`, shaped as the app-contract skill's "Top level" section
   shows. Adding the missing `accessPolicy` is the only contract edit
   this guide makes.
   `allowPublicRegistration = true` is `open-sign-up` with no `initialRoles`,
   anything else is `invite-only`. `authorities` is empty: the old overrides
   let no role invite or manage people. Each scope in `firstAdminScopes` is a
   `builderRoles` entry: the contract role whose `scope` names that
   `AppScope` case (`ManageOrders` is `manage-orders`). Leave out a scope no
   role carries, and report it; `marcel:admin` is skipped, the builder always
   receives it.
2. Run `marcel app scaffold`. It generates `shared/ContractAccess.scala` and
   the `given` `AppMain` needs; never edit that file. It may still report a
   compile error from the old overrides.
3. Delete the removed overrides from `AppMain`.
4. Run `marcel app scaffold` and `marcel app verify` again.

Leave an existing entity or rule that decides who may use the app, such as a
members table, in place and report it; an upgrade never removes behavior.
