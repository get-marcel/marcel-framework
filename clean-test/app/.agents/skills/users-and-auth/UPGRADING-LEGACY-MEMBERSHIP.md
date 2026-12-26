# Retaining app access after legacy adoption ends

Framework 94.0.0 ends automatic membership adoption at boot. Apps with the
valid memberships they need in their event log require no admission change.
Legacy email-keyed membership and application records require conversion to
User references before upgrading from a release before framework 48.0.0.

For a pre-access account that needs its former access, use the app-local User
ID and intended standing confirmed by the app operator. Add a trusted repair
migration as described in the users-and-auth skill. Create an Active
membership for a confirmed admitted user. A previously disabled account that
should remain restorable gets a Removed membership. Preserve existing
credentials and roles.

Keep existing valid memberships and application history. A User row alone
carries no evidence of prior admission. Verify the repair with an automated
restart scenario that seeds an equivalent legacy account and asserts its
standing and access.
