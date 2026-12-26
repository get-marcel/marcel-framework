# Schema numbers in framework 102.0.0

A numeric field's type is now its only rule source. `Int` and `Long` reject
fractions with `MUST_BE_WHOLE_NUMBER`, and `NonNegativeInt`, `PositiveInt`,
`PositiveLong` or `BoundedInt` report `MUST_BE_NON_NEGATIVE`,
`MUST_BE_POSITIVE` or `MUST_BE_BETWEEN` in the form and when an entity is
written. A raw command argument the server cannot decode, such as `1.5` for an
`Int`, still fails as `INVALID_ARGS`. The number input renders those rules as native hints and checks only that its
text is a number. `registerNumber`, `withNumberRules`, `numberRules`,
`NumberRules` and `NumberRuleEvaluator` no longer exist.

1. Delete each `form.registerNumber(...)` and `form.withNumberRules(...)`
   call, keeping every limit it set. Give a fixed minimum, maximum or step a
   field type that states it, such as `NonNegativeInt` or `BoundedInt`; when
   no type fits, check it in the command's `validate`. Move a limit that
   depends on state, such as a maximum equal to the current balance, into the
   command's `validate` as an `OperationError.Field` for that field.
2. Import `NumberDraft` and `NumberInputError` from `marcel`, not `marcel.ui`.
   Call `draft.parse()` with no arguments.
3. On a standalone `NumberInput`, replace `rules = NumberRules(...)` with
   `hints = NumberHints(...)`, and check limits on the parsed value in
   `update`.
4. `NUMBER_BELOW_MINIMUM`, `NUMBER_ABOVE_MAXIMUM` and `NUMBER_STEP_MISMATCH`
   no longer exist. Update page tests that expect them.
5. Where app code builds `FieldDef.Num` itself, pass
   `kind = NumberKind.Integer` for a whole-number type and
   `NumberKind.Decimal` otherwise; give each `FieldDef.Num` pattern a third
   argument.
6. Run the page tests and check that each numeric input shows its minimum
   and step.
