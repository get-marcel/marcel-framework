# Date-time drafts in framework 76.0.0

Form drafts for `Instant` fields now contain local date and time in `AppTime.zone`,
such as `2026-06-18T14:30`. Command JSON and stored values still contain epoch
milliseconds. A draft of epoch milliseconds still compiles but now fails with
`INVALID_DATE_TIME`.

1. Find `Instant` draft writers: `setDraft` with an epoch-milliseconds string, or
   a `FormUi.input` bound to an `Instant` field. Initialize with
   `form.setValue(_.startsAt, startsAt)`, or `Some(endsAt)` for an optional field.
   Render the field with `FormUi.dateTime` and send its `DateTimeInput.Event` to
   `currentForm.setDateTimeInput`. Delete any page-model mirror of the field.
2. Find `Instant` draft readers using `valueOf` or `values`, such as
   `valueOf(_.startsAt).toLongOption`. Read the typed submit argument instead, or
   parse the draft with `DateTimeInput.parse`, handling empty and invalid drafts
   separately.
3. Verify that a prefilled instant shows its local `AppTime.zone` date and time,
   and that an unchanged submit sends the same instant. Confirm a partial native
   value shows a field error and blocks submit. Keep `.studio/app-contract.json`
   unchanged.
