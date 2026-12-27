---
name: "app-assets"
description: "Use when the user gives you a file for the app, or asks to use a logo, image, icon, font, screenshot, or design mockup. Covers the two kinds of files — reference-only mockups (HTML/JSX → translate to Tyrian, never bundle) vs real assets (image/font/icon → promote into `web/assets/`, reference as `/assets/<name>`) — and how the framework serves promoted assets."
---

# app-assets — mockups, promoting assets, and runtime uploads

The user gives you a file: attached to the conversation, or already in the
workspace (`.studio/uploads/` when a tool put it there). **Read the file
before acting.** What you do next depends on which of two kinds it is.

## 1. Reference-only: design mockups

A Claude-generated React/HTML mockup (`.html`, `.jsx`, `.tsx`, or a
screenshot) is a **visual target, not shippable code**. This app's
frontend is Scala.js + Tyrian — you cannot drop React/HTML into it.

- **Read** the mockup to understand layout, spacing, hierarchy, colors.
- **Translate** it into Tyrian pages/views following the
  `frontend-tyrian` and `ui-design` skills.
- **Do NOT** copy the mockup file into `web/` or anywhere in the app
  source. It is a reference, never served or bundled.

## 2. Real assets: images, fonts, icons

A logo, hero image, icon, or font is part of the app. To make it live:

1. **Copy** it into `web/assets/<name>`
   (create `web/assets/` if missing). Keep a clean, lowercase filename.
2. **Reference** it by URL `/assets/<name>` — the framework serves
   everything under `web/assets/` at that path. Examples:
   - In a Tyrian view: `img(src := "/assets/logo.svg", _class := "h-8")`
   - In `web/index.html`: `<link rel="icon" href="/assets/favicon.png">`
   - As a CSS background via a utility/inline style pointing at
     `/assets/hero.jpg`.

Nested paths work: `web/assets/img/hero.svg` → `/assets/img/hero.svg`.

A third-party JavaScript library is not such a file: its UMD build goes to
`web/assets/vendor/<lib>@<version>.min.js` behind a typed facade — the
`js-integration` skill.

### Why `web/assets/` (not a stored file)

`web/assets/` is for **author-chosen, build-time** assets that are part
of the app definition. It is NOT the same as a stored file (a
`StoredFileRef`, served at `/__marcel/files/content/...`): that one is for
files **end users upload at runtime** from inside the running app.
Don't upload a logo at runtime, and don't put runtime user uploads in
`web/assets/`.

## 3. Runtime user uploads: `StoredFileRef.upload`

When an **end user** uploads a file from inside the running app (avatar,
attachment, document), the handler declares the upload and the framework
stores it.

There is **no HTTP upload endpoint**. The supported file control supplies a
typed `FileContent` command field, declared in the contract as an argument of
kind `file-content`, through `FileInput` or `FormUi.file` (see
`frontend-tyrian`). Local selection does not transfer or store anything; the
command carries the bytes to its handler. The handler returns
`StoredFileRef.upload(content)`'s `draft` and stores its `file` on an entity
in the same batch. The entity field is a `StoredFileRef` or
`Option[StoredFileRef]`. `Copy.profileNotFound` is the app's own `copy(...)`
definition (`i18n` skill):

<!-- compile-check -->
```scala
// shared/repositories/ProfileRepository.scala
/** Root aggregate: Profile, one per user. */
object ProfileRepository:
  def ofUser(ownerId: RefTo[User])(using db: Db): Option[Profile] =
    db.profiles.where(_.ownerId == ownerId).headOption

// jvm/Handlers.scala
object SetAvatarHandler extends Handler(SetAvatarCommand):
  def handle(args: SetAvatarCommand, actor: User, ports: CommandPorts)(using
      db: Db
  ): Either[OperationError, List[EventDraft]] =
    for profile <- ProfileRepository
        .ofUser(actor.id)
        .toRight(OperationError.Form("PROFILE_NOT_FOUND", Copy.profileNotFound))
    yield
      val avatar = StoredFileRef.upload(args.picture)
      List(avatar.draft, profile.update(_.copy(avatar = Some(avatar.file))).draft)
```

Key points:

- **The framework picks the key and writes the bytes before the batch
  commits.** The app never chooses a path. If the write fails, the command
  is rejected with `FILE_UPLOAD_FAILED` and nothing is committed.
- **Return the draft with the file, in the same call.** A batch that stores
  `avatar.file` without `avatar.draft`, returns a draft another handler call
  declared, or returns `avatar.draft` without storing `avatar.file` in an
  entity's `StoredFileRef` field is rejected with `FILE_UPLOAD_NOT_PERFORMED`.
  Declare the upload in the branch that stores it.
- **Only the key reaches the stored entity.** The key is
  `marcel-uploads/<uuid>/<file name>`, so a link ends in the uploaded file's
  name and a download keeps it. The framework keeps letters, combining marks,
  digits, spaces, `.`, `-`, `_` and parentheses of the name, drops anything
  else and any leading dots or spaces, caps it at 128 bytes, and uses `file`
  for a name left empty. A name with no known extension gets the declared
  media type's extension (`relatorio` declared `application/pdf` becomes
  `relatorio.pdf`); a name whose extension is known keeps it, and
  `application/octet-stream` adds none.
- **The file is served with its declared type, or its name's type when none
  or `application/octet-stream` was declared.** S3 keeps the declared type;
  local storage in development serves the type of the name's extension.
  Images except SVG, audio, video, PDF and plain text open in the browser;
  any other file (HTML, SVG, XML, scripts, documents, unknown types) is
  downloaded instead of shown. `img(src := file.url)` still shows an SVG.
- **Upload from a JVM handler.** `StoredFileRef.upload` does not exist in
  `shared/` code, so an `optimisticHint` never declares one.
- **Replacing a file is a new upload plus a field change**, as above. The
  framework deletes a stored upload once no entity's `StoredFileRef` field
  holds it, at least an hour after its upload, so leave deletion to it. A
  key kept anywhere else (a job payload, a text or JSON field, history) does
  not keep the file, and setting a field back to such a key does not restore
  it: upload its content again.
- **Where `upload` works:** a command or webhook handler; a job's or event
  handler's run (`handle`, or a job's `execute` and `onSucceeded`), including
  a `JobError.Permanent`'s `events`; and a tracked effect's `onSucceeded`. In
  any other hook (`onSkipped`, an effect's `execute`, `onTerminalFailure` or
  `onNeedsManualReconciliation`, a migration) it throws and that hook's drafts are
  dropped. A scheduled batch (`DelayedEmission`, cron) cannot hold an upload draft:
  store the `file` on an entity in the batch that declares the upload, and let
  the scheduled work read it from that entity.
- **Link to it from a page with `Link(file)`**, or show an image with
  `img(src := file.url)`. `file.url` points at `__marcel/files/content/<key>`,
  a route the framework serves: proxied from S3 in prod, read from local disk
  in dev.
- **Read it in a JVM handler with `ports.fileStorage.read_!(file)`** (or
  `readString_!`). `ports.fileStorage.url(file)` is the address a page links
  to, usually a path with no scheme or host, so an email cannot carry it.
  `FileStorage` only reads: the app never writes or deletes a stored file.
- **A command never takes a `StoredFileRef` argument.** A caller could send
  any key, so the derivation refuses it at compile time. Take `FileContent`
  and upload it.

After a framework upgrade, if `put_!` or `delete_!` "is not a member of"
`FileStorage`, `StoredFile`, `WriteMode` or `StoredFilePath` is "Not found",
`FileStorage.read_!` or `url` refuses a `String` path, or a class extending
`FileStorage` "needs to be abstract", follow
`UPGRADING-READ-ONLY-FILE-STORAGE.md` beside this skill.

## Gotchas

- **Don't hand-edit the generated bundle.** `web/assets/` is for your
  assets; `app.js`/`app.css` are build output.
