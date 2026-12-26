# Read-only FileStorage in framework 95.0.0

App code no longer writes or deletes stored files: a handler declares an
upload, and the framework stores it and deletes it once nothing names it.
`FileStorage` lost `put_!` and `delete_!`; `StoredFile`, `WriteMode` and the
Scala.js `StoredFilePath` are gone; `read_!`, `readString_!` and `url` take a
`StoredFileRef`, and `url` returns a `String` instead of an `Either`.

Done when the app compiles and boots on its existing data.

1. **Keep a `StoredFileRef` where the app kept a path.** Change each entity
   field holding a stored file's path from `String` to `StoredFileRef`, or
   from `Option[String]` to `Option[StoredFileRef]`, keeping its name. A
   stored value is used as the file's key exactly as it is, but `put_!`
   stored each file at its path trimmed and normalized, so repair the values
   with a schema evolution (`data-migration` skill):

   <!-- compile-check -->
   ```scala
   import java.nio.file.Path
   import java.time.LocalDate

   object RepairAvatarKeys extends Migration[Schema]:
     val date = LocalDate.of(2026, 11, 13)
     val slug = "repair_avatar_keys"

     override val schemaEvolutions: List[SchemaEvolution] = List(
       evolutionFor[Profile]
         .custom(data =>
           data.get("avatar").flatMap(_.asString) match
             case Some(path) if path.trim.isEmpty => data.updated("avatar", Json.Null)
             case Some(path) =>
               data.updated("avatar", Json.fromString(Path.of(path.trim).normalize().toString))
             case None => data
         )
         .build
     )
   ```

   It clears only text `trim` empties and normalizes the rest. A field that
   stored the `StoredFile.path` `put_!` returned already holds keys: keep
   only the blank case and end with `case _ => data`.

2. **Change the field's type in `.studio/app-contract.json`** from its text
   shape, such as `{"kind":"text", ...}`, to exactly `{"kind":"file"}`,
   keeping the rest of the field. That is the only contract edit this
   upgrade allows.

3. **Replace each `put_!` with a declared upload,**
   `StoredFileRef.upload(FileContent(name, None, bytes.toVector))`, named
   after the last segment of the path given to `put_!`, with a media type
   such as `Some("application/pdf")` when `put_!` was given one. Return its
   `draft` and store its `file` in the field in the same batch, as the
   app-assets skill shows. Keep every command argument, even one the handler
   no longer reads. A handler that read the file back right after writing it
   uses the bytes it already has.

4. **Remove each `delete_!`** and keep the handler clearing or replacing the
   field. Files `put_!` stored stay in storage and keep being served at
   their old link.

5. **Read and link through the reference:** `read_!(file)`,
   `readString_!(file)`, and `url(file)` without the `Either`. In page code,
   the field replaces `StoredFilePath(path)`: `Link(file)`,
   `PageEffect.Navigate(file)` or `img(src := file.url)`. Remove the app's
   own `FileStorage` class and use `FileStorage.fromEnv()`.

6. **Update the tests.** Bind `new InMemoryFileStorage` where a test bound
   its own `FileStorage` class, and delete that class. Seed a file by
   running the command that uploads it, and check it with
   `world.ports.fileStorage.bytesOf(file)`. A test that checked `delete_!`
   checks that the field was cleared.

7. **A path the app rebuilds, such as `s"avatars/${profile.id.value}.png"`,
   or keeps in a list or JSON field** has no field to become a
   `StoredFileRef`, and this upgrade cannot add or reshape one. Keep that
   feature working as far as it can, finish the rest of the upgrade, and
   tell the user which files could not be carried over.

Report each field you changed, each `delete_!` you removed, and what changes
for app users:

- A failed file write rejects the command with `FILE_UPLOAD_FAILED`.
- A new upload's link ends in `marcel-uploads/<uuid>/<file name>` instead of
  the app's path, and the browser saves its download under the uploaded
  file's name.
- A stored file a browser could run, such as HTML or SVG, downloads when
  opened instead of showing in the browser; an SVG in an `img` still shows.
- A file stored before the upgrade keeps being served at its old link, even
  after the app user deletes or replaces it.
