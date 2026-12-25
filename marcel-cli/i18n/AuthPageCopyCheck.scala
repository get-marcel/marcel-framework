package marcel.cli.i18n

import marcel.auth.{AuthPageAsset, AuthPageText}
import marcel.cli.report.*
import marcel.cli.workspace.*

import java.nio.charset.StandardCharsets
import java.nio.file.Files
import scala.util.control.NonFatal

private[cli] object AuthPageCopyCheck:

  def check(workspace: WorkspaceLayout, source: CopySource): List[Diagnostic] = source match
    case CopySource.ContractOnly => Nil
    case CopySource.App(appCopy) =>
      AuthPageAsset.values.toList.flatMap { asset =>
        val relativePath = WorkspaceLayout.webFile(asset.overrideFileName)
        val path = workspace.resolve(relativePath)
        try
          if !Files.exists(path) then Nil
          else
            val body = Files.readString(path, StandardCharsets.UTF_8)
            AuthPageText.unknownAppReferences(body, appCopy) match
              case Nil => Nil
              case ids =>
                List(
                  Diagnostic(
                    I18nCode.I18nAuthCopyUnknown,
                    relativePath,
                    s"unknown app copy reference(s): ${ids.mkString(", ")}",
                    hint = Some(
                      "Fix the reference or register a text definition with that id in " +
                        "app.Copy.definitions."
                    )
                  )
                )
        catch
          case NonFatal(failure) =>
            val detail = Option(failure.getMessage).getOrElse(failure.getClass.getSimpleName)
            List(
              Diagnostic(
                I18nCode.I18nFileInvalid,
                relativePath,
                s"could not read auth override as UTF-8: $detail",
                hint = Some("Save the file as UTF-8 and make it readable, then rerun marcel i18n.")
              )
            )
      }
