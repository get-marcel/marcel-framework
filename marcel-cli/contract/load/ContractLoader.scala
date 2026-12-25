package marcel.cli.contract.load

import cats.data.NonEmptyList
import io.circe.{CursorOp, DecodingFailure}
import io.circe.parser.decode
import marcel.cli.contract.model.*
import marcel.cli.contract.rules.*
import marcel.cli.env.*
import marcel.cli.report.*
import marcel.cli.workspace.*

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import scala.util.control.NonFatal

/** Why a workspace has no contract a command may act on. */
enum ContractRejected:
  /** Missing, off-schema or undecodable: there is no contract to hash. */
  case Unreadable(issues: NonEmptyList[Diagnostic])

  /** At least one semantic rule failed; warnings travel along. */
  case Invalid(hash: ContractHash, issues: NonEmptyList[Diagnostic])

  def report: ContractReport = this match
    case Unreadable(issues) => ContractReport.invalid(issues.toList)
    case Invalid(hash, issues) => ContractReport.validated(hash, issues.toList)

final case class LoadedContract(contract: Contract, hash: ContractHash, warnings: List[Diagnostic])

/** The one way to read a workspace's contract. */
object ContractLoader:
  import ContractCode.*

  def load(workspace: WorkspaceLayout): Either[ContractRejected, LoadedContract] =
    val source = workspace.appContractForRead
    read(source).flatMap(raw => fromJson(raw, CliEnv.contractSchemaPath(source)))

  /** Validates `raw` read as the current version; the hash is of `raw` as saved. */
  private[cli] def fromJson(
      raw: String,
      schemaPath: Path
  ): Either[ContractRejected, LoadedContract] =
    val current = ContractUpgrade.current(raw)
    for
      _ <- conformsToSchema(schemaPath, current)
      document <- decoded(current)
      loaded <- validated(document, ContractHash.of(raw))
    yield loaded

  private def read(path: Path): Either[ContractRejected, String] =
    if !Files.isRegularFile(path) then
      Left(unreadable(Diagnostic(ContractFileMissing, path.toString, "contract file not found")))
    else
      try Right(Files.readString(path, StandardCharsets.UTF_8))
      catch
        case NonFatal(error) =>
          Left(
            unreadable(
              Diagnostic(
                ContractFileMissing,
                path.toString,
                s"contract file could not be read: ${error.getMessage}"
              )
            )
          )

  private def conformsToSchema(schemaPath: Path, raw: String): Either[ContractRejected, Unit] =
    val issues =
      if !Files.isRegularFile(schemaPath) then
        List(
          Diagnostic(
            ContractSchemaMissing,
            schemaPath.toString,
            "canonical app-contract.schema.json is missing"
          )
        )
      else
        JsonSchemaCheck.diagnostics(
          schemaPath,
          raw,
          ContractSchemaError,
          JsonSchemaCheck.ReportedAt.ViolatingNode
        )
    NonEmptyList.fromList(issues).map(ContractRejected.Unreadable(_)).toLeft(())

  private def decoded(raw: String): Either[ContractRejected, ContractDocument] =
    decode[ContractDocument](raw).left.map { error =>
      val path = error match
        case failure: DecodingFailure => cursorPath(failure.history)
        case _ => ""
      unreadable(
        Diagnostic(
          ContractDecodeError,
          path,
          error.getMessage,
          hint = Some(
            s"Use schemaVersion ${ContractDocument.CurrentSchemaVersion} and the structured AppContract fields."
          )
        )
      )
    }

  private def validated(
      document: ContractDocument,
      hash: ContractHash
  ): Either[ContractRejected, LoadedContract] =
    checkedContract(document) match
      case Left(issues) => Left(ContractRejected.Invalid(hash, issues))
      case Right((contract, warnings)) => Right(LoadedContract(contract, hash, warnings))

  private[cli] def checkedContract(
      document: ContractDocument
  ): Either[NonEmptyList[Diagnostic], (Contract, List[Diagnostic])] =
    ContractReferences.resolve(document).flatMap { references =>
      val issues = ContractValidator.validate(references)
      NonEmptyList
        .fromList(issues)
        .filter(found => Diagnostic.hasError(found.toList))
        .toLeft(Contract(references) -> issues)
    }

  private def unreadable(issue: Diagnostic): ContractRejected =
    ContractRejected.Unreadable(NonEmptyList.one(issue))

  /** Renders decoder locations as contract paths. */
  private[load] def cursorPath(history: List[CursorOp]): String =
    history.reverse
      .collect {
        case CursorOp.DownField(name) => s".$name"
        case CursorOp.DownArray => "[]"
        case CursorOp.MoveRight => "[]"
      }
      .mkString
      .stripPrefix(".")
