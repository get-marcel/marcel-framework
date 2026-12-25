package marcel.cli.inspection.tasty

import scala.quoted.Quotes
import scala.reflect.TypeTest
import scala.tasty.inspector.{Inspector, Tasty}

/** One platform's compiled workspace, as one inspection pass reads it. */
private[cli] final class WorkspaceTasty[Q <: Quotes & Singleton](using val quotes: Q)(
    val trees: List[quotes.reflect.Tree],
    val sources: WorkspaceSources
):
  import quotes.reflect.*

  lazy val framework: FrameworkSymbols[Q] = FrameworkSymbols[Q]

  lazy val definitions: List[AppDefinition[Definition]] = AppDefinitions.read(trees, sources)

  final case class Application(apply: Apply, owner: Symbol)

  lazy val classes: List[AppDefinition[ClassDef]] = definitionsOf[ClassDef]

  lazy val members: List[AppDefinition[ValOrDefDef]] = definitionsOf[ValOrDefDef]

  lazy val methods: WorkspaceMethods[Q] = WorkspaceMethods[Q](members)

  lazy val appMain: Option[AppDefinition[ClassDef]] =
    classes.find(found => AppDefinitions.isAppMain(found.definition.symbol))

  lazy val applications: List[Application] =
    trees.flatMap(tree =>
      TreeSearch.collectWithOwner(tree, Symbol.spliceOwner) {
        case (apply: Apply, owner) => List(Application(apply, owner))
        case _ => Nil
      }
    )

  private def definitionsOf[D <: Definition](using
      kind: TypeTest[Tree, D]
  ): List[AppDefinition[D]] =
    definitions.collect { case AppDefinition(kind(definition), location, root) =>
      AppDefinition(definition, location, root)
    }

/** A pass that reads one platform's workspace TASTy into a value. */
private[cli] abstract class TastyPass[A](sources: WorkspaceSources, unread: A) extends Inspector:
  // Inspector.inspect returns Unit, so the read value can only be kept here.
  private var recorded: Option[A] = None

  protected def read(using quotes: Quotes)(tasty: WorkspaceTasty[quotes.type]): A

  final def inspect(using quotes: Quotes)(tastys: List[Tasty[quotes.type]]): Unit =
    recorded = Some(read(WorkspaceTasty[quotes.type](tastys.map(_.ast), sources)))

  /** The inspector never calls `inspect` when no TASTy file is read. */
  def result: A = recorded.getOrElse(unread)
