package marcel.page

import scala.compiletime.{erasedValue, error, summonFrom}
import scala.deriving.Mirror

/** Derives framework evidence for replacing a page case's model while preserving its identity. */
sealed trait PageModel[Page[+_]]:
  private[marcel] def replace[M](page: Page[M], model: M): Page[M]

object PageModel:
  private type ModelOf[Page[+_], PageCase] = PageCase match
    case Page[model] => model

  inline def derived[Page[+_]](using mirror: Mirror.SumOf[Page[Any]]): PageModel[Page] =
    ${ PageModelMacro.derivedImpl[Page]('mirror) }

  private[marcel] inline def uncheckedDerived[Page[+_]](using
      mirror: Mirror.SumOf[Page[Any]]
  ): PageModel[Page] =
    val caseReplacements = replacements[Page, mirror.MirroredElemTypes].toArray
    sumReplacement(mirror, caseReplacements)

  inline given derivedPageModel[Page[+_]](using
      mirror: Mirror.SumOf[Page[Any]]
  ): PageModel[Page] = derived[Page]

  private trait CaseReplacement[PageCase, Model]:
    def replace(page: PageCase, model: Model): PageCase

  private trait FieldReplacement[Field, Model]:
    def replace(field: Field, model: Model): Field

  private inline def replacements[Page[+_], PageCases <: Tuple]: List[CaseReplacement[?, ?]] =
    inline erasedValue[PageCases] match
      case _: EmptyTuple => Nil
      case _: (pageCase *: remaining) =>
        replacement[Page, pageCase] :: replacements[Page, remaining]

  private inline def replacement[Page[+_], PageCase]
      : CaseReplacement[PageCase, ModelOf[Page, PageCase]] =
    summonFrom:
      case product: Mirror.ProductOf[PageCase] =>
        inline if hasModelField[product.MirroredElemLabels] then
          val fieldReplacements = fields[
            Page,
            PageCase,
            product.MirroredElemTypes,
            product.MirroredElemLabels
          ].toArray
          productReplacement(product, fieldReplacements)
        else
          summonFrom:
            case _: (ModelOf[Page, PageCase] =:= Nothing) =>
              identityReplacement[PageCase, Nothing]
                .asInstanceOf[CaseReplacement[PageCase, ModelOf[Page, PageCase]]]
            case _ =>
              error(
                "Every stateful Page case must have a `model` field whose type matches Page[M]."
              )
      case _ =>
        error("Every Page case must be a case class or a stateless case extending Page[Nothing].")

  private inline def hasModelField[Labels <: Tuple]: Boolean =
    inline erasedValue[Labels] match
      case _: EmptyTuple => false
      case _: ("model" *: remaining) => true
      case _: (_ *: remaining) => hasModelField[remaining]

  private inline def fields[Page[+_], PageCase, Fields <: Tuple, Labels <: Tuple]
      : List[FieldReplacement[?, ModelOf[Page, PageCase]]] =
    inline erasedValue[(Fields, Labels)] match
      case _: (EmptyTuple, EmptyTuple) => Nil
      case _: (field *: remainingFields, "model" *: remainingLabels) =>
        summonFrom:
          case _: (PageCase <:< Page[field]) =>
            summonFrom:
              case _: (field =:= ModelOf[Page, PageCase]) =>
                modelField[ModelOf[Page, PageCase]] :: fields[
                  Page,
                  PageCase,
                  remainingFields,
                  remainingLabels
                ]
              case _ =>
                error("A Page case's `model` field type must match the model in Page[M].")
          case _ =>
            error("A Page case's `model` field type must match the model in Page[M].")
      case _: (field *: remainingFields, _ *: remainingLabels) =>
        preservedField[field, ModelOf[Page, PageCase]] :: fields[
          Page,
          PageCase,
          remainingFields,
          remainingLabels
        ]

  private def sumReplacement[Page[+_]](
      mirror: Mirror.SumOf[Page[Any]],
      caseReplacements: Array[CaseReplacement[?, ?]]
  ): PageModel[Page] =
    new PageModel[Page]:
      private[marcel] def replace[M](page: Page[M], model: M): Page[M] =
        caseReplacements(mirror.ordinal(page))
          .asInstanceOf[CaseReplacement[Page[M], M]]
          .replace(page, model)

  private def productReplacement[PageCase, Model](
      product: Mirror.ProductOf[PageCase],
      fieldReplacements: Array[FieldReplacement[?, Model]]
  ): CaseReplacement[PageCase, Model] =
    new CaseReplacement[PageCase, Model]:
      def replace(page: PageCase, model: Model): PageCase =
        val current = page.asInstanceOf[Product]
        val fields = Array.tabulate(current.productArity): index =>
          fieldReplacements(index)
            .asInstanceOf[FieldReplacement[Any, Model]]
            .replace(current.productElement(index), model)
        product.fromProduct(Tuple.fromArray(fields))

  private def identityReplacement[PageCase, Model]: CaseReplacement[PageCase, Model] =
    new CaseReplacement[PageCase, Model]:
      def replace(page: PageCase, model: Model): PageCase = page

  private def modelField[Model]: FieldReplacement[Model, Model] =
    new FieldReplacement[Model, Model]:
      def replace(field: Model, model: Model): Model = model

  private def preservedField[Field, Model]: FieldReplacement[Field, Model] =
    new FieldReplacement[Field, Model]:
      def replace(field: Field, model: Model): Field = field
