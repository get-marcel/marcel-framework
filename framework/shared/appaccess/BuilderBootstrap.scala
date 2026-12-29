package marcel.appaccess

import java.time.Instant

import marcel.codec.MarcelCodec
import marcel.core.{Entity, RefTo}
import marcel.entity.{MarcelEntity, MarcelEntityCompanion, systemEntity}
import marcel.read.TypedDb
import marcel.values.Email

/** The app's builder bootstrap, recorded in the batch that grants the builder's access. */
@systemEntity
case class BuilderBootstrap(
    id: RefTo[BuilderBootstrap],
    createdAt: Instant,
    updatedAt: Instant,
    builderEmail: Email
) extends Entity[BuilderBootstrap] derives MarcelCodec, MarcelEntity

object BuilderBootstrap extends MarcelEntityCompanion[BuilderBootstrap]:
  def hasCompleted(using db: TypedDb[?]): Boolean =
    db.view[BuilderBootstrap].count > 0

  def builderEmail(using db: TypedDb[?]): Option[Email] =
    db.view[BuilderBootstrap].all.headOption.map(_.builderEmail)

case class NewBuilderBootstrap(builderEmail: Email) derives MarcelCodec
