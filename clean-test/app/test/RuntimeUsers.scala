//> using target.platform jvm

package app

import cats.effect.IO
import marcel.core.*
import marcel.entity.*
import marcel.runtime.*
import marcel.values.*
import marcel.auth.{RegisterUserCommand, RegisterUserHandler}

import java.util.UUID

object RuntimeUsers:
  def register[Auth, CPorts, EPorts](
      runtime: Runtime[IO, Auth, CPorts, EPorts],
      email: String
  ): IO[RefTo[User]] =
    for
      events <- runtime.invoke(
        RegisterUserHandler,
        RegisterUserCommand(Email.unsafe(email), hashedPassword = "unused"),
        clientReqId = ClientReqId(UUID.randomUUID().toString)
      )
      userRef <- IO.fromOption(
        events.collectFirst:
          case created: Event.EntityCreated if created.entity == MarcelEntity.of[User].name =>
            RefTo[User](created.ref.value)
      )(IllegalStateException("RegisterUser persisted no user"))
    yield userRef
