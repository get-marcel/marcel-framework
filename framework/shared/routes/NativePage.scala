package marcel.routes

/** A full-document destination owned and served by the framework. */
enum NativePage(private[marcel] val path: String):
  case Login extends NativePage("auth/login")
  case Register extends NativePage("auth/register")
  case People extends NativePage("auth/people")
