package teststate.domzipper

/** An exception thrown when a DomZipper operation fails and the [[ErrorHandler]] is set to throw exceptions.
  *
  * @since 3.3.0
  */
class DomZipperException(message: String) extends RuntimeException(message)
