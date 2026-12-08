package teststate.dsl

import teststate.typeclass.{Display, Equal}

trait DisplayFailure[-AA, +E] {
  def expectedEqual      [A <: AA](expected: A, actual: A)         (implicit s: Display[A]): E
  def expectedToChange   [A <: AA](a: A)                           (implicit s: Display[A]): E
  def expectedChange     [A <: AA](from: A, expected: A, actual: A)(implicit s: Display[A]): E

  /** @since 3.3.0 */
  def expectedNotEqual   [A <: AA](actual: A)                      (implicit s: Display[A]): E =
    expectedToChange(actual)

  /** @since 3.3.0 */
  def expectedNotChange  [A <: AA](from: A, actual: A)             (implicit s: Display[A]): E =
    expectedEqual(expected = from, actual = actual)

  final def expectMaybeEqual[A <: AA](expEqual: Boolean, ex: A, actual: A)(implicit s: Display[A], e: Equal[A]): Option[E] =
    if (expEqual)
      expectEqual(ex, actual)
    else
      expectNotEqual(ex, actual)

  final def expectEqual[A <: AA](expected: A, actual: A)(implicit s: Display[A], e: Equal[A]): Option[E] =
    if (e.equal(expected, actual))
      None
    else
      Some(expectedEqual(expected = expected, actual = actual))

  final def expectNotEqual[A <: AA](unexpected: A, actual: A)(implicit s: Display[A], e: Equal[A]): Option[E] =
    if (e.equal(unexpected, actual))
      Some(expectedNotEqual(actual = actual))
    else
      None

  final def expectChange[A <: AA](from: A, expected: A, actual: A)(implicit s: Display[A], e: Equal[A]): Option[E] =
    if (e.equal(expected, actual))
      None
    else if (e.equal(from, actual))
      Some(expectedToChange(actual))
    else
      Some(expectedChange(from = from, expected = expected, actual = actual))

  /** @since 3.3.0 */
  final def expectNotChange[A <: AA](from: A, unexpected: A, actual: A)(implicit s: Display[A], e: Equal[A]): Option[E] =
    if (e.equal(unexpected, actual))
      if (e.equal(from, actual))
        Some(expectedToChange(actual))
      else
        Some(expectedNotChange(from = from, actual = actual))
    else
      None

  /** @since 3.3.0 */
  final def expectToChange[A <: AA](from: A, actual: A)(implicit s: Display[A], e: Equal[A]): Option[E] =
    if (e.equal(from, actual))
      Some(expectedToChange(actual))
    else
      None

  /** @since 3.3.0 */
  final def expectNoChange[A <: AA](from: A, actual: A)(implicit s: Display[A], e: Equal[A]): Option[E] =
    if (e.equal(from, actual))
      None
    else
      Some(expectedNotChange(from = from, actual = actual))
}

object DisplayFailure {
  implicit object ToString extends DisplayFailure[Any, String] {
    private def got[A](actual: A)(implicit s: Display[A]): String = {
      // No need to display expected because it's displayed as part of the step
      // TODO Seeing as everything is so configurable there should be an option so that reporters can instruct the
      // step name and this failure to display "expected" or not.
      val a = s(actual)
      if (a.contains('\n'))
        "Got:\n  " + a.replace("\n", "\n  ")
      else
        s"Got $a."
    }

    override def expectedEqual[A](expected: A, actual: A)(implicit s: Display[A]) =
      got(actual)

    override def expectedNotEqual[A](actual: A)(implicit s: Display[A]) =
      got(actual)

    override def expectedToChange[A](a: A)(implicit s: Display[A]) =
      s"Expected ${s(a)} to change, but it didn't."

    override def expectedChange[A](from: A, expected: A, actual: A)(implicit s: Display[A]) =
      s"Got ${s(actual)}, expected ${s(from)} to change into ${s(expected)}."

    override def expectedNotChange[A](from: A, actual: A)(implicit s: Display[A]) =
      s"${s(from)} changed into ${s(actual)}."
  }
}
