package teststate.domzipper

import cats.instances.either._
import cats.instances.int._
import cats.instances.option._
import cats.instances.string._
import japgolly.microlibs.testutil.TestUtil._
import utest._

object ErrorHandlerTest extends TestSuite {

  override def tests = Tests {

    "attemptSuccess" - {
      assertEq(ErrorHandler.ReturnEither.attempt(42), Right(42))
    }

    "attemptWithMessage" - {
      assertEq(ErrorHandler.ReturnEither.attempt[Int](throw new RuntimeException("boom")), Left("boom"))
    }

    "attemptWithNullMessage" - {
      val ex = new NullPointerException()
      assertEq(ErrorHandler.ReturnEither.attempt[Int](throw ex), Left(ex.toString))
    }

    "attemptReturnOption" - {
      assertEq(ErrorHandler.ReturnOption.attempt[Int](throw new NullPointerException()), None)
    }

    "attemptThrowRethrows" - {
      val ex = new NullPointerException()
      val thrown = intercept[NullPointerException](ErrorHandler.Throw.attempt[Unit](throw ex))
      assert(thrown eq ex)
    }

    "toEither" - {
      "throw" - {
        assertEq(ErrorHandler.Throw.toEither(42), Right(42))
        assertEq(ErrorHandler.Throw.toEither[Int](ErrorHandler.Throw.fail("oops")), Left("oops"))
        val ex = new NullPointerException()
        assertEq(ErrorHandler.Throw.toEither[Int](throw ex), Left(ex.toString))
      }

      "either" - {
        assertEq(ErrorHandler.ReturnEither.toEither(Right(42)), Right(42))
        assertEq(ErrorHandler.ReturnEither.toEither[Int](Left("bad")), Left("bad"))
      }

      "option" - {
        assertEq(ErrorHandler.ReturnOption.toEither(Some(42)), Right(42))
        assert(ErrorHandler.ReturnOption.toEither[Int](None).isLeft)
      }
    }

    "trans" - {
      assertEq(ErrorHandler.Throw.trans(ErrorHandler.ReturnOption)(42), Some(42))
      assertEq(ErrorHandler.Throw.trans[Option, Int](ErrorHandler.ReturnOption)(ErrorHandler.Throw.fail("err")), None)
      assertEq(ErrorHandler.Throw.trans[ErrorHandler.ErrMsgOr, Int](ErrorHandler.ReturnEither)(ErrorHandler.Throw.fail("err")), Left("err"))

      assertEq(ErrorHandler.ReturnEither.trans(ErrorHandler.ReturnOption)(Right(7)), Some(7))
      assertEq(ErrorHandler.ReturnEither.trans[Option, Int](ErrorHandler.ReturnOption)(Left("err")), None)
      assertEq(ErrorHandler.ReturnEither.trans(ErrorHandler.Throw)(Right(7)), 7)
      val thrown1 = intercept[DomZipperException] {
        ErrorHandler.ReturnEither.trans[ErrorHandler.Id, Int](ErrorHandler.Throw)(Left("boom"))
        ()
      }
      assertEq(thrown1.getMessage, "boom")

      assertEq(ErrorHandler.ReturnOption.trans(ErrorHandler.ReturnEither)(Some(7)), Right(7))
      assert(ErrorHandler.ReturnOption.trans[ErrorHandler.ErrMsgOr, Int](ErrorHandler.ReturnEither)(None).isLeft)
      assertEq(ErrorHandler.ReturnOption.trans(ErrorHandler.Throw)(Some(7)), 7)
      intercept[DomZipperException] {
        ErrorHandler.ReturnOption.trans[ErrorHandler.Id, Int](ErrorHandler.Throw)(None)
        ()
      }
      ()
    }

    "mofN" - {
      val exports = new SharedExports {}
      import exports._
      assert((1 of 1) == MofN.Sole)
      assertEq((2 of 3).toString, "2 of 3")
      intercept[java.lang.AssertionError] { MofN(0, 1); () }
      intercept[java.lang.AssertionError] { MofN(1, 0); () }
      intercept[java.lang.AssertionError] { MofN(3, 2); () }
      ()
    }

  }
}
