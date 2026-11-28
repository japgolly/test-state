package teststate.example.rest

import cats.effect.IO
import java.util.UUID
import sttp.client4.httpclient.cats.HttpClientCatsBackend
import sttp.model.Uri
import teststate.example.rest.TestDsl._
import teststate.example.rest.TestState._
import utest._

object RestTest extends TestSuite {
  override def tests = Tests {
    import cats.effect.unsafe.implicits.global
    startServerAndRunTest.unsafeRunSync()
  }

  def startServerAndRunTest: IO[Unit] =
    (for {
      server <- RestServer.server
      http   <- HttpClientCatsBackend.resource[IO]()
      } yield (server, http)
    ).use { case (server, http) =>
      for {
        id      <- IO.delay(UUID.randomUUID())
        _       <- IO.println(s"Test user ID: $id")
        baseUri <- IO.delay(Uri.unsafeApply("127.0.0.1", server.address.getPort))
        _       <- IO.println(s"REST server uri: $baseUri")
        ref      = Ref(id, baseUri, http)
        report  <- test(ref)
      } yield report.assert(useFailSettingsOnPass = true)
    }

  def test(ref: Ref): IO[Report[String]] = {
    val observer = dsl.observer(ref =>
      for {
        getUser <- ref.call(Endpoints.userGet)(ref.testUserId)
      } yield Obs(getUser.body.toOption)
    )

    val invariants =
      userName.assert.equal

    val test =
      createUser("Alice") >> deleteUser

    Plan(test, invariants)
      .withInitialState(State(None))
      .withObserver(observer)
      .withRef(ref)
      .run()
  }
}
