package teststate.example.playwright

/**
  * Build a TestState configuration for this project.
  *
  * See `/doc/USAGE.md` for more info.
  */
object TestState
  extends teststate.Exports
    with teststate.domzipper.playwright.Exports
