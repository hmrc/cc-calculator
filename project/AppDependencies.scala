import sbt.*
import play.sbt.PlayImport.*

object AppDependencies {

  private val bootstrapVersion = "10.10.0"

  val compile: Seq[ModuleID] = Seq(
    ws,
    "uk.gov.hmrc"                  %% "bootstrap-backend-play-30" % bootstrapVersion,
    "org.json4s"                   %% "json4s-jackson"            % "4.1.0-M8",
    "com.fasterxml.jackson.module" %% "jackson-module-scala"      % "2.23.0"
  )

  val test: Seq[ModuleID] = Seq(
    "uk.gov.hmrc" %% "bootstrap-test-play-30" % bootstrapVersion % Test
  )

  val all: Seq[ModuleID] = compile ++ test
}
