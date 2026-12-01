name         := "adventofcode2023"
organization := "nl.gn0s1s"
startYear    := Some(2023)

developers := List(
  Developer(
    id = "philippus",
    name = "Philippus Baalman",
    email = "",
    url = uri("https://github.com/philippus")
  )
)

scalaVersion := "3.10.1"

scalacOptions += "--deprecation"

mainClass.withRank(KeyRanks.Invisible) := Some("adventofcode2024.day1.Day1")

libraryDependencies ++= Seq(
  "org.scalameta"     %% "munit"                     % "1.3.6" % Test,
  "org.scalameta"     %% "munit-scalacheck"          % "1.3.1" % Test,
  "io.spray"          %% "spray-json"                % "1.3.6",
  "nl.gn0s1s"         %% "between"                   % "0.6.0",
  "org.apache.pekko"  %% "pekko-actor-typed"         % "2.0.0",
  "org.apache.pekko"  %% "pekko-actor-testkit-typed" % "2.0.0" % Test,
  "ch.qos.logback"     % "logback-classic"           % "1.6.8",
  "com.github.vagmcs" %% "optimus"                   % "3.4.5",
  "com.github.vagmcs" %% "optimus-solver-oj"         % "3.4.5"
)
