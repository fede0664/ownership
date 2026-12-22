val scalaV = "3.10.1"

import scala.scalanative.build.*

scalaVersion := scalaV
githubOwner := "ferfedec"
githubRepository := "axion"
publish / skip := true
versionScheme := Some("early-semver")

val munitV = "1.3.6"
val munitCatsEffectV = "2.2.1"

val catsEffectV = "3.7.1"

version := "0.1.0-SNAPSHOT"

lazy val commonSettings = Seq(
  organization := "ferfedec",
  scalacOptions ++= Seq(
    "-Werror",
    "-language:strictEquality",
    "-new-syntax",
    "-source:future",
    "-preview",
    "-Yexplicit-nulls",
    "-experimental"
  )
)

lazy val ownership = projectMatrix
  .in(file("ownership"))
  .settings(
    name := "ownership",
    commonSettings,
    publish / skip := false,
    libraryDependencies ++= Seq(
      "org.scalameta" %% "munit" % munitV % Test,
      "org.typelevel" %% "munit-cats-effect" % munitCatsEffectV % Test
    ),
    Test / parallelExecution := false
  )
  .nativePlatform(scalaVersions = Seq(scalaV))

lazy val examples = projectMatrix
  .in(file("examples"))
  .settings(
    name := "examples",
    commonSettings,
    libraryDependencies += "org.typelevel" %% "cats-effect" % catsEffectV,
    publish / skip := true,
    nativeConfig ~= {
      _.withLTO(LTO.thin)
        .withMode(Mode.releaseFast)
      // .withGC(GC.none)
    },
    Compile / mainClass := Some("examples.demo")
  )
  .nativePlatform(scalaVersions = Seq(scalaV))
  .dependsOn(ownership)
