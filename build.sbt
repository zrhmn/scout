ThisBuild / organization  := "io.github.zrhmn"
ThisBuild / homepage      := Some(url("https://github.com/zrhmn/scout"))
ThisBuild / licenses      := List("MIT" -> url("https://opensource.org/licenses/MIT"))
ThisBuild / versionScheme := Some("semver-spec")

ThisBuild / scalaVersion := "3.3.8"
ThisBuild / tpolecatExcludeOptions ++= Set(org.typelevel.scalacoptions.ScalacOptions.warnError)

// Semanticdb is required for scalafix
ThisBuild / semanticdbEnabled := true
ThisBuild / semanticdbVersion := scalafixSemanticdb.revision

lazy val scout = project.in(file("."))
    .settings(
      name        := "scout",
      description := "Scout jobs for Zia",

      libraryDependencies ++= Seq(
        "org.typelevel" %% "cats-effect"         % "3.7.0",
        "com.monovore"  %% "decline-effect"      % "2.6.2",
        "org.http4s"    %% "http4s-ember-client" % "0.23.34",
        "org.jsoup"      % "jsoup"               % "1.22.2",
        "org.typelevel" %% "cats-parse"          % "1.1.0",
      ),
    )
    .enablePlugins(DynVerPlugin, BuildInfoPlugin)
    .settings(
      buildInfoPackage := "io.github.zrhmn.scout",
      buildInfoKeys ++= Seq(
        "buildTimestamp" -> java.time.Instant.now().toString,
      ),
    )
    .enablePlugins(NativeImagePlugin)
    .settings(
      Compile / mainClass  := Some("io.github.zrhmn.scout.Main"),
      Compile / run / fork := true,

      nativeImageJvm     := "graalvm-java23",
      nativeImageVersion := "23.0.2",
      nativeImageOptions ++= Seq("--no-fallback"),
    )
