import sbtcrossproject.CrossPlugin.autoImport.{crossProject, CrossType}

ThisBuild / version      := "0.1.0-SNAPSHOT"
ThisBuild / scalaVersion := "3.3.4"

lazy val root = project
  .in(file("."))
  .aggregate(shared.jvm, shared.js, server, client)
  .settings(
    name := "sikopi",
    publish / skip := true
  )

lazy val shared = crossProject(JSPlatform, JVMPlatform)
  .crossType(CrossType.Pure)
  .in(file("shared"))
  .settings(
    name := "sikopi-shared",
    libraryDependencies ++= Seq(
      "com.lihaoyi"   %%% "upickle" % "4.0.2",
      "org.scalameta" %%% "munit"   % "1.0.2" % Test
    )
  )

lazy val client = project
  .in(file("client"))
  .enablePlugins(ScalaJSPlugin)
  .dependsOn(shared.js)
  .settings(
    name := "sikopi-client",
    scalaJSUseMainModuleInitializer := true,
    Compile / mainClass := Some("sikopi.ui.Main"),
    Compile / fastLinkJS / scalaJSLinkerOutputDirectory :=
      (ThisBuild / baseDirectory).value / "server" / "static" / "js",
    Compile / fullLinkJS / scalaJSLinkerOutputDirectory :=
      (ThisBuild / baseDirectory).value / "server" / "static" / "js",
    libraryDependencies ++= Seq(
      "org.scala-js" %%% "scalajs-dom" % "2.8.1"
    )
  )

lazy val server = project
  .in(file("server"))
  .dependsOn(shared.jvm)
  .settings(
    name := "sikopi-server",
    Compile / mainClass := Some("sikopi.Main"),
    run / fork := true,
    run / javaHome := Some(file(sys.props("java.home"))), // server ikut pakai Java 21 seperti sbt
    run / baseDirectory := baseDirectory.value,
    (Compile / run) := (Compile / run).dependsOn(client / Compile / fastLinkJS).evaluated,
    libraryDependencies ++= Seq(
      "com.lihaoyi"   %% "cask"  % "0.11.3",
      "org.scalameta" %% "munit" % "1.0.2" % Test
    )
  )