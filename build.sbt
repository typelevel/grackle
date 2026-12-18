import scala.concurrent.duration.DurationInt
import scala.sys.process._

import nl.zolotko.sbt.jfr.{JfrRecorderOptions, JfrRecording}
import org.typelevel.sbt.gha.{Permissions, PermissionValue}
import spray.revolver.Actions._

val catsVersion = "2.13.0"
val catsParseVersion = "1.1.0"
val catsEffectVersion = "3.7.1"
val circeVersion = "0.14.17"
val disciplineMunitVersion = "2.0.0"
val doobieVersion = "1.0.0-RC14"
val fs2Version = "3.16.0"
val http4sVersion = "0.23.39"
val http4sJdkHttpClientVersion = "0.10.0"
val kindProjectorVersion = "0.13.4"
val literallyVersion = "1.2.0"
val logbackVersion = "1.6.10"
val log4catsVersion = "2.8.0"
val mariadbDriverVersion = "3.5.11"
val mssqlDriverVersion = "13.6.3.jre11"
val munitVersion = "1.3.7"
val munitCatsEffectVersion = "2.2.1"
val munitScalaCheckVersion = "1.3.1"
val mysqlDriverVersion = "26.10.0"
val oracleDriverVersion = "23.26.4.0.0"
val otel4sVersion = "1.3.0"
val postgresVersion = "42.7.15"
val skunkVersion = "1.0.0"
val sqliteDriverVersion = "3.55.0.0"
val h2DriverVersion = "2.5.252"
val shapeless2Version = "2.3.13"
val shapeless3Version = "3.6.0"
val sourcePosVersion = "1.2.0"
val typenameVersion = "1.1.2"

val Scala2 = "2.13.18"
val Scala3 = "3.3.9"

ThisBuild / scalaVersion := Scala2
ThisBuild / crossScalaVersions := Seq(Scala2, Scala3)
ThisBuild / tlJdkRelease := Some(11)

ThisBuild / tlBaseVersion := "0.33"
ThisBuild / startYear := Some(2019)
ThisBuild / licenses := Seq(License.Apache2)
ThisBuild / developers := List(
  Developer(
    "milessabin",
    "Miles Sabin",
    "miles@milessabin.com",
    url("http://milessabin.com/blog")),
  Developer("tpolecat", "Rob Norris", "rnorris@gemini.edu", url("http://www.tpolecat.org"))
)

ThisBuild / tlFatalWarnings := sys.env.contains("CI")
ThisBuild / tlCiReleaseBranches := Seq("main")
ThisBuild / githubWorkflowBuild ~= { steps =>
  Seq(
    WorkflowStep.Sbt(
      commands = List("headerCheckAll"),
      name = Some("Check Headers")
    ),
    WorkflowStep.Sbt(
      commands = List("checkTestData", "genTestData"),
      name = Some("Check and build the test data")
    ),
    WorkflowStep.Run(
      // The scripts have to exist before this: compose mounts target/testdata into the
      // containers, and a database only reads its init directory on a first start.
      commands = List("docker compose up --force-recreate -d --wait --quiet-pull"),
      name = Some("Start up test databases")
    )
  ) ++ steps
}
ThisBuild / githubWorkflowJavaVersions := Seq(JavaSpec.temurin("11"))
ThisBuild / tlBspCrossProjectPlatforms := Set(JVMPlatform)
ThisBuild / githubWorkflowPermissions := Some(Permissions.Specify.defaultRestrictive)
ThisBuild / githubWorkflowIncludeClean := false

ThisBuild / githubWorkflowGeneratedCI ~= {
  _.map { job =>
    if (Set("dependency-submission", "site")(job.id))
      job.withPermissions(
        Some(Permissions.Specify.defaultRestrictive.withContents(PermissionValue.Write)))
    else if (job.id == "build")
      job.withSteps(job.steps.map {
        case use: WorkflowStep.Use
            if use.ref == UseRef.Public("actions", "upload-artifact", "v5") =>
          use.concatParams(List("retention-days" -> "1"))
        case step => step
      })
    else job
  }
}

ThisBuild / githubWorkflowAddedJobs +=
  WorkflowJob(
    id = "coverage",
    name = s"Generate coverage report (2.13 JVM only)",
    scalas = Nil,
    sbtStepPreamble = Nil,
    steps = githubWorkflowJobSetup.value.toList ++
      List(
        WorkflowStep.Sbt(
          commands = List("genTestData"),
          name = Some("Build the test data")
        ),
        WorkflowStep.Run(
          commands = List("docker compose up --force-recreate -d --wait --quiet-pull"),
          name = Some("Start up test databases")
        ),
        WorkflowStep.Sbt(List("coverage", "rootJVM/test", "coverageReport")),
        WorkflowStep.Use(UseRef.Public("codecov", "codecov-action", "v3"))
      )
  )

ThisBuild / tlSitePublishBranch := Some("main")

lazy val genTestData =
  taskKey[Unit]("Build the container init scripts from the shared test data")
lazy val checkTestData =
  taskKey[Unit]("Check every dataset's scripts and CSVs against each other")
lazy val newDataset = inputKey[Unit]("Create an empty dataset directory: newDataset <name>")
lazy val allUp = taskKey[Unit]("Start all docker compose services")
lazy val allStop = taskKey[Unit]("Stop all docker compose services")
lazy val pgUp = taskKey[Unit]("Start Postgres")
lazy val pgStop = taskKey[Unit]("Stop Postgres")
lazy val oracleUp = taskKey[Unit]("Start Oracle")
lazy val oracleStop = taskKey[Unit]("Stop Oracle")
lazy val mssqlUp = taskKey[Unit]("Start SQL Server")
lazy val mssqlStop = taskKey[Unit]("Stop SQL Server")
lazy val mysqlUp = taskKey[Unit]("Start MySQL")
lazy val mysqlStop = taskKey[Unit]("Stop MySQL")
lazy val mariadbUp = taskKey[Unit]("Start MariaDB")
lazy val mariadbStop = taskKey[Unit]("Stop MariaDB")

ThisBuild / genTestData := GenTestData(buildRoot)
ThisBuild / checkTestData := {
  val problems = GenTestData.check(buildRoot)
  val log = streams.value.log
  problems.foreach(log.error(_))
  if (problems.nonEmpty) sys.error(s"${problems.size} problems in testdata")
}
ThisBuild / newDataset := NewDataset(buildRoot, Def.spaceDelimited("<name>").parsed)

// An input task is evaluated once per aggregated project, so without this newDataset creates the
// directory and then fails three times saying it exists. Plain tasks resolve to one scoped key
// and run once already.
ThisBuild / newDataset / aggregate := false
ThisBuild / allUp := dockerUp()
ThisBuild / allStop := dockerStop()
ThisBuild / pgUp := dockerUp("postgres")
ThisBuild / pgStop := dockerStop("postgres")
ThisBuild / oracleUp := dockerUp("oracle")
ThisBuild / oracleStop := dockerStop("oracle")
ThisBuild / mssqlUp := dockerUp("mssql")
ThisBuild / mssqlStop := dockerStop("mssql")
ThisBuild / mysqlUp := dockerUp("mysql")
ThisBuild / mysqlStop := dockerStop("mysql")
ThisBuild / mariadbUp := dockerUp("mariadb")
ThisBuild / mariadbStop := dockerStop("mariadb")

// The compose file is named relatively, so docker is already run from the build root; the
// generated init scripts are written relative to the same place.
def buildRoot: File = file(".").getAbsoluteFile

/**
 * Starts the named services, or every service when named none.
 */
def dockerUp(services: String*): Unit = {
  // A container only reads its init scripts the first time it starts, so they have to be
  // current before anything brings one up.
  GenTestData(buildRoot)
  runDocker("docker compose up -d --wait --quiet-pull", services)
}

/**
 * Stops the named services, or every service when named none.
 */
def dockerStop(services: String*): Unit =
  runDocker("docker compose stop", services)

def runDocker(cmd: String, services: Seq[String]): Unit =
  require((cmd +: services).mkString(" ").! == 0, s"docker indicated an error")

lazy val commonSettings = Seq(
  // scalacOptions --= Seq("-Wunused:params", "-Wunused:imports", "-Wunused:patvars", "-Wdead-code", "-Wunused:locals", "-Wunused:privates", "-Wunused:implicits"),
  scalacOptions -= "-Wunused:privates", // Temporarily disable unused privates warning due to spurious warnings in Scala 3.3.7
  scalacOptions ++= Seq("-Xlint:-pattern-shadow").filterNot(_ => tlIsScala3.value),
  resolvers += Resolver.sonatypeCentralSnapshots,
  libraryDependencies ++= Seq(
    "org.scalameta" %%% "munit" % munitVersion % "test",
    "org.scalameta" %%% "munit-scalacheck" % munitScalaCheckVersion % "test",
    "org.typelevel" %%% "cats-laws" % catsVersion % "test",
    "org.typelevel" %%% "discipline-munit" % disciplineMunitVersion % "test",
    "org.typelevel" %%% "munit-cats-effect" % munitCatsEffectVersion % "test",
    "io.circe" %%% "circe-literal" % circeVersion % "test",
    "io.circe" %%% "circe-jawn" % circeVersion % "test",
    "io.circe" %%% "circe-parser" % circeVersion % "test"
  ) ++ Seq(
    compilerPlugin(
      "org.typelevel" %% "kind-projector" % kindProjectorVersion cross CrossVersion.full)
  ).filterNot(_ => tlIsScala3.value),
  headerMappings := headerMappings.value + (HeaderFileType.scala -> HeaderCommentStyle.cppStyleLineComment),
  headerLicense := Some(
    HeaderLicense.Custom(
      """|Copyright (c) 2016-2025 Association of Universities for Research in Astronomy, Inc. (AURA)
         |Copyright (c) 2016-2025 Grackle Contributors
         |
         |Licensed under the Apache License, Version 2.0 (the "License");
         |you may not use this file except in compliance with the License.
         |You may obtain a copy of the License at
         |
         |  http://www.apache.org/licenses/LICENSE-2.0
         |
         |Unless required by applicable law or agreed to in writing, software
         |distributed under the License is distributed on an "AS IS" BASIS,
         |WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
         |See the License for the specific language governing permissions and
         |limitations under the License.
         |""".stripMargin
    ))
)

lazy val nativeSettings = Seq(
  // Native was updated to 0.5 in 0.26.1
  tlVersionIntroduced := Map(
    "2.13" -> "0.26.1",
    "3" -> "0.26.1"
  )
)

lazy val dbTestSettings = Seq(
  Test / fork := true,
  Test / parallelExecution := false,
  // Several JDBC drivers (mssql-jdbc and mariadb-java-client at least) bind and read zone-free
  // java.sql.Timestamp values using the ambient JVM zone, so datetime tests fail unless the
  // timezone is fixed.
  Test / javaOptions += "-Duser.timezone=UTC"
)

lazy val modules: List[CompositeProject] = List(
  document,
  core,
  circe,
  sqlcore,
  sqlpg,
  doobiecore,
  doobiepg,
  doobieoracle,
  doobiemssql,
  doobiemysql,
  doobiemariadb,
  doobiesqlite,
  doobieh2,
  skunk,
  generic,
  http4s,
  docs,
  unidocs,
  demo,
  benchmarks,
  profile
)

lazy val root = tlCrossRootProject.aggregate(modules: _*).disablePlugins(RevolverPlugin)

lazy val document = crossProject(JVMPlatform, JSPlatform, NativePlatform)
  .crossType(CrossType.Pure)
  .in(file("modules/document"))
  .enablePlugins(AutomateHeaderPlugin)
  .disablePlugins(RevolverPlugin)
  .settings(commonSettings)
  .settings(
    name := "grackle-document",
    tlVersionIntroduced := Map("2.13" -> "0.33.0", "3" -> "0.33.0"),
    libraryDependencies ++=
      Seq(
        "org.typelevel" %%% "cats-parse" % catsParseVersion,
        "org.typelevel" %%% "cats-core" % catsVersion,
        "io.circe" %%% "circe-core" % circeVersion
      )
  )
  .jsSettings(
    scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.CommonJSModule))
  )

lazy val core = crossProject(JVMPlatform, JSPlatform, NativePlatform)
  .crossType(CrossType.Pure)
  .in(file("modules/core"))
  .enablePlugins(AutomateHeaderPlugin)
  .disablePlugins(RevolverPlugin)
  .dependsOn(document)
  .settings(commonSettings)
  .settings(
    name := "grackle-core",
    libraryDependencies ++=
      Seq(
        "org.typelevel" %%% "cats-core" % catsVersion,
        "org.typelevel" %%% "literally" % literallyVersion,
        "io.circe" %%% "circe-core" % circeVersion,
        "org.tpolecat" %%% "typename" % typenameVersion,
        "org.tpolecat" %%% "sourcepos" % sourcePosVersion,
        "co.fs2" %%% "fs2-core" % fs2Version
      )
  )
  .jsSettings(
    libraryDependencies += "io.github.cquiroz" %%% "scala-java-time" % "2.7.0",
    scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.CommonJSModule))
  )
  .nativeSettings(nativeSettings)

lazy val circe = crossProject(JVMPlatform, JSPlatform, NativePlatform)
  .crossType(CrossType.Pure)
  .in(file("modules/circe"))
  .enablePlugins(AutomateHeaderPlugin)
  .disablePlugins(RevolverPlugin)
  .dependsOn(core)
  .settings(commonSettings)
  .settings(
    name := "grackle-circe"
  )
  .nativeSettings(nativeSettings)

lazy val buildInfo = crossProject(JVMPlatform, JSPlatform, NativePlatform)
  .crossType(CrossType.Pure)
  .in(file("modules/build-info"))
  .enablePlugins(BuildInfoPlugin, NoPublishPlugin)
  .settings(commonSettings)
  .settings(
    buildInfoKeys += "baseDirectory" -> (LocalRootProject / baseDirectory).value.toString
  )
  .nativeSettings(nativeSettings)

lazy val sqlcore = crossProject(JVMPlatform, JSPlatform, NativePlatform)
  .crossType(CrossType.Pure)
  .in(file("modules/sql-core"))
  .enablePlugins(AutomateHeaderPlugin)
  .disablePlugins(RevolverPlugin)
  .dependsOn(core % "test->test;compile->compile", circe, buildInfo % Test)
  .settings(commonSettings)
  .settings(
    name := "grackle-sql-core",
    libraryDependencies ++= Seq(
      "io.circe" %%% "circe-generic" % circeVersion % "test",
      "co.fs2" %%% "fs2-io" % fs2Version % "test"
    )
  )
  .nativeSettings(nativeSettings)

lazy val sqlpg = crossProject(JVMPlatform, JSPlatform, NativePlatform)
  .crossType(CrossType.Full)
  .in(file("modules/sql-pg"))
  .enablePlugins(AutomateHeaderPlugin)
  .disablePlugins(RevolverPlugin)
  .dependsOn(sqlcore % "test->test;compile->compile", circe)
  .settings(commonSettings)
  .settings(
    name := "grackle-sql-pg"
  )
  .nativeSettings(nativeSettings)

lazy val doobiecore = project
  .in(file("modules/doobie-core"))
  .enablePlugins(AutomateHeaderPlugin)
  .disablePlugins(RevolverPlugin)
  .dependsOn(sqlcore.jvm % "test->test;compile->compile", circe.jvm)
  .settings(commonSettings)
  .settings(dbTestSettings)
  .settings(
    name := "grackle-doobie-core",
    libraryDependencies ++= Seq(
      "org.typelevel" %% "doobie-core" % doobieVersion,
      "org.typelevel" %% "log4cats-core" % log4catsVersion,
      "ch.qos.logback" % "logback-classic" % logbackVersion % "test"
    )
  )

lazy val doobiepg = project
  .in(file("modules/doobie-pg"))
  .enablePlugins(AutomateHeaderPlugin)
  .disablePlugins(RevolverPlugin)
  .dependsOn(
    doobiecore % "test->test;compile->compile",
    sqlpg.jvm % "test->test;compile->compile")
  .settings(commonSettings)
  .settings(dbTestSettings)
  .settings(
    name := "grackle-doobie-pg",
    Test / testOptions += Tests.Setup(_ => dockerUp("postgres")),
    libraryDependencies ++= Seq(
      "org.typelevel" %% "doobie-postgres-circe" % doobieVersion,
      // Pin transitive Postgres JDBC driver to >= 42.7.11 (CVE-2026-42198 / GHSA-98qh-xjc8-98pq)
      "org.postgresql" % "postgresql" % postgresVersion
    )
  )

lazy val doobieoracle = project
  .in(file("modules/doobie-oracle"))
  .enablePlugins(AutomateHeaderPlugin)
  .disablePlugins(RevolverPlugin)
  .dependsOn(doobiecore % "test->test;compile->compile")
  .settings(commonSettings)
  .settings(dbTestSettings)
  .settings(
    name := "grackle-doobie-oracle",
    Test / testOptions += Tests.Setup(_ => dockerUp("oracle")),
    libraryDependencies ++= Seq(
      "com.oracle.database.jdbc" % "ojdbc8" % oracleDriverVersion
    )
  )

lazy val doobiemssql = project
  .in(file("modules/doobie-mssql"))
  .enablePlugins(AutomateHeaderPlugin)
  .disablePlugins(RevolverPlugin)
  .dependsOn(doobiecore % "test->test;compile->compile")
  .settings(commonSettings)
  .settings(dbTestSettings)
  .settings(
    name := "grackle-doobie-mssql",
    Test / testOptions += Tests.Setup(_ => dockerUp("mssql")),
    libraryDependencies ++= Seq(
      "com.microsoft.sqlserver" % "mssql-jdbc" % mssqlDriverVersion
    )
  )

lazy val doobiemysql = project
  .in(file("modules/doobie-mysql"))
  .enablePlugins(AutomateHeaderPlugin)
  .disablePlugins(RevolverPlugin)
  .dependsOn(doobiecore % "test->test;compile->compile")
  .settings(commonSettings)
  .settings(dbTestSettings)
  .settings(
    name := "grackle-doobie-mysql",
    Test / testOptions += Tests.Setup(_ => dockerUp("mysql")),
    libraryDependencies ++= Seq(
      "com.mysql" % "mysql-connector-j" % mysqlDriverVersion
    )
  )

lazy val doobiemariadb = project
  .in(file("modules/doobie-mariadb"))
  .enablePlugins(AutomateHeaderPlugin)
  .disablePlugins(RevolverPlugin)
  .dependsOn(doobiecore % "test->test;compile->compile")
  .settings(commonSettings)
  .settings(dbTestSettings)
  .settings(
    name := "grackle-doobie-mariadb",
    Test / testOptions += Tests.Setup(_ => dockerUp("mariadb")),
    libraryDependencies ++= Seq(
      "org.mariadb.jdbc" % "mariadb-java-client" % mariadbDriverVersion
    )
  )

lazy val doobiesqlite = project
  .in(file("modules/doobie-sqlite"))
  .enablePlugins(AutomateHeaderPlugin)
  .disablePlugins(RevolverPlugin)
  .dependsOn(doobiecore % "test->test;compile->compile")
  .settings(commonSettings)
  .settings(dbTestSettings)
  .settings(
    name := "grackle-doobie-sqlite",
    // SQLite has no docker service: unlike Oracle/MSSQL, whose containers auto-run the scripts
    // mounted from target/testdata/<db>/, the test harness loads and executes them itself against
    // a fresh temp database file per suite. Pass the directory as a system property (fork'd tests
    // don't share the build's working directory) rather than relying on a relative path guess.
    Test / javaOptions += s"-Dgrackle.sqlite.testdata=${(ThisBuild / baseDirectory).value / "target" / "testdata" / "sqlite"}",
    // The other backends build the scripts on the way to starting their container; this one has
    // no container, so it builds them itself.
    Test / testOptions += Tests.Setup(_ => GenTestData(buildRoot)),
    // sqlite-jdbc's native cleanup on Connection#close touches JNI from what recent JDKs treat as
    // a restricted context; without this the forked test JVM logs "restricted method" warnings and
    // native handle teardown can throw spuriously. The flag only exists on JDK 17+ (JEP 412) -
    // older JVMs, such as CI's temurin@11, refuse to start when given it (the forked JVM inherits
    // the JDK sbt runs on), so it has to be supplied conditionally.
    Test / javaOptions ++= {
      if (sys.props("java.specification.version").toDouble >= 17)
        Seq("--enable-native-access=ALL-UNNAMED")
      else Nil
    },
    libraryDependencies ++= Seq(
      "org.xerial" % "sqlite-jdbc" % sqliteDriverVersion
    )
  )

lazy val doobieh2 = project
  .in(file("modules/doobie-h2"))
  .enablePlugins(AutomateHeaderPlugin)
  .disablePlugins(RevolverPlugin)
  .dependsOn(doobiecore % "test->test;compile->compile")
  .settings(commonSettings)
  .settings(dbTestSettings)
  .settings(
    name := "grackle-doobie-h2",
    // H2 has no docker service: the test harness seeds a fresh in-memory database per suite from
    // the generated scripts. Pass the directory as a system property (fork'd tests don't share the
    // build's working directory).
    Test / javaOptions += s"-Dgrackle.h2.testdata=${(ThisBuild / baseDirectory).value / "target" / "testdata" / "h2"}",
    // The container-backed backends build the scripts on the way to starting their container; this
    // one has no container, so it builds them itself.
    Test / testOptions += Tests.Setup(_ => GenTestData(buildRoot)),
    libraryDependencies ++= Seq(
      "org.typelevel" %% "doobie-h2" % doobieVersion,
      "com.h2database" % "h2" % h2DriverVersion
    )
  )

lazy val skunk = crossProject(JVMPlatform, JSPlatform, NativePlatform)
  .crossType(CrossType.Full)
  .in(file("modules/skunk"))
  .enablePlugins(AutomateHeaderPlugin)
  .disablePlugins(RevolverPlugin)
  .dependsOn(sqlpg % "test->test;compile->compile", circe)
  .settings(commonSettings)
  .settings(
    name := "grackle-skunk",
    // The JS and Native test runs don't get this from dbTestSettings, which is JVM-only.
    Test / parallelExecution := false,
    libraryDependencies ++= Seq(
      "org.tpolecat" %%% "skunk-core" % skunkVersion,
      "org.tpolecat" %%% "skunk-circe" % skunkVersion,
      "org.typelevel" %% "log4cats-core" % log4catsVersion
    )
  )
  .jvmSettings(dbTestSettings)
  .jvmSettings(
    Test / testOptions += Tests.Setup(_ => dockerUp("postgres")),
    libraryDependencies ++= Seq(
      "ch.qos.logback" % "logback-classic" % logbackVersion % "test"
    )
  )
  .jsSettings(
    scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.CommonJSModule))
  )
  .nativeSettings(nativeSettings)

lazy val generic = crossProject(JVMPlatform, JSPlatform, NativePlatform)
  .crossType(CrossType.Pure)
  .in(file("modules/generic"))
  .enablePlugins(AutomateHeaderPlugin)
  .disablePlugins(RevolverPlugin)
  .dependsOn(core)
  .settings(commonSettings)
  .settings(
    name := "grackle-generic",
    libraryDependencies += (scalaVersion.value match {
      case Scala3 => "org.typelevel" %%% "shapeless3-deriving" % shapeless3Version
      case Scala2 => "com.chuusai" %%% "shapeless" % shapeless2Version
    })
  )
  .nativeSettings(nativeSettings)

lazy val http4s = crossProject(JVMPlatform)
  .crossType(CrossType.Pure)
  .in(file("modules/http4s"))
  .enablePlugins(AutomateHeaderPlugin)
  .disablePlugins(RevolverPlugin)
  // TODO: cross-compile to JS and Native
  .dependsOn(core, circe % Test)
  .settings(commonSettings)
  .settings(
    name := "grackle-http4s",
    tlVersionIntroduced := Map("2.13" -> "0.32.0", "3" -> "0.32.0"),
    libraryDependencies ++= Seq(
      "io.circe" %%% "circe-parser" % circeVersion,
      "org.http4s" %%% "http4s-circe" % http4sVersion,
      "org.http4s" %%% "http4s-dsl" % http4sVersion,
      "org.http4s" %%% "http4s-server" % http4sVersion,
      "org.typelevel" %%% "otel4s-core-metrics" % otel4sVersion,
      "org.typelevel" %%% "otel4s-core-trace" % otel4sVersion,
      "org.typelevel" %%% "otel4s-semconv" % otel4sVersion,
      "org.typelevel" %%% "otel4s-semconv-experimental" % otel4sVersion,
      "org.typelevel" %%% "log4cats-core" % log4catsVersion,
      "ch.qos.logback" % "logback-classic" % logbackVersion % Test,
      "org.http4s" %%% "http4s-ember-server" % http4sVersion % Test,
      "org.http4s" %%% "http4s-jdk-http-client" % http4sJdkHttpClientVersion % Test,
      "org.typelevel" %%% "cats-effect-testkit" % catsEffectVersion % Test,
      "org.typelevel" %%% "log4cats-slf4j" % log4catsVersion % Test,
      "org.typelevel" %%% "log4cats-testing" % log4catsVersion % Test,
      "org.typelevel" %%% "otel4s-oteljava-testkit" % otel4sVersion % Test
    )
  )

lazy val demo = project
  .in(file("demo"))
  .enablePlugins(NoPublishPlugin, AutomateHeaderPlugin)
  .dependsOn(buildInfo.jvm, core.jvm, generic.jvm, doobiepg, http4s.jvm)
  .settings(commonSettings)
  .settings(
    name := "grackle-demo",
    coverageEnabled := false,
    libraryDependencies ++= Seq(
      "org.typelevel" %% "log4cats-slf4j" % log4catsVersion,
      "ch.qos.logback" % "logback-classic" % logbackVersion,
      "org.typelevel" %% "doobie-core" % doobieVersion,
      "org.typelevel" %% "doobie-postgres" % doobieVersion,
      // Pin transitive Postgres JDBC driver to >= 42.7.11 (CVE-2026-42198 / GHSA-98qh-xjc8-98pq)
      "org.postgresql" % "postgresql" % postgresVersion,
      "org.typelevel" %% "doobie-hikari" % doobieVersion,
      "org.http4s" %% "http4s-ember-server" % http4sVersion
    ),
    reStart := // Redefine reStart to depend on pgUp
      Def
        .inputTask(reStart.evaluated)
        .dependsOn(Compile / products)
        .dependsOn(ThisBuild / pgUp)
        .evaluated
  )

lazy val benchmarks = project
  .in(file("benchmarks"))
  .dependsOn(core.jvm)
  .enablePlugins(NoPublishPlugin, AutomateHeaderPlugin, JmhPlugin)
  .settings(commonSettings)
  .settings(
    coverageEnabled := false
  )

lazy val profile = project
  .in(file("profile"))
  .enablePlugins(NoPublishPlugin, AutomateHeaderPlugin)
  .dependsOn(core.jvm)
  .dependsOn(doobiepg)
  .settings(commonSettings)
  .settings(
    jfrRecordings := Seq(
      JfrRecording(
        fileName = file("profile.jfr").toPath.some,
        name = "profile".some,
        delay = 5.seconds.some,
        disk = true.some,
        dumpOnExit = true.some,
        duration = 30.seconds.some,
        pathToGcRoots = true.some
      )
    ),
    fork := true,
    coverageEnabled := false
  )

lazy val docs = project
  .in(file("modules/docs"))
  .enablePlugins(TypelevelSitePlugin, AutomateHeaderPlugin)
  .settings(commonSettings)
  .settings(
    mdocVariables ++= Map("headerVariant" -> "tutorial"),
    libraryDependencies ++= Seq(
      "org.typelevel" %% "cats-effect" % catsEffectVersion
    ),
    coverageEnabled := false
  )

// Run repoDocs / mdoc manually to generated README.md from docs/index.md and header.md
lazy val repoDocs = project
  .in(file("repo-docs"))
  .dependsOn(core.jvm, docs)
  .enablePlugins(MdocPlugin, NoPublishPlugin)
  .settings(
    mdocVariables :=
      Map(
        "VERSION" -> tlLatestVersion.value.getOrElse(version.value),
        "headerVariant" -> "repo"
      ),
    mdocIn := file("docs/index.md"),
    mdocOut := file("README.md"),
    coverageEnabled := false
  )

lazy val unidocs = project
  .in(file("unidocs"))
  .enablePlugins(TypelevelUnidocPlugin)
  .settings(
    name := "grackle-docs",
    coverageEnabled := false,
    ScalaUnidoc / unidoc / unidocProjectFilter := inProjects(
      document.jvm,
      core.jvm,
      circe.jvm,
      sqlcore.jvm,
      sqlpg.jvm,
      doobiecore,
      doobiepg,
      doobieoracle,
      doobiemssql,
      doobiemysql,
      doobiemariadb,
      doobiesqlite,
      doobieh2,
      skunk.jvm,
      generic.jvm,
      http4s.jvm
    )
  )
