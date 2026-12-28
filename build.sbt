import IdeSettings.packagePrefix
import com.alecdorrington.omnibrowser.plugin.OmnibrowserPlugin
import sbt._
import sbt.Keys._
import sbtunidoc.BaseUnidocPlugin.autoImport.*
import sbtunidoc.ScalaUnidocPlugin

ThisBuild / scalaVersion := "3.10.1"
ThisBuild / organization := "com.alecdorrington"

// Iris describes each answer's types to the model by their Scaladoc, which
// `-Xread-docs` has it read even of a type compiled before, as `Sense` may be.
scalacOptions ++= Seq(
  "-explain",
  "-explain-types",
  "-explain-cyclic",
  "-Xread-docs",

  // Enable new experimental features:
  "-language:experimental.subCases",
  "-language:experimental.multiSpreads",
  "-language:experimental.erasedDefinitions",

  // Enable preview features, such as relaxed lambda syntax:
  "-preview",
)

// My own libraries, each built from source at this commit of its repository
// (see `Sources`). Omnibrowser's is the one `project/plugins-browser-plugin.sbt`
// builds its sbt plugin at, and Megalingual's the one Omnibrowser builds.
// Iris is at 0.8.0 rather than its newest: 0.9.0 gives a value's streams
// another way and describes schemas by `@prompt`, which the translator is yet
// to follow.
val annotatedTextFormatCommit = "9f779af3abf8a259feceec2866e9f3169b21eda6"
val irisCommit                = "c2f5e274a1a914aea2281334efee54b6f6781b3f"
val megalingualCommit         = "113f321c855535b7c729d62081c2648e2267c31b"
val omnibrowserCommit         = "79c0de716f9f48d57058f146165cb59072e7487a"

def annotatedTextFormat(id: String) = Sources.project(
  "SgtSwagrid/annotated-text-format",
  annotatedTextFormatCommit,
  id,
)

def megalingual(id: String) = Sources.project(
  "SgtSwagrid/megalingual",
  megalingualCommit,
  id,
)

def omnibrowser(id: String) = Sources.project(
  "SgtSwagrid/omnibrowser",
  omnibrowserCommit,
  id,
)

// Laminar renders the popup, Megalingual names the languages and offers them,
// Iris asks a large language model for the translations, and Annotated Text
// Format finds the passages it quotes, puts translations and hints into the
// page, and shows their tooltips. Each is built from source, as is Omnibrowser,
// at the commit given above.
lazy val `codeswitch` = project
  .in(file("."))
  .enablePlugins(OmnibrowserPlugin, ScalaUnidocPlugin)
  .dependsOn(
    Sources.project(
      "SgtSwagrid/iris",
      irisCommit,
      "irisProvidersJS",
    ),
    annotatedTextFormat("annotated-text-format-llmJS"),
    annotatedTextFormat("annotated-text-format-domJS"),
    megalingual("megalingual-laminarJS"),
    megalingual("megalingual-webJS"),
    omnibrowser("omnibrowser-core"),
    omnibrowser("omnibrowser-laminar"),
    omnibrowser("omnibrowser-megalingual"),
    omnibrowser("omnibrowser-testkit") % Test,
  )
  .settings(
    packagePrefix := "com.alecdorrington.codeswitch",
    libraryDependencies +=
      "org.typelevel" %% "munit-cats-effect" % "2.2.1" % Test,
    // sbt already names the project to Scaladoc, after its artifact, so that
    // name is replaced: an option given twice is warned of.
    ScalaUnidoc / unidoc / scalacOptions ~= { options =>
      val (before, after) = options.span(_ != "-project")
      before ++ Seq("-project", "Codeswitch") ++ after.drop(2)
    },
  )
