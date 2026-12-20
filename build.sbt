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

def annotatedTextFormat(id: String) =
  Sources.project("SgtSwagrid/annotated-text-format", id)

def megalingual(id: String) = Sources.project("SgtSwagrid/megalingual", id)

def omnibrowser(id: String) = Sources.project("SgtSwagrid/omnibrowser", id)

// Laminar renders the popup, Megalingual names the languages and offers them,
// Iris asks a large language model for the translations, and Annotated Text
// Format finds the passages it quotes, puts translations and hints into the
// page, and shows their tooltips. Each is built from source, as is Omnibrowser,
// at the commit which `project/sources.properties` pins.
lazy val `codeswitch` = project
  .in(file("."))
  .enablePlugins(OmnibrowserPlugin, ScalaUnidocPlugin)
  .dependsOn(
    Sources.project("SgtSwagrid/iris", "irisProvidersJS"),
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
    ScalaUnidoc / unidoc / scalacOptions ++= Seq("-project", "Codeswitch"),
  )
