// SBT plugins common to all of my Scala browser plugins.
// Automatically synchronised from 'https://github.com/SgtSwagrid/scala-browser-plugin-config/'.

// For naming each version after the git tag it is released under (v1.2.3 is 1.2.3).
// https://github.com/sbt/sbt-dynver
addSbtPlugin("com.github.sbt" % "sbt-dynver" % "5.2.0")

// For writing browser plugins with Omnibrowser, and building them for Chrome and Firefox.
// It brings Scala.js, which compiles them to JavaScript. It is built from source, at this
// commit of Omnibrowser. Each plugin depends on Omnibrowser's libraries by reference in its
// own build, `omnibrowser-core` included, where it names this same commit (see `Sources`).
// https://github.com/SgtSwagrid/omnibrowser
BareBuildSyntax.dependsOn {
  val commit = "8c22bc459ac95c942fdeb62e585ca8acab1d5d60"
  ProjectRef(
    uri(s"https://github.com/SgtSwagrid/omnibrowser.git#$commit"),
    "sbt-omnibrowser",
  )
}
