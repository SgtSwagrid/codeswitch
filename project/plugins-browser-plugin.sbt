// SBT plugins common to all of my Scala browser plugins.
// Automatically synchronised from 'https://github.com/SgtSwagrid/scala-browser-plugin-config/'.

// For naming each version after the git tag it is released under (v1.2.3 is 1.2.3).
// https://github.com/sbt/sbt-dynver
addSbtPlugin("com.github.sbt" % "sbt-dynver" % "5.1.1")

// For writing browser plugins with Omnibrowser, and building them for Chrome and Firefox.
// It brings Scala.js, which compiles them to JavaScript. It is built from source, at the
// commit which `project/sources.properties` pins Omnibrowser to, and so are Omnibrowser's
// libraries, which each plugin depends on by reference in its own build, `omnibrowser-core`
// included (see `Sources`).
// https://github.com/SgtSwagrid/omnibrowser
BareBuildSyntax.dependsOn {
  val repository = "SgtSwagrid/omnibrowser"
  val pinned     = file("project/sources.properties")
  val pins       = new java.util.Properties
  if (pinned.exists) IO.load(pins, pinned)
  val pin = Option(pins.getProperty(repository))
    .map(_.trim)
    .getOrElse(sys.error(s"$pinned pins $repository to no commit."))
  val build =
    if (pin.startsWith("file:")) file(pin.stripPrefix("file:"))
      .getCanonicalFile
      .toURI
    else uri(s"https://github.com/$repository.git#$pin")
  ProjectRef(build, "sbt-omnibrowser")
}
