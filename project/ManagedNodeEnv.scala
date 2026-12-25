import com.alecdorrington.omnibrowser.plugin.OmnibrowserPlugin
import com.alecdorrington.omnibrowser.plugin.OmnibrowserPlugin.autoImport.omnibrowserNode
import org.scalajs.jsenv.nodejs.NodeJSEnv
import org.scalajs.sbtplugin.ScalaJSPlugin
import org.scalajs.sbtplugin.ScalaJSPlugin.autoImport.*
import sbt.*

/**
  * Runs whatever a Scala.js project compiles to JavaScript, as `test` and `run`
  * do, with the Node.js that [[ManagedNode]] downloads, rather than with one on
  * the `PATH`, so that nobody need install one.
  */
object ManagedNodeEnv extends AutoPlugin:

  override def requires = ScalaJSPlugin

  override def trigger = allRequirements

  override lazy val projectSettings = Seq(jsEnv := Def.uncached {
    val node = ManagedNode.nodeExecutable.value.getAbsolutePath
    NodeJSEnv(NodeJSEnv.Config().withExecutable(node))
  })

/**
  * Builds and tests a browser plugin with that Node.js too. Omnibrowser lays
  * out a plugin, minifies a release and runs the tests with whichever Node.js
  * its `omnibrowserNode` gives, and with the npx beside it, so nobody need
  * install one for those either.
  */
object ManagedNodeOmnibrowser extends AutoPlugin:

  override def requires = OmnibrowserPlugin && ManagedNodeEnv

  override def trigger = allRequirements

  override lazy val projectSettings =
    Seq(omnibrowserNode := Def.uncached(Some(ManagedNode.nodeExecutable.value)))
