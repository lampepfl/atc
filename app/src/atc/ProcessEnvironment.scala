package atc

import atc.config.KeyBindings
import atc.platform.Platform

import scala.jdk.CollectionConverters.*

/** The process environment boundary. `get` delegates to the JVM on every call,
  * so Windows' case-insensitive variable names keep working instead of being
  * lost in a copied Scala map. */
private[atc] object ProcessEnvironment:
  def get(name: String): Option[String] = Option(System.getenv(name))
  def contains(name: String): Boolean = System.getenv(name) != null
  def entries: collection.Map[String, String] = System.getenv().nn.asScala

  /** Remove inherited launcher arguments and credentials before adding the child's own values.
    * ProcessBuilder retains the original spelling of Windows environment names. */
  def configureChild(
    env: java.util.Map[String, String],
    hidden: Set[String],
    overrides: Map[String, String],
    windows: Boolean = Platform.isWindows,
  ): Unit =
    val remove = hidden ++ KeyBindings.KnownSecretVariables ++ overrides.keySet
    env.keySet().nn.removeIf: name =>
      LauncherEnvironment.isInternal(name) ||
        (if windows then remove.exists(_.equalsIgnoreCase(name)) else remove.contains(name))
    env.putAll(overrides.asJava)
