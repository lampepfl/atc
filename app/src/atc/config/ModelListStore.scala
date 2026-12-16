package atc.config

import atc.TextFiles
import atc.concurrent.Locks.withLock
import atc.platform.OwnerOnlyFiles
import atc.platform.PlatformPath./

import upickle.default.*

import java.nio.file.{Files, Path}
import java.util.concurrent.locks.ReentrantLock
import scala.util.control.NonFatal

/** The model lists providers returned, kept in one JSON file (`~/.atc/model-lists.json`)
  * so that a session can name and describe listed models before fetching them
  * again. A list is used again only for a provider of the same name, api and url;
  * the current defaults (`webSearch`) apply to it, not the ones it was saved with.
  * A file that cannot be read or written is only a missing list. */
final class ModelListStore(path: Path):
  import ModelListStore.*

  private def all(): Map[String, Saved] =
    try read[Map[String, Saved]](Files.readString(path).nn)
    catch case NonFatal(_) => Map.empty

  def load(provider: ModelSpec): Option[List[ModelSpec]] = load(List(provider)).get(provider.provider)

  /** The stored lists of `providers` by provider name, from one reading of the file. */
  def load(providers: List[ModelSpec]): Map[String, List[ModelSpec]] =
    val saved = all()
    val found =
      for
        p <- providers
        list <- saved.get(p.provider)
        if sameApi(list.api, p.api) && list.url == p.baseUrl
      yield p.provider -> list.models.map(m => p.listed(m.id, m.settings.copy(webSearch = p.settings.webSearch)))
    found.toMap

  private def sameApi(savedApi: String, currentApi: String): Boolean =
    ProviderConfig.canonicalApi(savedApi).getOrElse(savedApi) ==
      ProviderConfig.canonicalApi(currentApi).getOrElse(currentApi)

  def save(provider: ModelSpec, models: List[ModelSpec]): Unit = saveLock.withLock:
    try
      val saved =
        Saved(provider.api, provider.baseUrl, models.map(m => Model(m.modelId, m.settings.copy(webSearch = None))))
      val text = write(all().updated(provider.provider, saved))
      OwnerOnlyFiles.replace(path, TextFiles.strictUtf8(text), keepPermissions = false)
    catch case NonFatal(_) => ()

object ModelListStore:
  private val saveLock = ReentrantLock()
  private final case class Model(id: String, settings: ModelConfig) derives ReadWriter
  private final case class Saved(api: String, url: Option[String], models: List[Model]) derives ReadWriter

  /** `model-lists.json` in `atcDir`. */
  def in(atcDir: Path): ModelListStore = ModelListStore(atcDir / "model-lists.json")

  /** `~/.atc/model-lists.json`. */
  def global: ModelListStore = in(Config.globalDir)
