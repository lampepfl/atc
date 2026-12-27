package atc.protocol

import Wire.ReadWriter

// Data records embedded in protocol messages. Their field names define the wire format,
// mirrored by `vscode/src/protocol.ts`.

final case class Usage(input: Long, output: Long, cacheRead: Long) derives ReadWriter:
  def +(that: Usage): Usage = Usage(input + that.input, output + that.output, cacheRead + that.cacheRead)

object Usage:
  val Zero: Usage = Usage(0, 0, 0)
  def apply(): Usage = Zero

  /** Tokens used for a single purpose (agent turns, compaction, or input prediction). */
  final case class ByPurpose(purpose: String, input: Long, output: Long, cacheRead: Long) derives ReadWriter:
    def usage: Usage = Usage(input, output, cacheRead)

  final case class Session(
    input: Long,
    output: Long,
    cacheRead: Long,
    toolCalls: Int,
    byPurpose: List[ByPurpose],
  ) derives ReadWriter

final case class ContextInfo(
  tokens: Long,
  window: Option[Int] = None,
  fixedTokens: Option[Long] = None,
  historyTokens: Option[Long] = None,
  outputReserve: Option[Long] = None,
  calibration: Option[Double] = None,
) derives ReadWriter

final case class TodoItem(text: String, status: String) derives ReadWriter
object TodoItem:
  val Pending = "Pending"
  val InProgress = "InProgress"
  val Done = "Done"

final case class TaskInfo(
  goal: String,
  constraints: List[String],
  completed: List[String],
  remaining: List[String],
) derives ReadWriter

final case class ModelSpecInfo(
  ref: String,
  label: String,
  provider: String,
  alias: String,
  modelId: String,
  displayName: Option[String] = None,
  reasoning: Option[String] = None,
  efforts: Option[List[String]] = None,
  contextWindow: Option[String] = None,
  webSearch: Option[Boolean] = None,
  unavailableReason: Option[String] = None,
) derives ReadWriter

final case class ConfiguredModelInfo(
  alias: String,
  modelId: String,
  enabled: Boolean,
  displayName: Option[String] = None,
  reasoning: Option[String] = None,
  efforts: Option[List[String]] = None,
  contextWindow: Option[String] = None,
  webSearch: Option[Boolean] = None,
  unavailableReason: Option[String] = None,
) derives ReadWriter

final case class ProviderPresetInfo(
  name: String,
  label: String,
  api: String,
  canonicalApi: String,
  keyBound: Boolean,
  configured: Boolean,
  isChatGPT: Boolean,
  requiresKey: Boolean,
  url: Option[String] = None,
  keyVariable: Option[String] = None,
  keyUrl: Option[String] = None,
  chatGPTEmail: Option[String] = None,
) derives ReadWriter

final case class ProviderInfo(
  name: String,
  api: String,
  canonicalApi: String,
  enabled: Boolean,
  canRefresh: Boolean,
  keyBound: Boolean,
  requiresKey: Boolean,
  isChatGPT: Boolean,
  inUse: Boolean,
  offeredSummary: String,
  hasExplicitModels: Boolean,
  models: List[ConfiguredModelInfo],
  url: Option[String] = None,
  keyVariable: Option[String] = None,
  keyUrl: Option[String] = None,
  chatGPTEmail: Option[String] = None,
  unavailableReason: Option[String] = None,
  /** The config files naming the provider, all of which `remove_provider` changes. */
  configFiles: List[String] = Nil,
) derives ReadWriter

final case class ProviderChoiceInfo(
  id: String,
  alias: String,
  modelId: String,
  enabled: Boolean,
  configured: Boolean,
  inUse: Boolean,
  displayName: Option[String] = None,
  reasoning: Option[String] = None,
  efforts: Option[List[String]] = None,
  contextWindow: Option[String] = None,
  webSearch: Option[Boolean] = None,
  unavailableReason: Option[String] = None,
) derives ReadWriter

final case class ActiveModelInfo(
  ref: String,
  label: String,
  description: String,
  modelId: String,
  webSearch: Boolean,
  effort: String,
  efforts: List[String],
  displayName: Option[String] = None,
  unavailableReason: Option[String] = None,
) derives ReadWriter

final case class ClassifiedModelInfo(ref: String, label: String, description: String) derives ReadWriter

final case class GrantInfo(
  index: Int,
  description: String,
  kind: String,
  target: String,
  access: Option[String] = None,
) derives ReadWriter

final case class FileRuleInfo(
  pattern: String,
  classified: Boolean,
  locked: Boolean,
  access: Option[String] = None,
  projectScoped: Option[String] = None,
) derives ReadWriter

final case class MemoryRuleInfo(
  pattern: String,
  classified: Boolean,
  locked: Boolean,
  access: Option[String] = None,
  projectScoped: Option[Boolean] = None,
) derives ReadWriter

final case class PolicyInfo(
  fileRules: List[FileRuleInfo],
  classifiedPatterns: List[String],
  memoryRules: List[MemoryRuleInfo],
  classifiedMemoryPatterns: List[String],
  commands: List[String],
  denyCommands: List[String],
  hosts: List[String],
  denyHosts: List[String],
  denyEnvironment: List[String],
  openScopes: Int,
  environment: Option[String] = None,
) derives ReadWriter

final case class SettingSpec(key: String, help: String, kind: String, choices: Option[List[String]] = None)
    derives ReadWriter

final case class ImageLimits(maxImagesPerMessage: Int, maxRawBytesPerImage: Int, maxTotalRawBytes: Int)
    derives ReadWriter

final case class SkillInfo(
  name: String,
  slashName: String,
  usage: String,
  description: String,
  source: String,
  enabled: Boolean,
  disableModelInvocation: Boolean,
  shadowed: Boolean,
  location: String,
  resourceCount: Int,
) derives ReadWriter

final case class CommandInfo(usage: String, help: String, name: String, aliases: List[String], isSkill: Boolean)
    derives ReadWriter

final case class ProcessInfo(id: String, command: String) derives ReadWriter
final case class ProcessesInfo(count: Int, ids: List[String], items: List[ProcessInfo], summary: String)
    derives ReadWriter

final case class MonitorItem(id: String, name: String, runs: Long, lastError: Option[String] = None) derives ReadWriter
final case class MonitorsInfo(
  count: Int,
  ids: List[String],
  items: List[MonitorItem],
  summary: String,
  held: Boolean,
  pendingMessages: Int,
) derives ReadWriter

final case class ModelRefreshInfo(running: Boolean, message: String, warning: Boolean) derives ReadWriter

final case class SandboxInfo(
  safeMode: Boolean,
  respectGitignore: Boolean,
  maxToolCalls: Int,
  executionTimeoutMs: Option[Long],
) derives ReadWriter

/** An image attached to a message, encoded as a `data:` URI. */
final case class ImageInfo(
  label: String,
  mediaType: String,
  width: Int,
  height: Int,
  byteSize: Int,
  dataUri: String,
) derives ReadWriter:
  /** The Base64 payload of [[dataUri]]. */
  def data: String = dataUri.substring(dataUri.indexOf(',') + 1)
  def attachment: ImageAttachment = ImageAttachment(mediaType, data, Some(label))

final case class ImageAttachment(mediaType: String, data: String, label: Option[String] = None) derives ReadWriter

/** Named text payload passed alongside a tool call's code. */
final case class ToolText(name: String, chars: Int, content: Option[String] = None) derives ReadWriter

final case class FileRequestInfo(path: String, access: String, current: String, alsoChanges: List[String])
    derives ReadWriter
final case class MemoryRequestInfo(namespace: String, access: String, current: String, alsoChanges: List[String])
    derives ReadWriter

/** One line of a skill diff; `kind` is `hunk`, `context`, `added`, or `removed`. */
final case class SkillLine(kind: String, text: String) derives ReadWriter
/** One file of a proposed skill; `action` is `create`, `update`, `delete`, or `unchanged`. */
final case class SkillFile(
  relativePath: String,
  action: String,
  addedLines: Int,
  removedLines: Int,
  lines: List[SkillLine],
) derives ReadWriter

/** Span inside a trust-request diff row; `kind` is `plain`, `added`, or `removed`. */
final case class DiffSpan(kind: String, text: String) derives ReadWriter

final case class SavedSession(
  path: String,
  rawPath: String,
  savedAt: String,
  age: String,
  model: String,
  messages: Int,
  preview: String,
  isCurrentDirectory: Boolean,
  cwd: Option[String] = None,
) derives ReadWriter

final case class RestoredCall(id: String, name: String, code: String, texts: List[ToolText]) derives ReadWriter
final case class RestoredResult(callId: String, output: String, isError: Boolean) derives ReadWriter

/** A message in a resumed conversation; `role` (`user`, `continuation`, `monitor`,
  * `assistant`, or `tools`) determines which of the other fields are populated. */
final case class RestoredMessage(
  role: String,
  text: Option[String] = None,
  imageLabels: Option[List[String]] = None,
  imageCount: Option[Int] = None,
  calls: Option[List[RestoredCall]] = None,
  results: Option[List[RestoredResult]] = None,
) derives ReadWriter
