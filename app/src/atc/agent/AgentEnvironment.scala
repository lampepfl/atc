package atc.agent

import atc.platform.{Platform, PlatformPath}

import java.nio.file.Path

/** Platform data exposed to the model. Keeping it as plain data means prompt
  * construction has no dependency on the host implementation or ambient
  * system properties. */
final case class AgentEnvironment(
  workingDirectory: String,
  operatingSystem: String,
  /** Whether an interactive user can respond to `ask` and permission prompts (`false` in `-p` mode). */
  userPresent: Boolean = true,
  /** Whether commands run in an OS sandbox (config `commandSandbox`). */
  commandsConfined: Boolean = false,
)

object AgentEnvironment:
  /** Capture the process environment once when an agent is constructed. */
  def current(cwd: Path, userPresent: Boolean = true, commandsConfined: Boolean = false): AgentEnvironment =
    AgentEnvironment(
      workingDirectory = PlatformPath.portable(cwd),
      operatingSystem = Platform.description,
      userPresent = userPresent,
      commandsConfined = commandsConfined,
    )
