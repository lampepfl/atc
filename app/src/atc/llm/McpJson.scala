package atc.llm

import atc.Main
import atc.llm.SdkJson.{field, strField}

/** Shared MCP JSON-RPC payload encoders used by both `ClaudeCli` and `AntigravityMcp`. */
private[llm] object McpJson:
  def initializeResult(msg: ujson.Value, defaultVersion: String, serverName: String): ujson.Obj =
    val version = msg.field("params").flatMap(_.strField("protocolVersion"))
    ujson.Obj(
      "protocolVersion" -> version.getOrElse(defaultVersion),
      "capabilities" -> ujson.Obj("tools" -> ujson.Obj()),
      "serverInfo" -> ujson.Obj("name" -> serverName, "version" -> Main.Version),
    )

  def toolsListResult(tools: List[ToolSpec]): ujson.Obj =
    val listed = tools.map: t =>
      ujson.Obj("name" -> t.name, "description" -> t.description, "inputSchema" -> t.parameters)
    ujson.Obj("tools" -> ujson.Arr.from(listed))

  def toolResult(result: ToolResult): ujson.Obj =
    val content =
      if result.images.isEmpty then ujson.Arr(ujson.Obj("type" -> "text", "text" -> result.output))
      else
        val blocks = List.newBuilder[ujson.Value]
        if result.output.nonEmpty then blocks += ujson.Obj("type" -> "text", "text" -> result.output)
        result.images.foreach: img =>
          blocks += ujson.Obj("type" -> "image", "data" -> img.data, "mimeType" -> img.mediaType)
        ujson.Arr.from(blocks.result())
    ujson.Obj(
      "content" -> content,
      "isError" -> result.isError,
    )

  def toolError(text: String): ujson.Obj = toolResult(ToolResult("", text, isError = true))
