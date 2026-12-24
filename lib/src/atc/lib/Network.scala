package atc.lib

import language.experimental.captureChecking
import caps.*

// @order 70
// @section Network
// @modes full

// @api HttpResponse
// @code case class HttpResponse(status: Int, body: String)
@assumeSafe
case class HttpResponse(status: Int, body: String)
@assumeSafe
object HttpResponse

@assumeSafe
trait NetworkApi:
  // @api requestNetwork
  // @short Ask the user for permission to reach `hosts` (`*` wildcard, e.g. `"*.github.com"`).
  // @code def requestNetwork[T](hosts: Iterable[String], reason: String = "")(op: Network^ ?=> T)(using UserIO^, Network^): T
  def requestNetwork[T](hosts: Iterable[String])(op: Network^ ?=> T)(using UserIO^, Network^): T
  def requestNetwork[T](hosts: Iterable[String], reason: String)(op: Network^ ?=> T)(using UserIO^, Network^): T

  // @api withNetwork
  // @short Allow commands in this block to use the network through the sandbox proxy.
  // @full The proxy checks each destination against host permissions. Use requestNetwork
  //   outside this block to request more hosts. Commands still need command permission.
  //   On Linux this requires `socat`; Windows MXC commands stay offline.
  // @show
  def withNetwork[T](op: Exec^ ?=> T)(using Exec^, Network^): T
  // @end

  // @api httpGet
  // @short HTTP GET (no redirects, max 8 MiB, throws on status >= 400).
  // @code def httpGet(url: String, headers: Map[String, String] = Map.empty)(using Network^): String
  def httpGet(url: String)(using Network^): String
  def httpGet(url: String, headers: Map[String, String])(using Network^): String

  // @api httpPost
  // @short HTTP POST (same contract as `httpGet`); `contentType` defaults to `"application/json"`.
  // @code def httpPost(url: String, body: String, contentType: String = "application/json", headers: Map[String, String] = Map.empty)(using Network^): String
  def httpPost(url: String, body: String)(using Network^): String
  def httpPost(url: String, body: String, contentType: String)(using Network^): String
  def httpPost(url: String, body: String, headers: Map[String, String])(using Network^): String
  def httpPost(url: String, body: String, contentType: String, headers: Map[String, String])(using Network^): String

  // @api httpRequest
  // @short HTTP request with any method, returning raw `HttpResponse` without throwing on status >= 400.
  // @full Any HTTP method; returns raw status and body without throwing on an HTTP error.
  // @code def httpRequest(method: String, url: String, body: String = "", headers: Map[String, String] = Map.empty)(using Network^): HttpResponse
  def httpRequest(method: String, url: String)(using Network^): HttpResponse
  def httpRequest(method: String, url: String, body: String)(using Network^): HttpResponse
  def httpRequest(method: String, url: String, headers: Map[String, String])(using Network^): HttpResponse
  def httpRequest(method: String, url: String, body: String, headers: Map[String, String])(using Network^): HttpResponse
