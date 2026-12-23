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

  // @api httpGet
  // @short HTTP GET (no redirects, max 8 MiB, throws on status >= 400); `secretHeaders` keeps response `Classified`.
  // @full GET an `http`/`https` URL without following redirects. Responses are limited
  //   to 8 MiB; status >= 400 throws (use `httpRequest` to inspect it). Supplying
  //   `secretHeaders` keeps the response `Classified`.
  // @code def httpGet(url: String, headers: Map[String, String] = Map.empty)(using Network^): String
  // @code def httpGet(url: String, headers: Map[String, String], secretHeaders: Map[String, Classified[String]])(using Network^): Classified[String]
  def httpGet(url: String)(using Network^): String
  def httpGet(url: String, headers: Map[String, String])(using Network^): String
  def httpGet(url: String, headers: Map[String, String],
              secretHeaders: Map[String, Classified[String]])(using Network^): Classified[String]

  // @api fetchImage
  // @short GET an image URL and prepare it as `/image` does (same contract as `httpGet`); `secretHeaders` keeps it `Classified`.
  // @full GET an `http`/`https` image URL (allowed hosts only, no redirects, max 8 MiB, status
  //   >= 400 throws) and prepare it as `readImage` does. Supplying `secretHeaders` keeps the
  //   image and any failure `Classified` (show it with `showClassifiedImages`).
  // @code def fetchImage(url: String, headers: Map[String, String] = Map.empty)(using Network^): Image
  // @code def fetchImage(url: String, headers: Map[String, String], secretHeaders: Map[String, Classified[String]])(using Network^): Classified[Image]
  def fetchImage(url: String)(using Network^): Image
  def fetchImage(url: String, headers: Map[String, String])(using Network^): Image
  def fetchImage(url: String, headers: Map[String, String],
                 secretHeaders: Map[String, Classified[String]])(using Network^): Classified[Image]

  // @api httpPost
  // @short HTTP POST (same contract as `httpGet`); `contentType` defaults to `"application/json"`.
  // @full HTTP POST, same contract as `httpGet`. `contentType` (default
  //   `application/json`) becomes the `Content-Type` header unless `headers` or
  //   `secretHeaders` already set it. Supplying `secretHeaders` keeps the response `Classified`.
  // @code def httpPost(url: String, body: String, contentType: String = "application/json", headers: Map[String, String] = Map.empty)(using Network^): String
  // @code def httpPost(url: String, body: String, contentType: String, headers: Map[String, String], secretHeaders: Map[String, Classified[String]])(using Network^): Classified[String]
  def httpPost(url: String, body: String)(using Network^): String
  def httpPost(url: String, body: String, contentType: String)(using Network^): String
  def httpPost(url: String, body: String, headers: Map[String, String])(using Network^): String
  def httpPost(url: String, body: String, contentType: String, headers: Map[String, String])(using Network^): String
  def httpPost(url: String, body: String, contentType: String,
               headers: Map[String, String],
               secretHeaders: Map[String, Classified[String]])(using Network^): Classified[String]

  // @api httpRequest
  // @short HTTP request with any method, returning raw `HttpResponse` without throwing on status >= 400.
  // @full Any HTTP method; returns raw status and body without throwing on an HTTP error.
  //   Supplying `secretHeaders` keeps the response `Classified`.
  // @code def httpRequest(method: String, url: String, body: String = "", headers: Map[String, String] = Map.empty)(using Network^): HttpResponse
  // @code def httpRequest(method: String, url: String, body: String, headers: Map[String, String], secretHeaders: Map[String, Classified[String]])(using Network^): Classified[HttpResponse]
  def httpRequest(method: String, url: String)(using Network^): HttpResponse
  def httpRequest(method: String, url: String, body: String)(using Network^): HttpResponse
  def httpRequest(method: String, url: String, headers: Map[String, String])(using Network^): HttpResponse
  def httpRequest(method: String, url: String, body: String, headers: Map[String, String])(using Network^): HttpResponse
  def httpRequest(method: String, url: String, body: String,
                  headers: Map[String, String],
                  secretHeaders: Map[String, Classified[String]])(using Network^): Classified[HttpResponse]

  // @api httpPostClassified
  // @short POST a `Classified` body; response stays `Classified` (does not throw on status >= 400).
  // @code def httpPostClassified(url: String, body: Classified[String], contentType: String = "application/json", headers: Map[String, String] = Map.empty)(using Network^): Classified[String]
  // @code def httpPostClassified(url: String, body: Classified[String], contentType: String, headers: Map[String, String], secretHeaders: Map[String, Classified[String]])(using Network^): Classified[String]
  def httpPostClassified(url: String, body: Classified[String])(using Network^): Classified[String]
  def httpPostClassified(url: String, body: Classified[String], contentType: String)(using Network^): Classified[String]
  def httpPostClassified(url: String, body: Classified[String],
                         headers: Map[String, String])(using Network^): Classified[String]
  def httpPostClassified(url: String, body: Classified[String], contentType: String,
                         headers: Map[String, String])(using Network^): Classified[String]
  def httpPostClassified(url: String, body: Classified[String], contentType: String,
                         headers: Map[String, String],
                         secretHeaders: Map[String, Classified[String]])(using Network^): Classified[String]
