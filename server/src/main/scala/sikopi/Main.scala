package sikopi

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}
import sikopi.storage.JsonStore

object Main extends cask.MainRoutes:
  private val staticDir: String =
    if Files.isDirectory(Paths.get("static")) then "static" else "server/static"

  @cask.get("/")
  def index(): cask.Response[String] =
    val html = Files.readString(Paths.get(staticDir, "index.html"), StandardCharsets.UTF_8)
    cask.Response(html, headers = Seq("Content-Type" -> "text/html; charset=utf-8"))

  @cask.staticFiles("/static")
  def staticFileRoutes(): String = staticDir

  JsonStore.pastikanAda()
  initialize()
