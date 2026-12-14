package sikopi.ui

import org.scalajs.dom
import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.concurrent.JSExecutionContext
import scala.util.Try
import upickle.default.*

/** Komunikasi client ↔ server (REST API Cask). */
object Api:

  given ExecutionContext = JSExecutionContext.queue

  /** Dipanggil saat server membalas 401 (sesi habis / belum login). Diisi oleh Sesi. */
  var saatTidakTerautentikasi: () => Unit = () => ()

  // ---------- request ----------

  def get[A: Reader](url: String): Future[A] =
    dom.fetch(url).toFuture.flatMap(bacaRespons[A])

  def post[B: Writer, A: Reader](url: String, data: B): Future[A] =
    dom.fetch(url, buatRequest(dom.HttpMethod.POST, Some(write(data)))).toFuture.flatMap(bacaRespons[A])

  def put[B: Writer, A: Reader](url: String, data: B): Future[A] =
    dom.fetch(url, buatRequest(dom.HttpMethod.PUT, Some(write(data)))).toFuture.flatMap(bacaRespons[A])

  def delete[A: Reader](url: String): Future[A] =
    dom.fetch(url, buatRequest(dom.HttpMethod.DELETE, None)).toFuture.flatMap(bacaRespons[A])

  def postKosong[A: Reader](url: String): Future[A] =
    post[Map[String, String], A](url, Map.empty)

  // ---------- helper ----------

  private def buatRequest(metode: dom.HttpMethod, isiJson: Option[String]): dom.RequestInit =
    val header = new dom.Headers()
    if isiJson.isDefined then header.append("Content-Type", "application/json")

    new dom.RequestInit {
      method  = metode
      headers = header
      body    = isiJson.getOrElse(scala.scalajs.js.undefined)
    }

  private def bacaRespons[A: Reader](resp: dom.Response): Future[A] =
    resp.text().toFuture.flatMap { teks =>
      if resp.ok then Future.fromTry(Try(read[A](teks)))
      else
        if resp.status == 401 then saatTidakTerautentikasi()
        Future.failed(new Exception(pesanError(teks, resp.status)))
    }

  private def pesanError(teks: String, status: Int): String =
    Try(read[Map[String, String]](teks)).toOption
      .flatMap(_.get("error"))
      .getOrElse(s"Permintaan gagal (status $status)")