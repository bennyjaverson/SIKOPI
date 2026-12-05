package sikopi.ui

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js
import scala.util.{Failure, Success}
import sikopi.logic.*
import sikopi.model.*
import Dom.*

object HalamanStok:

  /** Dipakai juga oleh dashboard. Urutan mengikuti urutan Grade. */
  def tabelRekap(rekap: RekapStok): String =
    val baris = Grade.values.toList.flatMap { g =>
      rekap.perGrade.get(g).map { berat =>
        val persen = if rekap.total > 0 then berat / rekap.total * 100 else 0.0
        List(
          badge(g),
          Format.kg(berat),
          Format.persen(persen),
          s"""<div class="bar"><span style="width:${Format.angka(persen)}%"></span></div>"""
        )
      }
    }
    tabelHtml(List("Grade", "Total Berat", "Persentase", ""), baris)

  private def tampilkan(rekap: RekapStok): Unit =
    el("total-stok").textContent = Format.kg(rekap.total)
    el("tabel-rekap").innerHTML  = tabelRekap(rekap)
    el("tabel-stok").innerHTML = tabelHtml(
      List("ID Batch", "Grade", "Berat"),
      rekap.detail.map(s => List(escape(s.idBatch), badge(s.grade), Format.kg(s.beratKg)))
    )

  def muat(): Unit =
    val query = List("grade" -> nilai("f-grade"), "dari" -> nilai("f-dari"), "sampai" -> nilai("f-sampai"))
      .filter { case (_, v) => v.nonEmpty }
      .map { case (k, v) => s"$k=${js.URIUtils.encodeURIComponent(v)}" }
      .mkString("&")
    val url = if query.isEmpty then "/api/stok/rekap" else s"/api/stok/rekap?$query"

    Api.get[RekapStok](url).onComplete {
      case Success(rekap) =>
        tampilkan(rekap)
        pesan("pesan-stok", "", true)
      case Failure(e) =>
        pesan("pesan-stok", e.getMessage, false)
    }

  def pasang(): Unit =
    el("f-grade").innerHTML =
      ("""<option value="">Semua grade</option>""" ::
        Grade.values.toList.filter(_ != Grade.Ditolak).map(g =>
          s"""<option value="$g">${Format.labelGrade(g)}</option>""")).mkString
    saatSubmit("form-filter")(() => muat())