package sikopi.ui

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js
import scala.util.{Failure, Success}
import sikopi.logic.*
import sikopi.model.*
import Dom.*

object HalamanStok:

  private val headerRekap  = List("Grade", "Total Berat", "Persentase", "Proporsi")
  private val headerDetail = List("ID Batch", "Grade", "Berat Tersimpan")

  /** Dipakai juga oleh dashboard. Urutan mengikuti urutan Grade. */
  def tabelRekap(
    rekap: RekapStok,
    pesanKosong: String = "Tidak ada stok yang sesuai untuk ditampilkan."
  ): String =
    val baris = Grade.values.toList.flatMap { g =>
      rekap.perGrade.get(g).map { berat =>
        val persen = if rekap.total > 0 then berat / rekap.total * 100 else 0.0
        List(
          badge(g),
          s"""<span class="teks-mono">${escape(Format.kg(berat))}</span>""",
          s"""<span class="teks-mono">${escape(Format.persen(persen))}</span>""",
          s"""<div class="bar" role="img" aria-label="Proporsi ${escape(Format.labelGrade(g))} sebesar ${escape(Format.persen(persen))}"><span style="width:${Format.angka(persen)}%"></span></div>"""
        )
      }
    }
    tabelHtml(headerRekap, baris, pesanKosong)

  private def sedangDifilter(): Boolean =
    List("f-grade", "f-dari", "f-sampai").exists(id => nilai(id).trim.nonEmpty)

  private def tampilkan(rekap: RekapStok): Unit =
    val kosongMsg =
      if sedangDifilter() then
        "Tidak ada stok kopi yang cocok dengan filter mutu atau rentang tanggal ini. Klik Reset Filter untuk menampilkan seluruh stok."
      else
        "Gudang belum memiliki stok masuk. Proses grading batch kopi terlebih dahulu di menu Grading & Harga."

    el("total-stok").textContent = Format.kg(rekap.total)
    el("tabel-rekap").innerHTML  = tabelRekap(rekap, kosongMsg)
    el("tabel-stok").innerHTML = tabelHtml(
      headerDetail,
      rekap.detail.map { s =>
        List(
          s"""<span class="teks-mono">${escape(s.idBatch)}</span>""",
          badge(s.grade),
          s"""<span class="teks-mono">${escape(Format.kg(s.beratKg))}</span>"""
        )
      },
      kosongMsg
    )

  def muat(): Unit =
    el("tabel-rekap").innerHTML = tabelMemuat(headerRekap, "Memuat rekapitulasi stok...")
    el("tabel-stok").innerHTML  = tabelMemuat(headerDetail, "Memuat rincian stok per batch...")

    //chaining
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
        el("total-stok").textContent = "-"
        el("tabel-rekap").innerHTML = tabel(
          headerRekap,
          Nil,
          "Rekapitulasi stok gagal dimuat dari server. Klik Muat Ulang untuk mencoba lagi."
        )
        el("tabel-stok").innerHTML = tabel(
          headerDetail,
          Nil,
          "Rincian stok per batch gagal dimuat dari server. Klik Muat Ulang untuk mencoba lagi."
        )
        pesan("pesan-stok", s"Gagal memuat data stok (${e.getMessage}).", false, Some(() => muat()))
    }

  private def resetFilter(): Unit =
    setNilai("f-grade", "")
    setNilai("f-dari", "")
    setNilai("f-sampai", "")
    muat()

  def pasang(): Unit =
    el("f-grade").innerHTML =
      ("""<option value="">Semua kelas mutu</option>""" ::
        Grade.values.toList.filter(_ != Grade.Ditolak).map(g =>
          s"""<option value="$g">${Format.labelGrade(g)}</option>""")).mkString
    saatSubmit("form-filter")(() => muat())
    saatKlik(el("btn-reset-filter"))(_ => resetFilter())
