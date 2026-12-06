package sikopi.ui

import org.scalajs.dom
import scala.scalajs.js
import sikopi.logic.Format
import sikopi.model.Grade

object Dom:

  def el(id: String): dom.html.Element =
    dom.document.getElementById(id).asInstanceOf[dom.html.Element]

  /** Nilai dari <input> atau <select>. */
  def nilai(id: String): String =
    dom.document.getElementById(id).asInstanceOf[js.Dynamic].value.asInstanceOf[String]

  def setNilai(id: String, v: String): Unit =
    dom.document.getElementById(id).asInstanceOf[js.Dynamic].value = v

  def angka(id: String): Double =
    nilai(id).trim.replace(",", ".").toDoubleOption.getOrElse(0.0)

  def semua(selector: String): List[dom.Element] =
    val nl = dom.document.querySelectorAll(selector)
    (0 until nl.length).map(i => nl(i)).toList

  def saatKlik(e: dom.Element)(aksi: dom.Event => Unit): Unit =
    e.addEventListener("click", (ev: dom.Event) => aksi(ev))

  def saatSubmit(id: String)(aksi: () => Unit): Unit =
    el(id).addEventListener("submit", (ev: dom.Event) => {
      ev.preventDefault()
      aksi()
    })

  def pesan(
    id: String,
    teks: String,
    sukses: Boolean,
    aksiUlang: Option[() => Unit] = None
  ): Unit =
    val e = el(id)
    if teks.trim.isEmpty then
      e.innerHTML = ""
      e.className = "pesan kosong"
      e.setAttribute("role", "status")
    else
      val awalan = if sukses then "Berhasil: " else "Perhatian: "
      e.setAttribute("role", if sukses then "status" else "alert")
      e.className = if sukses then "pesan sukses" else "pesan gagal"
      val span = dom.document.createElement("span")
      span.textContent = awalan + teks
      e.innerHTML = ""
      e.appendChild(span)
      aksiUlang.foreach { ulang =>
        val btn = dom.document.createElement("button").asInstanceOf[dom.html.Button]
        btn.`type` = "button"
        btn.className = "tombol-sekunder"
        btn.textContent = "Muat Ulang"
        saatKlik(btn)(_ => ulang())
        e.appendChild(btn)
      }

  def aturTombolKirim(id: String, sedangProses: Boolean, labelNormal: String, labelProses: String): Unit =
    val btn = el(id).asInstanceOf[dom.html.Button]
    btn.disabled = sedangProses
    btn.textContent = if sedangProses then labelProses else labelNormal

  def escape(s: String): String =
    s.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;")
      .replace("\"", "&quot;").replace("'", "&#39;")

  /** Tabel dengan isi sel berupa HTML (wajib di-escape oleh pemanggil). */
  def tabelHtml(
    header: List[String],
    baris: List[List[String]],
    pesanKosong: String = "Belum ada data tercatat."
  ): String =
    val th = header.map(h => s"""<th scope="col">${escape(h)}</th>""").mkString
    val tbody =
      if baris.isEmpty then
        s"""<tr><td class="kosong" colspan="${header.size}">${escape(pesanKosong)}</td></tr>"""
      else
        baris.map(r => r.map(c => s"<td>$c</td>").mkString("<tr>", "", "</tr>")).mkString
    s"<thead><tr>$th</tr></thead><tbody>$tbody</tbody>"

  def tabelMemuat(header: List[String], keterangan: String): String =
    val th = header.map(h => s"""<th scope="col">${escape(h)}</th>""").mkString
    val isi = s"""<tr><td class="kosong" colspan="${header.size}">${escape(keterangan)}</td></tr>"""
    s"<thead><tr>$th</tr></thead><tbody>$isi</tbody>"

  /** Tabel teks biasa: semua sel di-escape otomatis. */
  def tabel(
    header: List[String],
    baris: List[List[String]],
    pesanKosong: String = "Belum ada data tercatat."
  ): String =
    tabelHtml(header, baris.map(_.map(escape)), pesanKosong)

  def badge(g: Grade): String =
    val kelas = g match
      case Grade.Ditolak              => "badge tolak"
      case Grade.Mutu1 | Grade.Mutu2  => "badge"
      case _                          => "badge menengah"
    s"""<span class="$kelas">${Format.labelGrade(g)}</span>"""

  def hariIni(): String =
    new js.Date().toISOString().take(10)
