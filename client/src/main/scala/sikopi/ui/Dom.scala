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

  def pesan(id: String, teks: String, sukses: Boolean): Unit =
    val e = el(id)
    e.textContent = teks
    e.className = if sukses then "pesan sukses" else "pesan gagal"

  def escape(s: String): String =
    s.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;")
      .replace("\"", "&quot;").replace("'", "&#39;")

  /** Tabel dengan isi sel sudah berupa HTML (wajib di-escape oleh pemanggil). */
  def tabelHtml(header: List[String], baris: List[List[String]]): String =
    val th = header.map(h => s"<th>$h</th>").mkString
    val tbody =
      if baris.isEmpty then s"""<tr><td class="kosong" colspan="${header.size}">Belum ada data</td></tr>"""
      else baris.map(r => r.map(c => s"<td>$c</td>").mkString("<tr>", "", "</tr>")).mkString
    s"<thead><tr>$th</tr></thead><tbody>$tbody</tbody>"

  /** Tabel teks biasa: semua sel di-escape otomatis. */
  def tabel(header: List[String], baris: List[List[String]]): String =
    tabelHtml(header, baris.map(_.map(escape)))

  def badge(g: Grade): String =
    val kelas = if g == Grade.Ditolak then "badge tolak" else "badge"
    s"""<span class="$kelas">${Format.labelGrade(g)}</span>"""

  def hariIni(): String =
    new js.Date().toISOString().take(10)