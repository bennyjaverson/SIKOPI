package sikopi.ui

import org.scalajs.dom
import scala.scalajs.js
import sikopi.logic.Format
import sikopi.model.Grade

object Dom:

  def maybeEl(id: String): Option[dom.html.Element] =
    Option(dom.document.getElementById(id)).map(_.asInstanceOf[dom.html.Element])

  def el(id: String): dom.html.Element =
    maybeEl(id).getOrElse(
      throw new NoSuchElementException(s"Elemen DOM #$id tidak ditemukan")
    )

  /** Nilai dari <input> atau <select>. */
  def nilai(id: String): String =
    maybeEl(id)
      .map(_.asInstanceOf[js.Dynamic].value.asInstanceOf[String])
      .getOrElse("")

  def setNilai(id: String, v: String): Unit =
    maybeEl(id).foreach(_.asInstanceOf[js.Dynamic].value = v)

  def angka(id: String): Double =
    nilai(id).trim.replace(",", ".").toDoubleOption
      .filter(d => !d.isNaN && !d.isInfinite)
      .getOrElse(0.0)

  def semua(selector: String): List[dom.Element] =
    val nl = dom.document.querySelectorAll(selector)
    (0 until nl.length).map(i => nl(i)).toList

  def saatKlik(e: dom.Element)(aksi: dom.Event => Unit): Unit =
    e.addEventListener("click", (ev: dom.Event) => aksi(ev))

  def saatKlikDelegasi(containerId: String, selector: String)(aksi: dom.Element => Unit): Unit =
    el(containerId).addEventListener("click", (ev: dom.Event) => {
      ev.target match
        case target: dom.Element =>
          Option(target.closest(selector)).foreach(aksi)
        case _ => ()
    })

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

  def bersihkanError(id: String): Unit =
    if el(id).classList.contains("gagal") then pesan(id, "", true)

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

  /** Tabel teks biasa: semua sel di-escape otomatis. */
  def tabel(
    header: List[String],
    baris: List[List[String]],
    pesanKosong: String = "Belum ada data tercatat."
  ): String =
    tabelHtml(header, baris.map(_.map(escape)), pesanKosong)

  def badge(g: Grade): String =
    val kelas = g match
      case Grade.Ditolak             => "badge tolak"
      case Grade.Mutu1 | Grade.Mutu2 => "badge"
      case _                         => "badge menengah"
    s"""<span class="$kelas">${Format.labelGrade(g)}</span>"""

  def hariIni(): String =
    new js.Date().toISOString().take(10)

/** Pengelola modal konfirmasi (hapus / grading) dengan pemulihan fokus otomatis. */
class ModalKonfirmasi(
  dialogId: String,
  teksId: String,
  btnBatalId: String,
  btnKonfirmasiId: String
):
  private var aksiTertunda: Option[() => Unit] = None
  private var pemicu: Option[dom.html.Element] = None

  private def dialogEl(): js.Dynamic =
    dom.document.getElementById(dialogId).asInstanceOf[js.Dynamic]

  def buka(teks: String, elemenPemicu: dom.html.Element)(aksi: () => Unit): Unit =
    aksiTertunda = Some(aksi)
    pemicu = Some(elemenPemicu)
    Dom.el(teksId).textContent = teks
    dialogEl().showModal()

  def tutup(kembalikanFokus: Boolean = true): Unit =
    if !kembalikanFokus then pemicu = None
    val d = dialogEl()
    if d.open.asInstanceOf[Boolean] then d.close()
    aksiTertunda = None
    pemicu.foreach(_.focus())
    pemicu = None

  def pasang(): Unit =
    Dom.saatKlik(Dom.el(btnBatalId))(_ => tutup())
    Dom.saatKlik(Dom.el(btnKonfirmasiId))(_ => aksiTertunda.foreach(_()))
    Dom.el(dialogId).addEventListener("close", (_: dom.Event) => {
      aksiTertunda = None
      pemicu.foreach(_.focus())
      pemicu = None
    })

object DialogHapus extends ModalKonfirmasi(
  "dialog-hapus",
  "teks-dialog-hapus",
  "btn-batal-hapus",
  "btn-konfirmasi-hapus"
)

object DialogGrading extends ModalKonfirmasi(
  "dialog-grading",
  "teks-dialog-grading",
  "btn-batal-grading",
  "btn-konfirmasi-grading"
)
