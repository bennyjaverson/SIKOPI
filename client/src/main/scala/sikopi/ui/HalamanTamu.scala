package sikopi.ui

import sikopi.logic.*
import sikopi.model.*
import Dom.*

/** Halaman untuk peran Tamu (petani / pemasok): hanya informasi, tidak mengubah data gudang. */
object HalamanTamu:

  private val hargaPer: Grade => Long = Grading.tentukanHarga(AturanHarga.standar)

  private def keteranganGrade(g: Grade): String = g match
    case Grade.Mutu1   => "Mutu terbaik, harga tertinggi"
    case Grade.Mutu2   => "Sangat baik"
    case Grade.Mutu3   => "Baik"
    case Grade.Mutu4a  => "Cukup"
    case Grade.Mutu4b  => "Cukup"
    case Grade.Mutu5   => "Rendah"
    case Grade.Mutu6   => "Paling rendah yang masih dibeli"
    case Grade.Ditolak => "Tidak memenuhi syarat SNI, tidak dibeli"

  private def rentangCacat(g: Grade): String = g match
    case Grade.Mutu1   => "0 - 11"
    case Grade.Mutu2   => "11,25 - 25"
    case Grade.Mutu3   => "25,25 - 44"
    case Grade.Mutu4a  => "44,25 - 60"
    case Grade.Mutu4b  => "60,25 - 80"
    case Grade.Mutu5   => "80,25 - 150"
    case Grade.Mutu6   => "150,25 - 225"
    case Grade.Ditolak => "> 225 / syarat umum tidak terpenuhi"

  /** Satu tabel: kelas mutu, syarat nilai cacat, harga beli, dan keterangan. */
  private def tampilkanHarga(): Unit =
    el("tabel-harga-tamu").innerHTML = tabelHtml(
      List("Kelas Mutu", "Nilai Cacat (per 300 g)", "Harga Beli/kg", "Keterangan"),
      Grade.values.toList.map { g =>
        List(
          badge(g),
          s"""<span class="teks-mono">${escape(rentangCacat(g))}</span>""",
          s"""<span class="teks-mono">${escape(Format.rupiah(hargaPer(g)))}</span>""",
          escape(keteranganGrade(g))
        )
      }
    )

  /** Isi halaman bersifat statis (dari aturan di modul shared), cukup dirender sekali. */
  def pasang(): Unit =
    tampilkanHarga()
