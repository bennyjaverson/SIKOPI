package sikopi.logic

import sikopi.model.Grade

object Format:

  private def pisahRibuan(teks: String): String = {
    if teks.length <= 3 then teks
    else pisahRibuan(teks.dropRight(3)) + "." + teks.takeRight(3)
  }

  // Rekursi string: 1250000 menjadi "Rp 1.250.000"
  def rupiah(n: Long): String = {
    if n < 0 then "-Rp " + pisahRibuan((-n).toString)
    else "Rp " + pisahRibuan(n.toString)
  }

  // Membulatkan 2 angka di belakang koma
  def angka(d: Double): String = {
    val hasilBulat = math.round(d * 100) / 100.0
    if hasilBulat == hasilBulat.floor then hasilBulat.toLong.toString
    else hasilBulat.toString
  }

  def kg(d: Double): String = {
    s"${angka(d)} kg"
  }

  def persen(d: Double): String = {
    s"${angka(d)}%"
  }

  def labelGrade(g: Grade): String = {
    if g == Grade.Ditolak then "Ditolak"
    else g.toString.replace("Mutu", "Mutu ")
  }
