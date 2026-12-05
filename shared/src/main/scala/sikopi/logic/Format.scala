package sikopi.logic

import sikopi.model.Grade

object Format:

  /** Rekursi: 1250000 → "Rp 1.250.000" */
  def rupiah(n: Long): String =
    def kelompok(s: String): String =
      if s.length <= 3 then s
      else kelompok(s.dropRight(3)) + "." + s.takeRight(3)
    if n < 0 then "-Rp " + kelompok((-n).toString) else "Rp " + kelompok(n.toString)

  /** 12.0 → "12", 12.345 → "12.35" */
  def angka(d: Double): String =
    val r = math.round(d * 100) / 100.0
    if r == r.floor then r.toLong.toString else r.toString

  def kg(d: Double): String     = s"${angka(d)} kg"
  def persen(d: Double): String = s"${angka(d)}%"

  def labelGrade(g: Grade): String = g match
    case Grade.Ditolak => "Ditolak"
    case lain          => lain.toString.replace("Mutu", "Mutu ")