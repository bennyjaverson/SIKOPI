package sikopi.logic

import sikopi.model.*

object Grading:

  val batasKadarAir: Double     = 12.5  // SNI 01-2907-2008, syarat mutu umum
  val batasKadarKotoran: Double = 0.5

  /** Pure function + lambda: parameter fisik → kelas mutu (SNI 01-2907-2008). */
  val tentukanGrade: ParameterFisik => Grade = f =>
    if f.kadarAir > batasKadarAir || f.kadarKotoran > batasKadarKotoran then Grade.Ditolak
    else
      f.nilaiCacat match
        case n if n <= 11  => Grade.Mutu1
        case n if n <= 25  => Grade.Mutu2
        case n if n <= 44  => Grade.Mutu3
        case n if n <= 60  => Grade.Mutu4a
        case n if n <= 80  => Grade.Mutu4b
        case n if n <= 150 => Grade.Mutu5
        case n if n <= 225 => Grade.Mutu6
        case _             => Grade.Ditolak

  /** Curried: aturan diberikan dulu, hasilnya fungsi Grade => harga per kg. */
  def tentukanHarga(aturan: AturanHarga): Grade => Long =
    grade => aturan.hargaPerGrade.getOrElse(grade, 0L)

  def hitungTotalHarga(beratKg: Double, hargaPerKg: Long): Long =
    math.round(beratKg * hargaPerKg)

  /** FUNCTION COMPOSITION: tentukanGrade andThen tentukanHarga. */
  def rekomendasiHarga(aturan: AturanHarga): ParameterFisik => Long =
    tentukanGrade andThen tentukanHarga(aturan)

  def prosesGrading(aturan: AturanHarga)(b: BatchKopi): HasilGrading =
    val grade = tentukanGrade(b.fisik)
    val harga = tentukanHarga(aturan)(grade)
    HasilGrading(b.idBatch, grade, harga, hitungTotalHarga(b.beratKg, harga))