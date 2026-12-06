package sikopi.logic

import sikopi.model.*

object Grading:

  // Batas maksimum syarat umum SNI 01-2907-2008
  val batasKadarAir: Double     = 12.5
  val batasKadarKotoran: Double = 0.5

  // Pure function + nested if dan else-if untuk menentukan mutu biji kopi
  val tentukanGrade = (f: ParameterFisik) => {
    if f.kadarAir > batasKadarAir || f.kadarKotoran > batasKadarKotoran then {
      Grade.Ditolak
    } else {
      if f.nilaiCacat <= 11 then Grade.Mutu1
      else if f.nilaiCacat <= 25 then Grade.Mutu2
      else if f.nilaiCacat <= 44 then Grade.Mutu3
      else if f.nilaiCacat <= 60 then Grade.Mutu4a
      else if f.nilaiCacat <= 80 then Grade.Mutu4b
      else if f.nilaiCacat <= 150 then Grade.Mutu5
      else if f.nilaiCacat <= 225 then Grade.Mutu6
      else Grade.Ditolak
    }
  }

  // Currying: menerima aturan harga lalu mengembalikan fungsi Grade => Long
  def tentukanHarga(aturan: AturanHarga): Grade => Long = {
    (grade: Grade) => aturan.hargaPerGrade.getOrElse(grade, 0L)
  }

  def hitungTotalHarga(beratKg: Double, hargaPerKg: Long): Long = {
    math.round(beratKg * hargaPerKg)
  }

  // Function composition: gabungkan penentuan grade dengan penentuan harga
  def rekomendasiHarga(aturan: AturanHarga): ParameterFisik => Long = {
    tentukanGrade.andThen(tentukanHarga(aturan))
  }

  def prosesGrading(aturan: AturanHarga)(b: BatchKopi): HasilGrading = {
    val grade = tentukanGrade(b.fisik)
    val harga = tentukanHarga(aturan)(grade)
    val total = hitungTotalHarga(b.beratKg, harga)
    HasilGrading(b.idBatch, grade, harga, total)
  }
