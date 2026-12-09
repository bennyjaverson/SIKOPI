package sikopi.logic

import sikopi.model.*

object Grading:

  // Batas maksimum syarat umum SNI 01-2907-2008
  val batasKadarAir: Double     = 12.5
  val batasKadarKotoran: Double = 0.5
  val batasNilaiCacat: Double   = 225.0

  //pure-function
  val tentukanGrade = (f: ParameterFisik) => {
    if f.kadarAir > batasKadarAir || f.kadarKotoran > batasKadarKotoran then Grade.Ditolak
    else if f.nilaiCacat <= 11 then Grade.Mutu1
    else if f.nilaiCacat <= 25 then Grade.Mutu2
    else if f.nilaiCacat <= 44 then Grade.Mutu3
    else if f.nilaiCacat <= 60 then Grade.Mutu4a
    else if f.nilaiCacat <= 80 then Grade.Mutu4b
    else if f.nilaiCacat <= 150 then Grade.Mutu5
    else if f.nilaiCacat <= batasNilaiCacat then Grade.Mutu6
    else Grade.Ditolak
  }

  //currying
  def tentukanHarga(aturan: AturanHarga): Grade => Long = {
    (grade: Grade) => aturan.hargaPerGrade.getOrElse(grade, 0L)
  }

  //pure-function
  def hitungTotalHarga(beratKg: Double, hargaPerKg: Long): Long = {
    math.round(beratKg * hargaPerKg)
  }

  //composition
  def rekomendasiHarga(aturan: AturanHarga): ParameterFisik => Long = {
    tentukanGrade.andThen(tentukanHarga(aturan))
  }

  //currying
  def prosesGrading(aturan: AturanHarga)(b: BatchKopi): HasilGrading = {
    val grade = tentukanGrade(b.fisik)
    val harga = tentukanHarga(aturan)(grade)
    val total = hitungTotalHarga(b.beratKg, harga)
    HasilGrading(b.idBatch, grade, harga, total)
  }

  //pure-function
  def jalankanGrading(
    aturan: AturanHarga,
    d: DataSikopi,
    idBatch: String
  ): Either[String, (DataSikopi, HasilGrading)] = {
    if d.grading.exists(_.idBatch == idBatch) then
      Left(s"Batch $idBatch sudah digrading")
    else
      d.batch.find(_.idBatch == idBatch) match
        case None => Left(s"Batch $idBatch tidak ditemukan")
        case Some(batch) =>
          val hasilGrading = prosesGrading(aturan)(batch)
          val tambahanStok = Stok.catatStokMasuk(batch, hasilGrading).toList
          val dataBaru = d.copy(
            grading = d.grading :+ hasilGrading,
            stok    = d.stok ++ tambahanStok
          )
          Right((dataBaru, hasilGrading))
  }
