package sikopi.model

import upickle.default.ReadWriter

enum UkuranBiji derives ReadWriter:
  case Besar, Sedang, Kecil

enum Grade derives ReadWriter:
  case Mutu1, Mutu2, Mutu3, Mutu4a, Mutu4b, Mutu5, Mutu6, Ditolak

case class Petani(idPetani: String, nama: String) derives ReadWriter

case class ParameterFisik(
  kadarAir: Double,
  nilaiCacat: Double,
  kadarKotoran: Double,
  ukuran: UkuranBiji
) derives ReadWriter

case class BatchKopi(
  idBatch: String,
  idPetani: String,
  tanggal: String,
  beratKg: Double,
  fisik: ParameterFisik
) derives ReadWriter

case class HasilGrading(
  idBatch: String,
  grade: Grade,
  hargaPerKg: Long,
  totalHarga: Long
) derives ReadWriter

case class StokKopi(
  idBatch: String,
  grade: Grade,
  beratKg: Double
) derives ReadWriter

case class AturanHarga(hargaPerGrade: Map[Grade, Long]) derives ReadWriter

object AturanHarga:
  // Standar harga beli pengepul per kilogram tiap kelas mutu
  val standar: AturanHarga = AturanHarga(Map(
    Grade.Mutu1   -> 70000L,
    Grade.Mutu2   -> 66000L,
    Grade.Mutu3   -> 62000L,
    Grade.Mutu4a  -> 58000L,
    Grade.Mutu4b  -> 55000L,
    Grade.Mutu5   -> 50000L,
    Grade.Mutu6   -> 45000L,
    Grade.Ditolak -> 0L
  ))

// Seluruh data gudang yang disimpan ke file JSON
case class DataSikopi(
  petani: List[Petani] = Nil,
  batch: List[BatchKopi] = Nil,
  grading: List[HasilGrading] = Nil,
  stok: List[StokKopi] = Nil
) derives ReadWriter

// Bentuk data request dan response API
case class InputPetani(nama: String) derives ReadWriter

case class InputBatch(
  idPetani: String,
  tanggal: String,
  beratKg: Double,
  fisik: ParameterFisik
) derives ReadWriter

case class RekapStok(
  perGrade: Map[Grade, Double],
  total: Double,
  detail: List[StokKopi]
) derives ReadWriter

case class Ringkasan(
  jumlahPetani: Int,
  jumlahBatch: Int,
  belumDigrading: Int,
  totalStokKg: Double,
  totalPembelian: Long
) derives ReadWriter
