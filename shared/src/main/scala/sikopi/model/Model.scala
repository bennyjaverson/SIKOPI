package sikopi.model

import upickle.default.ReadWriter

//immutability
enum UkuranBiji derives ReadWriter:
  case Besar, Sedang, Kecil

//immutability
enum Grade derives ReadWriter:
  case Mutu1, Mutu2, Mutu3, Mutu4a, Mutu4b, Mutu5, Mutu6, Ditolak

//immutability
// aktif = false berarti petani sudah dihapus (soft delete): datanya tetap disimpan
// agar riwayat batch miliknya masih bisa ditelusuri.
case class Petani(idPetani: String, nama: String, aktif: Boolean = true) derives ReadWriter

//immutability
case class ParameterFisik(
  kadarAir: Double,
  nilaiCacat: Double,
  kadarKotoran: Double,
  ukuran: UkuranBiji
) derives ReadWriter

//immutability
case class BatchKopi(
  idBatch: String,
  idPetani: String,
  tanggal: String,
  beratKg: Double,
  fisik: ParameterFisik
) derives ReadWriter

//immutability
case class HasilGrading(
  idBatch: String,
  grade: Grade,
  hargaPerKg: Long,
  totalHarga: Long
) derives ReadWriter

//immutability
case class StokKopi(
  idBatch: String,
  grade: Grade,
  beratKg: Double
) derives ReadWriter

//immutability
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
//immutability
case class DataSikopi(
  petani: List[Petani] = Nil,
  batch: List[BatchKopi] = Nil,
  grading: List[HasilGrading] = Nil,
  stok: List[StokKopi] = Nil
) derives ReadWriter

// Bentuk data request dan response API
case class InputPetani(nama: String) derives ReadWriter

// Peran pengguna: Pengepul mengelola gudang, Tamu (petani/pemasok) hanya melihat info harga & mutu
//immutability
enum Peran derives ReadWriter:
  case Pengepul, Tamu

case class InputLogin(username: String, password: String) derives ReadWriter

case class InfoSesi(peran: Peran, nama: String) derives ReadWriter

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
