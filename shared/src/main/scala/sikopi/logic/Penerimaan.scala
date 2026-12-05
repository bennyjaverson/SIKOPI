package sikopi.logic

import sikopi.model.*

object Penerimaan:

  /** Daftar pesan kesalahan; list kosong berarti data valid. */
  def daftarKesalahan(b: BatchKopi, petaniTerdaftar: Set[String]): List[String] =
    List(
      Option.when(!petaniTerdaftar.contains(b.idPetani))("Petani belum terdaftar"),
      Option.when(b.tanggal.trim.isEmpty)("Tanggal penerimaan wajib diisi"),
      Option.when(b.beratKg <= 0)("Berat harus lebih dari 0 kg"),
      Option.when(b.fisik.kadarAir < 0 || b.fisik.kadarAir > 100)("Kadar air harus di antara 0–100%"),
      Option.when(b.fisik.nilaiCacat < 0)("Nilai cacat tidak boleh negatif"),
      Option.when(b.fisik.kadarKotoran < 0 || b.fisik.kadarKotoran > 100)("Kadar kotoran harus di antara 0–100%")
    ).flatten

  /** Pure function sesuai proposal: menghasilkan Boolean. */
  def validasiPenerimaan(b: BatchKopi, petaniTerdaftar: Set[String]): Boolean =
    daftarKesalahan(b, petaniTerdaftar).isEmpty

  def validasiNamaPetani(nama: String): Either[String, String] =
    val bersih = nama.trim
    if bersih.isEmpty then Left("Nama petani wajib diisi")
    else if bersih.length > 100 then Left("Nama petani terlalu panjang")
    else Right(bersih)

  /** P001, P002, ... / B001, B002, ... */
  def idBerikutnya(prefix: String, ids: List[String]): String =
    val maks = ids.flatMap(_.stripPrefix(prefix).toIntOption).maxOption.getOrElse(0)
    f"$prefix${maks + 1}%03d"

  def belumDigrading(batch: List[BatchKopi], grading: List[HasilGrading]): List[BatchKopi] =
    val sudah = grading.map(_.idBatch).toSet
    batch.filterNot(b => sudah.contains(b.idBatch))