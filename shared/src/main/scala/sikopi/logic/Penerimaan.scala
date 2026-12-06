package sikopi.logic

import sikopi.model.*

object Penerimaan:

  // Memeriksa tiap syarat input dengan conditional expression tanpa var
  def daftarKesalahan(b: BatchKopi, petaniTerdaftar: Set[String]): List[String] = {
    val salahPetani =
      if !petaniTerdaftar.contains(b.idPetani) then List("Petani belum terdaftar")
      else Nil

    val salahTanggal =
      if b.tanggal.trim.isEmpty then List("Tanggal penerimaan wajib diisi")
      else Nil

    val salahBerat =
      if b.beratKg <= 0 then List("Berat harus lebih dari 0 kg")
      else Nil

    val salahAir =
      if b.fisik.kadarAir < 0 || b.fisik.kadarAir > 100 then List("Kadar air harus di antara 0 sampai 100%")
      else Nil

    val salahCacat =
      if b.fisik.nilaiCacat < 0 then List("Nilai cacat tidak boleh negatif")
      else Nil

    val salahKotoran =
      if b.fisik.kadarKotoran < 0 || b.fisik.kadarKotoran > 100 then List("Kadar kotoran harus di antara 0 sampai 100%")
      else Nil

    salahPetani ++ salahTanggal ++ salahBerat ++ salahAir ++ salahCacat ++ salahKotoran
  }

  def validasiPenerimaan(b: BatchKopi, petaniTerdaftar: Set[String]): Boolean = {
    daftarKesalahan(b, petaniTerdaftar).isEmpty
  }

  def validasiNamaPetani(nama: String): Either[String, String] = {
    val bersih = nama.trim
    if bersih.isEmpty then Left("Nama petani wajib diisi")
    else if bersih.length > 100 then Left("Nama petani terlalu panjang")
    else Right(bersih)
  }

  private def ambilNomor(prefix: String, id: String): Int = {
    val teksAngka = id.stripPrefix(prefix)
    teksAngka.toIntOption.getOrElse(0)
  }

  // Membuat ID berurutan seperti P001, P002 atau B001, B002
  def idBerikutnya(prefix: String, ids: List[String]): String = {
    val daftarNomor = ids.map(id => ambilNomor(prefix, id))
    val nomorTerbesar =
      if daftarNomor.isEmpty then 0
      else daftarNomor.max
    val berikutnya = nomorTerbesar + 1

    if berikutnya < 10 then s"${prefix}00$berikutnya"
    else if berikutnya < 100 then s"${prefix}0$berikutnya"
    else s"$prefix$berikutnya"
  }

  def belumDigrading(batch: List[BatchKopi], grading: List[HasilGrading]): List[BatchKopi] = {
    val sudahDigrading = grading.map(h => h.idBatch).toSet
    batch.filterNot(b => sudahDigrading.contains(b.idBatch))
  }
