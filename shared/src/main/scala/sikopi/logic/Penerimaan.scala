package sikopi.logic

import sikopi.model.*

object Penerimaan:

  private val formatTanggal = """^(\d{4})-(\d{2})-(\d{2})$""".r

  private def tanggalValid(t: String): Boolean =
    t.trim match
      case formatTanggal(thn, bln, hri) =>
        val y       = thn.toInt
        val m       = bln.toInt
        val d       = hri.toInt
        val kabisat = (y % 4 == 0 && y % 100 != 0) || (y % 400 == 0)
        val maksHari = m match
          case 1 | 3 | 5 | 7 | 8 | 10 | 12 => 31
          case 4 | 6 | 9 | 11             => 30
          case 2                          => if kabisat then 29 else 28
          case _                          => 0
        m >= 1 && m <= 12 && d >= 1 && d <= maksHari
      case _ => false

  private def finite(d: Double): Boolean =
    !d.isNaN && !d.isInfinite

  //pure-function
  def daftarKesalahan(b: BatchKopi, petaniTerdaftar: Set[String]): List[String] = {
    val tgl = b.tanggal.trim
    val salahTanggal =
      if tgl.isEmpty then Some("Tanggal penerimaan wajib diisi")
      else if !tanggalValid(tgl) then Some("Format tanggal harus YYYY-MM-DD yang valid")
      else None

    List(
      Option.when(!petaniTerdaftar.contains(b.idPetani))("Petani belum terdaftar"),
      salahTanggal,
      Option.when(!finite(b.beratKg) || b.beratKg <= 0)("Berat harus angka valid lebih dari 0 kg"),
      Option.when(!finite(b.fisik.kadarAir) || b.fisik.kadarAir < 0 || b.fisik.kadarAir > 100)(
        "Kadar air harus di antara 0 sampai 100%"
      ),
      Option.when(!finite(b.fisik.nilaiCacat) || b.fisik.nilaiCacat < 0)(
        "Nilai cacat harus angka valid dan tidak negatif"
      ),
      Option.when(!finite(b.fisik.kadarKotoran) || b.fisik.kadarKotoran < 0 || b.fisik.kadarKotoran > 100)(
        "Kadar kotoran harus di antara 0 sampai 100%"
      )
    ).flatten
  }

  //pure-function
  def validasiPenerimaan(b: BatchKopi, petaniTerdaftar: Set[String]): Boolean = {
    daftarKesalahan(b, petaniTerdaftar).isEmpty
  }

  //pure-function
  def validasiNamaPetani(nama: String): Either[String, String] = {
    val bersih = nama.trim
    if bersih.isEmpty then Left("Nama petani wajib diisi")
    else if bersih.length > 100 then Left("Nama petani terlalu panjang")
    else Right(bersih)
  }

  //pure-function
  def idBerikutnya(prefix: String, ids: List[String]): String = {
    val maks = ids.flatMap(_.stripPrefix(prefix).toIntOption).maxOption.getOrElse(0)
    f"$prefix${maks + 1}%03d"
  }

  //koleksi
  def belumDigrading(batch: List[BatchKopi], grading: List[HasilGrading]): List[BatchKopi] = {
    val sudahDigrading = grading.map(_.idBatch).toSet
    batch.filterNot(b => sudahDigrading.contains(b.idBatch))
  }

  //koleksi
  def cariBatch(batch: List[BatchKopi], petani: List[Petani], kataKunci: String): List[BatchKopi] = {
    val q = kataKunci.trim.toLowerCase
    if q.isEmpty then batch
    else
      val namaPetani = petani.map(p => p.idPetani -> p.nama.toLowerCase).toMap
      batch.filter { b =>
        b.idBatch.toLowerCase.contains(q) ||
        b.tanggal.toLowerCase.contains(q) ||
        b.fisik.ukuran.toString.toLowerCase.contains(q) ||
        namaPetani.getOrElse(b.idPetani, "").contains(q)
      }
  }

  private def validasiDanBuatBatch(
    d: DataSikopi,
    idBatch: String,
    input: InputBatch,
    petaniLama: Option[String] = None
  ): Either[String, BatchKopi] = {
    val kandidat  = BatchKopi(idBatch, input.idPetani, input.tanggal.trim, input.beratKg, input.fisik)
    // Hanya petani aktif yang boleh dipakai; saat mengubah batch, petani lamanya tetap diizinkan.
    val terdaftar = d.petani.filter(_.aktif).map(_.idPetani).toSet ++ petaniLama
    val kesalahan = daftarKesalahan(kandidat, terdaftar)
    if kesalahan.isEmpty then Right(kandidat)
    else Left(kesalahan.mkString("; "))
  }

  //pure-function
  def tambahPetani(d: DataSikopi, nama: String): Either[String, (DataSikopi, Petani)] = {
    validasiNamaPetani(nama).map { bersih =>
      val idBaru     = idBerikutnya("P", d.petani.map(_.idPetani))
      val petaniBaru = Petani(idBaru, bersih)
      (d.copy(petani = d.petani :+ petaniBaru), petaniBaru)
    }
  }

  //pure-function
  def ubahNamaPetani(d: DataSikopi, idPetani: String, namaBaru: String): Either[String, (DataSikopi, Petani)] = {
    if !d.petani.exists(p => p.idPetani == idPetani && p.aktif) then Left(s"Petani $idPetani tidak ditemukan")
    else
      validasiNamaPetani(namaBaru).map { bersih =>
        val diperbarui = Petani(idPetani, bersih)
        val daftarBaru = d.petani.map(p => if p.idPetani == idPetani then diperbarui else p)
        (d.copy(petani = daftarBaru), diperbarui)
      }
  }

  //pure-function
  def hapusPetani(d: DataSikopi, idPetani: String): Either[String, DataSikopi] = {
    // Soft delete: petani ditandai tidak aktif, data & batch miliknya tetap tersimpan
    if !d.petani.exists(p => p.idPetani == idPetani && p.aktif) then Left(s"Petani $idPetani tidak ditemukan")
    else Right(d.copy(petani = d.petani.map(p => if p.idPetani == idPetani then p.copy(aktif = false) else p)))
  }

  //pure-function
  def tambahBatch(d: DataSikopi, input: InputBatch): Either[String, (DataSikopi, BatchKopi)] = {
    val idBaru = idBerikutnya("B", d.batch.map(_.idBatch))
    validasiDanBuatBatch(d, idBaru, input).map { batchBaru =>
      (d.copy(batch = d.batch :+ batchBaru), batchBaru)
    }
  }

  //pure-function
  def ubahBatch(d: DataSikopi, idBatch: String, input: InputBatch): Either[String, (DataSikopi, BatchKopi)] = {
    if !d.batch.exists(_.idBatch == idBatch) then Left(s"Batch $idBatch tidak ditemukan")
    else if d.grading.exists(_.idBatch == idBatch) then
      Left(s"Batch $idBatch sudah digrading dan tidak dapat diubah")
    else
      val petaniLama = d.batch.find(_.idBatch == idBatch).map(_.idPetani)
      validasiDanBuatBatch(d, idBatch, input, petaniLama).map { diperbarui =>
        val daftarBaru = d.batch.map(b => if b.idBatch == idBatch then diperbarui else b)
        (d.copy(batch = daftarBaru), diperbarui)
      }
  }

  //pure-function
  def hapusBatch(d: DataSikopi, idBatch: String): Either[String, DataSikopi] = {
    if !d.batch.exists(_.idBatch == idBatch) then Left(s"Batch $idBatch tidak ditemukan")
    else if d.grading.exists(_.idBatch == idBatch) then
      Left(s"Batch $idBatch sudah digrading dan tidak dapat dihapus")
    else Right(d.copy(batch = d.batch.filterNot(_.idBatch == idBatch)))
  }
