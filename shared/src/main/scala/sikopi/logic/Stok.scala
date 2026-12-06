package sikopi.logic

import scala.annotation.tailrec
import sikopi.model.*

object Stok:

  // First-class function: fungsi disimpan ke dalam val
  val ambilBerat = (s: StokKopi) => s.beratKg

  // Higher-order function: menerima fungsi lain sebagai parameter
  def olahStok[A](daftar: List[StokKopi], f: StokKopi => A): List[A] = {
    daftar.map(f)
  }

  // Batch yang ditolak tidak masuk ke stok gudang
  def catatStokMasuk(b: BatchKopi, h: HasilGrading): Option[StokKopi] = {
    if h.grade == Grade.Ditolak then None
    else Some(StokKopi(b.idBatch, h.grade, b.beratKg))
  }

  // Chaining operasi koleksi: filter lalu sortBy lalu map
  def beratPerGrade(daftar: List[StokKopi], g: Grade): List[Double] = {
    daftar
      .filter(s => s.grade == g)
      .sortBy(s => s.idBatch)
      .map(ambilBerat)
  }

  def filterGrade(daftar: List[StokKopi], grade: Option[Grade]): List[StokKopi] = {
    grade match
      case None    => daftar
      case Some(g) => daftar.filter(s => s.grade == g)
  }

  // Menyaring stok berdasarkan rentang tanggal penerimaan batch
  def stokDalamPeriode(
    stok: List[StokKopi],
    batch: List[BatchKopi],
    dari: String,
    sampai: String
  ): List[StokKopi] = {
    val tanggalPerBatch = batch.map(b => b.idBatch -> b.tanggal).toMap
    stok.filter { s =>
      val tanggal = tanggalPerBatch.getOrElse(s.idBatch, "")
      if tanggal.isEmpty then false
      else {
        val lolosDari   = dari.isEmpty || tanggal >= dari
        val lolosSampai = sampai.isEmpty || tanggal <= sampai
        lolosDari && lolosSampai
      }
    }
  }

  // Rekursi ekor (tail recursion) untuk menjumlahkan seluruh berat stok
  def totalStokRekursif(daftar: List[StokKopi]): Double = {
    @tailrec
    def hitung(sisa: List[StokKopi], totalSementara: Double): Double =
      sisa match
        case Nil          => totalSementara
        case head :: tail => hitung(tail, totalSementara + head.beratKg)

    hitung(daftar, 0.0)
  }

  def rekapPerGrade(daftar: List[StokKopi]): Map[Grade, Double] = {
    daftar
      .groupBy(s => s.grade)
      .map { case (grade, daftarStok) => grade -> totalStokRekursif(daftarStok) }
  }

  def buatRekap(daftar: List[StokKopi]): RekapStok = {
    val perGrade = rekapPerGrade(daftar)
    val total    = totalStokRekursif(daftar)
    val urut     = daftar.sortBy(s => s.idBatch)
    RekapStok(perGrade, total, urut)
  }

  def ringkasan(d: DataSikopi): Ringkasan = {
    val totalBeli = d.grading.map(h => h.totalHarga).sum
    Ringkasan(
      jumlahPetani   = d.petani.size,
      jumlahBatch    = d.batch.size,
      belumDigrading = Penerimaan.belumDigrading(d.batch, d.grading).size,
      totalStokKg    = totalStokRekursif(d.stok),
      totalPembelian = totalBeli
    )
  }
