package sikopi.logic

import scala.annotation.tailrec
import sikopi.model.*

object Stok:

  val ambilBerat = (s: StokKopi) => s.beratKg

  def olahStok[A](daftar: List[StokKopi], f: StokKopi => A): List[A] = {
    daftar.map(f)
  }

  def catatStokMasuk(b: BatchKopi, h: HasilGrading): Option[StokKopi] = {
    if h.grade == Grade.Ditolak then None
    else Some(StokKopi(b.idBatch, h.grade, b.beratKg))
  }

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

  def stokDalamPeriode(
    stok: List[StokKopi],
    batch: List[BatchKopi],
    dari: String,
    sampai: String
  ): List[StokKopi] = {
    val tanggalPerBatch = batch.map(b => b.idBatch -> b.tanggal).toMap
    stok.filter { s =>
      tanggalPerBatch.get(s.idBatch).exists { t =>
        t.nonEmpty && (dari.isEmpty || t >= dari) && (sampai.isEmpty || t <= sampai)
      }
    }
  }

  @tailrec
  private def jumlahRekursif(sisa: List[Double], totalSementara: BigDecimal = BigDecimal(0)): Double =
    sisa match
      case Nil          => totalSementara.toDouble
      case head :: tail => jumlahRekursif(tail, totalSementara + BigDecimal.decimal(head))

  def totalStokRekursif(daftar: List[StokKopi]): Double = {
    jumlahRekursif(olahStok(daftar, ambilBerat))
  }

  def rekapPerGrade(daftar: List[StokKopi]): Map[Grade, Double] = {
    daftar
      .groupBy(_.grade)
      .map { case (grade, daftarStok) => grade -> jumlahRekursif(olahStok(daftarStok, ambilBerat)) }
  }

  def buatRekap(daftar: List[StokKopi]): RekapStok = {
    val perGrade = rekapPerGrade(daftar)
    val total    = totalStokRekursif(daftar)
    val urut     = daftar.sortBy(_.idBatch)
    RekapStok(perGrade, total, urut)
  }

  def ringkasan(d: DataSikopi): Ringkasan = {
    Ringkasan(
      jumlahPetani   = d.petani.count(_.aktif),
      jumlahBatch    = d.batch.size,
      belumDigrading = Penerimaan.belumDigrading(d.batch, d.grading).size,
      totalStokKg    = totalStokRekursif(d.stok),
      totalPembelian = d.grading.map(_.totalHarga).sum
    )
  }
