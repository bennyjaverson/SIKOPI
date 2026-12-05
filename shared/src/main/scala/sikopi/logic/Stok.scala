package sikopi.logic

import scala.annotation.tailrec
import sikopi.model.*

object Stok:

  /** FIRST-CLASS FUNCTION: fungsi disimpan sebagai nilai. */
  val ambilBerat: StokKopi => Double = _.beratKg

  /** HIGHER-ORDER FUNCTION: menerima fungsi pengolahan sebagai parameter. */
  def olahStok[A](daftar: List[StokKopi], f: StokKopi => A): List[A] =
    daftar.map(f)

  /** Batch berstatus Ditolak tidak dicatat sebagai persediaan. */
  def catatStokMasuk(b: BatchKopi, h: HasilGrading): Option[StokKopi] =
    Option.when(h.grade != Grade.Ditolak)(StokKopi(b.idBatch, h.grade, b.beratKg))

  /** FUNCTION CHAINING + LAMBDA: filter → sortBy → map. */
  def beratPerGrade(daftar: List[StokKopi], g: Grade): List[Double] =
    daftar
      .filter(s => s.grade == g)
      .sortBy(_.idBatch)
      .map(ambilBerat)

  def filterGrade(daftar: List[StokKopi], grade: Option[Grade]): List[StokKopi] =
    grade.fold(daftar)(g => daftar.filter(_.grade == g))

  /** Filter periode: menghubungkan stok dengan tanggal batch penerimaan. */
  def stokDalamPeriode(
    stok: List[StokKopi],
    batch: List[BatchKopi],
    dari: String,
    sampai: String
  ): List[StokKopi] =
    val tanggalBatch = batch.map(b => b.idBatch -> b.tanggal).toMap
    stok.filter { s =>
      tanggalBatch.get(s.idBatch).exists { t =>
        (dari.isEmpty || t >= dari) && (sampai.isEmpty || t <= sampai)
      }
    }

  /** REKURSI (tail recursive). Base case: daftar kosong. */
  def totalStokRekursif(daftar: List[StokKopi]): Double =
    @tailrec
    def loop(sisa: List[StokKopi], acc: Double): Double = sisa match
      case Nil          => acc
      case head :: tail => loop(tail, acc + head.beratKg)
    loop(daftar, 0.0)

  /** OPERASI KOLEKSI: groupBy + map. */
  def rekapPerGrade(daftar: List[StokKopi]): Map[Grade, Double] =
    daftar.groupBy(_.grade).map { case (g, xs) => g -> totalStokRekursif(xs) }

  def buatRekap(daftar: List[StokKopi]): RekapStok =
    RekapStok(rekapPerGrade(daftar), totalStokRekursif(daftar), daftar.sortBy(_.idBatch))

  def ringkasan(d: DataSikopi): Ringkasan =
    Ringkasan(
      jumlahPetani   = d.petani.size,
      jumlahBatch    = d.batch.size,
      belumDigrading = Penerimaan.belumDigrading(d.batch, d.grading).size,
      totalStokKg    = totalStokRekursif(d.stok),
      totalPembelian = d.grading.map(_.totalHarga).sum
    )