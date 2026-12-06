package sikopi.ui

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.util.{Failure, Success}
import org.scalajs.dom
import sikopi.logic.*
import sikopi.model.*
import Dom.*

object HalamanPenerimaan:

  private val idInputFisik = List("in-berat", "in-air", "in-cacat", "in-kotoran", "in-ukuran")
  private val headerPetani = List("ID Petani", "Nama Pemasok")
  private val headerBatch  = List("ID Batch", "Petani", "Tanggal", "Berat", "Kadar Air", "Nilai Cacat", "Kotoran", "Ukuran")

  private def bacaUkuran(): UkuranBiji =
    UkuranBiji.values.find(_.toString == nilai("in-ukuran")).getOrElse(UkuranBiji.Sedang)

  private def bacaFisik(): ParameterFisik =
    ParameterFisik(angka("in-air"), angka("in-cacat"), angka("in-kotoran"), bacaUkuran())

  private def alasanTolak(f: ParameterFisik): List[String] =
    List(
      Option.when(f.kadarAir > Grading.batasKadarAir)("kadar air melebihi 12,5%"),
      Option.when(f.kadarKotoran > Grading.batasKadarKotoran)("kadar kotoran melebihi 0,5%"),
      Option.when(f.nilaiCacat > 225)("nilai cacat di atas 225")
    ).flatten

  /** Preview grade & harga dihitung langsung di browser dengan fungsi murni shared. */
  private def perbaruiPreview(): Unit =
    val belumLengkap = List("in-air", "in-cacat", "in-kotoran").exists(id => nilai(id).trim.isEmpty)
    el("preview").innerHTML =
      if belumLengkap then
        "Isi kadar air, nilai cacat, dan kadar kotoran untuk menghitung perkiraan mutu SNI serta harga beli."
      else
        val f     = bacaFisik()
        val grade = Grading.tentukanGrade(f)
        val harga = Grading.rekomendasiHarga(AturanHarga.standar)(f)
        val total = Grading.hitungTotalHarga(angka("in-berat"), harga)
        if grade == Grade.Ditolak then
          val sebab = alasanTolak(f).mkString(", ")
          s"Perkiraan: ${badge(grade)} (${escape(sebab)}). Harga beli: <strong>Rp 0</strong>."
        else
          s"Perkiraan mutu: ${badge(grade)} | Harga: <strong>${Format.rupiah(harga)}/kg</strong> | Estimasi total: <strong>${Format.rupiah(total)}</strong>"

  private def isiPilihanPetani(petani: List[Petani]): Unit =
    el("in-petani").innerHTML =
      if petani.isEmpty then
        """<option value="">Belum ada petani (daftarkan petani dahulu)</option>"""
      else
        petani.map { p =>
          s"""<option value="${escape(p.idPetani)}">${escape(p.idPetani)}: ${escape(p.nama)}</option>"""
        }.mkString

  private def tampilkanPetani(petani: List[Petani]): Unit =
    el("tabel-petani").innerHTML = tabelHtml(
      headerPetani,
      petani.map(p => List(s"""<span class="teks-mono">${escape(p.idPetani)}</span>""", escape(p.nama))),
      "Belum ada petani terdaftar. Gunakan formulir Tambah Petani di atas untuk mendaftarkan pemasok pertama."
    )

  private def tampilkanBatch(petani: List[Petani], batch: List[BatchKopi]): Unit =
    val namaPetani = petani.map(p => p.idPetani -> p.nama).toMap
    el("tabel-batch").innerHTML = tabelHtml(
      headerBatch,
      batch.sortBy(_.idBatch).reverse.map { b =>
        List(
          s"""<span class="teks-mono">${escape(b.idBatch)}</span>""",
          escape(namaPetani.getOrElse(b.idPetani, b.idPetani)),
          s"""<span class="teks-mono">${escape(b.tanggal)}</span>""",
          s"""<span class="teks-mono">${escape(Format.kg(b.beratKg))}</span>""",
          s"""<span class="teks-mono">${escape(Format.persen(b.fisik.kadarAir))}</span>""",
          s"""<span class="teks-mono">${escape(Format.angka(b.fisik.nilaiCacat))}</span>""",
          s"""<span class="teks-mono">${escape(Format.persen(b.fisik.kadarKotoran))}</span>""",
          escape(b.fisik.ukuran.toString)
        )
      },
      "Belum ada kiriman biji kopi yang dicatat. Isi formulir Catat Batch Penerimaan untuk menyimpan batch pertama."
    )

  def muat(): Unit =
    el("tabel-petani").innerHTML = tabelMemuat(headerPetani, "Memuat daftar petani...")
    el("tabel-batch").innerHTML  = tabelMemuat(headerBatch, "Memuat daftar batch penerimaan...")

    Api.get[List[Petani]]("/api/petani")
      .zip(Api.get[List[BatchKopi]]("/api/batch"))
      .onComplete {
        case Success((petani, batch)) =>
          isiPilihanPetani(petani)
          tampilkanPetani(petani)
          tampilkanBatch(petani, batch)
        case Failure(e) =>
          tampilkanPetani(Nil)
          tampilkanBatch(Nil, Nil)
          pesan("pesan-penerimaan", s"Gagal memuat data penerimaan (${e.getMessage}).", false, Some(() => muat()))
      }

  private def kirimPetani(): Unit =
    val nama = nilai("in-nama-petani").trim
    if nama.isEmpty then
      pesan("pesan-penerimaan", "Nama petani wajib diisi sebelum disimpan.", false)
    else
      aturTombolKirim("btn-simpan-petani", true, "Simpan Petani", "Menyimpan...")
      Api.post[InputPetani, Petani]("/api/petani", InputPetani(nama))
        .onComplete {
          case Success(p) =>
            aturTombolKirim("btn-simpan-petani", false, "Simpan Petani", "Menyimpan...")
            pesan("pesan-penerimaan", s"Petani ${p.nama} terdaftar dengan kode ${p.idPetani}.", true)
            setNilai("in-nama-petani", "")
            muat()
          case Failure(e) =>
            aturTombolKirim("btn-simpan-petani", false, "Simpan Petani", "Menyimpan...")
            pesan("pesan-penerimaan", e.getMessage, false)
        }

  private def kirimBatch(): Unit =
    if nilai("in-petani").trim.isEmpty then
      pesan("pesan-penerimaan", "Daftarkan petani terlebih dahulu pada formulir Tambah Petani sebelum mencatat batch.", false)
    else
      aturTombolKirim("btn-simpan-batch", true, "Simpan Batch Penerimaan", "Menyimpan...")
      val input = InputBatch(nilai("in-petani"), nilai("in-tanggal"), angka("in-berat"), bacaFisik())
      Api.post[InputBatch, BatchKopi]("/api/batch", input)
        .onComplete {
          case Success(b) =>
            aturTombolKirim("btn-simpan-batch", false, "Simpan Batch Penerimaan", "Menyimpan...")
            pesan("pesan-penerimaan", s"Batch ${b.idBatch} tersimpan. Buka menu Grading & Harga untuk menetapkan mutu.", true)
            el("form-batch").asInstanceOf[dom.html.Form].reset()
            setNilai("in-tanggal", hariIni())
            perbaruiPreview()
            muat()
          case Failure(e) =>
            aturTombolKirim("btn-simpan-batch", false, "Simpan Batch Penerimaan", "Menyimpan...")
            pesan("pesan-penerimaan", e.getMessage, false)
        }

  /** Dipanggil sekali saat aplikasi mulai. */
  def pasang(): Unit =
    setNilai("in-tanggal", hariIni())
    idInputFisik.foreach { id =>
      el(id).addEventListener("input", (_: dom.Event) => perbaruiPreview())
    }
    saatSubmit("form-petani")(() => kirimPetani())
    saatSubmit("form-batch")(() => kirimBatch())
    perbaruiPreview()
