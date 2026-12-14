package sikopi.ui

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.util.{Failure, Success}
import org.scalajs.dom
import sikopi.logic.*
import sikopi.model.*
import Dom.*

object HalamanPenerimaan:

  private val idInputFisik = List("in-berat", "in-air", "in-cacat", "in-kotoran", "in-ukuran")
  private val headerBatch  = List("ID Batch", "Petani", "Tanggal", "Berat", "Kadar Air", "Nilai Cacat", "Kotoran", "Ukuran", "Aksi")

  private var dataPetani: List[Petani] = Nil
  private var dataBatch: List[BatchKopi] = Nil
  private var idSudahDigrading: Set[String] = Set.empty
  private var editBatchId: Option[String] = None

  private def bacaUkuran(): UkuranBiji =
    UkuranBiji.values.find(_.toString == nilai("in-ukuran")).getOrElse(UkuranBiji.Sedang)

  private def bacaFisik(): ParameterFisik =
    ParameterFisik(angka("in-air"), angka("in-cacat"), angka("in-kotoran"), bacaUkuran())

  private def alasanTolak(f: ParameterFisik): List[String] =
    List(
      Option.when(f.kadarAir > Grading.batasKadarAir)("kadar air melebihi 12,5%"),
      Option.when(f.kadarKotoran > Grading.batasKadarKotoran)("kadar kotoran melebihi 0,5%"),
      Option.when(f.nilaiCacat > Grading.batasNilaiCacat)("nilai cacat di atas 225")
    ).flatten

  /** Preview grade & harga dihitung langsung di browser dengan fungsi murni shared. */
  private def perbaruiPreview(): Unit =
    val previewEl    = el("preview")
    val belumLengkap = List("in-air", "in-cacat", "in-kotoran").exists(id => nilai(id).trim.isEmpty)
    if belumLengkap then
      previewEl.className = "preview"
      previewEl.innerHTML =
        "Isi kadar air, nilai cacat, dan kadar kotoran untuk menghitung perkiraan mutu SNI serta harga beli."
    else
      val f     = bacaFisik()
      val grade = Grading.tentukanGrade(f)
      //composition
      val harga = Grading.rekomendasiHarga(AturanHarga.standar)(f)
      val total = Grading.hitungTotalHarga(angka("in-berat"), harga)
      if grade == Grade.Ditolak then
        val sebab = alasanTolak(f).mkString(", ")
        previewEl.className = "preview tolak"
        previewEl.innerHTML =
          s"Perkiraan: ${badge(grade)} (${escape(sebab)}). Harga beli: <strong>Rp 0</strong>."
      else
        previewEl.className = "preview lulus"
        previewEl.innerHTML =
          s"Perkiraan mutu: ${badge(grade)} | Harga: <strong>${Format.rupiah(harga)}/kg</strong> | Estimasi total: <strong>${Format.rupiah(total)}</strong>"

  private def isiPilihanPetani(semuaPetani: List[Petani], pilihId: Option[String] = None): Unit =
    val targetPilihan = pilihId.getOrElse(nilai("in-petani"))
    // Petani yang sudah dihapus tidak ditawarkan, kecuali sedang dipakai batch yang diedit.
    val petani = semuaPetani.filter(p => p.aktif || pilihId.contains(p.idPetani))
    el("in-petani").innerHTML =
      if petani.isEmpty then
        """<option value="">Belum ada petani (daftar di menu Data Petani)</option>"""
      else
        petani.map { p =>
          s"""<option value="${escape(p.idPetani)}">${escape(p.idPetani)}: ${escape(p.nama)}</option>"""
        }.mkString
    if petani.exists(_.idPetani == targetPilihan) then setNilai("in-petani", targetPilihan)

  def segarkanPetani(pilihId: Option[String] = None): Unit =
    Api.get[List[Petani]]("/api/petani").onComplete {
      case Success(petani) =>
        dataPetani = petani
        isiPilihanPetani(petani, pilihId)
      case Failure(e) =>
        pesan("pesan-penerimaan-form", s"Gagal memuat daftar petani (${e.getMessage}).", false)
    }

  private def tampilkanBatch(): Unit =
    val namaPetani  = dataPetani.map(p => p.idPetani -> p.nama).toMap
    val kataKunci   = nilai("cari-batch")
    val tersaring   = Penerimaan.cariBatch(dataBatch, dataPetani, kataKunci)
    val pesanKosong =
      if kataKunci.trim.nonEmpty then "Tidak ada batch penerimaan yang cocok dengan kata kunci pencarian."
      else "Belum ada kiriman biji kopi yang dicatat. Klik Tambah Batch Baru untuk mencatat batch pertama."

    el("tabel-batch").innerHTML = tabelHtml(
      headerBatch,
      tersaring.sortBy(_.idBatch).reverse.map { b =>
        val aksi =
          if idSudahDigrading.contains(b.idBatch) then
            """<span class="badge">Sudah digrading</span>"""
          else
            s"""<div class="aksi-tabel"><button type="button" class="tombol-sekunder tombol-kecil btn-edit-batch" data-id="${escape(b.idBatch)}" aria-label="Ubah batch ${escape(b.idBatch)}">Edit</button><button type="button" class="tombol-sekunder tombol-kecil tombol-bahaya btn-hapus-batch" data-id="${escape(b.idBatch)}" aria-label="Hapus batch ${escape(b.idBatch)}">Hapus</button></div>"""
        List(
          s"""<span class="teks-mono">${escape(b.idBatch)}</span>""",
          escape(namaPetani.getOrElse(b.idPetani, b.idPetani)),
          s"""<span class="teks-mono">${escape(b.tanggal)}</span>""",
          s"""<span class="teks-mono">${escape(Format.kg(b.beratKg))}</span>""",
          s"""<span class="teks-mono">${escape(Format.persen(b.fisik.kadarAir))}</span>""",
          s"""<span class="teks-mono">${escape(Format.angka(b.fisik.nilaiCacat))}</span>""",
          s"""<span class="teks-mono">${escape(Format.persen(b.fisik.kadarKotoran))}</span>""",
          escape(b.fisik.ukuran.toString),
          aksi
        )
      },
      pesanKosong
    )

  private def bukaForm(batch: Option[BatchKopi]): Unit =
    editBatchId = batch.map(_.idBatch)
    el("judul-halaman-penerimaan-form").textContent =
      batch.fold("Tambah Batch Penerimaan")(b => s"Ubah Batch ${b.idBatch}")
    el("btn-simpan-batch").textContent =
      if batch.isDefined then "Perbarui Batch" else "Simpan Batch Penerimaan"
    el("form-batch").asInstanceOf[dom.html.Form].reset()
    isiPilihanPetani(dataPetani, batch.map(_.idPetani))
    setNilai("in-tanggal", batch.fold(hariIni())(_.tanggal))
    batch.foreach { b =>
      setNilai("in-berat", b.beratKg.toString)
      setNilai("in-ukuran", b.fisik.ukuran.toString)
      setNilai("in-air", b.fisik.kadarAir.toString)
      setNilai("in-cacat", b.fisik.nilaiCacat.toString)
      setNilai("in-kotoran", b.fisik.kadarKotoran.toString)
    }
    perbaruiPreview()
    pesan("pesan-penerimaan-form", "", true)
    Main.buka("penerimaan-form")
    if batch.isEmpty && dataPetani.isEmpty then segarkanPetani()
    el(if batch.isDefined then "in-berat" else "in-petani").focus()

  private def kembaliKeDaftar(): Unit =
    editBatchId = None
    el("form-batch").asInstanceOf[dom.html.Form].reset()
    setNilai("in-tanggal", hariIni())
    perbaruiPreview()
    pesan("pesan-penerimaan-form", "", true)
    Main.buka("penerimaan")

  def muat(): Unit =
    editBatchId = None
    el("tabel-batch").innerHTML = tabel(headerBatch, Nil, "Memuat daftar batch penerimaan...")

    Api.get[List[Petani]]("/api/petani")
      .zip(Api.get[List[BatchKopi]]("/api/batch"))
      .zip(Api.get[List[HasilGrading]]("/api/grading"))
      .onComplete {
        case Success(((petani, batch), grading)) =>
          dataPetani = petani
          dataBatch = batch
          idSudahDigrading = grading.map(_.idBatch).toSet
          bersihkanError("pesan-penerimaan")
          isiPilihanPetani(petani)
          tampilkanBatch()
        case Failure(e) =>
          dataPetani = Nil
          dataBatch = Nil
          idSudahDigrading = Set.empty
          el("tabel-batch").innerHTML = tabel(
            headerBatch,
            Nil,
            "Daftar batch penerimaan gagal dimuat dari server. Klik Muat Ulang untuk mencoba lagi."
          )
          pesan("pesan-penerimaan", s"Gagal memuat data penerimaan (${e.getMessage}).", false, Some(() => muat()))
      }

  private def kirimBatch(): Unit =
    if nilai("in-petani").trim.isEmpty then
      pesan(
        "pesan-penerimaan-form",
        "Daftarkan petani terlebih dahulu melalui tombol + Petani atau menu Data Petani sebelum mencatat batch.",
        false
      )
    else
      val sedangEdit  = editBatchId.isDefined
      val labelNormal = if sedangEdit then "Perbarui Batch" else "Simpan Batch Penerimaan"
      aturTombolKirim("btn-simpan-batch", true, labelNormal, "Menyimpan...")
      val input = InputBatch(nilai("in-petani"), nilai("in-tanggal"), angka("in-berat"), bacaFisik())
      val req = editBatchId match
        case Some(id) => Api.put[InputBatch, BatchKopi](s"/api/batch/$id", input)
        case None     => Api.post[InputBatch, BatchKopi]("/api/batch", input)
      req.onComplete { hasil =>
        aturTombolKirim("btn-simpan-batch", false, labelNormal, "Menyimpan...")
        hasil match
          case Success(b) =>
            val ket =
              if sedangEdit then s"Data batch ${b.idBatch} berhasil diperbarui."
              else s"Batch ${b.idBatch} tersimpan. Buka menu Grading & Harga untuk menetapkan mutu."
            kembaliKeDaftar()
            pesan("pesan-penerimaan", ket, true)
          case Failure(e) =>
            pesan("pesan-penerimaan-form", e.getMessage, false)
      }

  private def eksekusiHapusBatch(id: String): Unit =
    Api.delete[Map[String, Boolean]](s"/api/batch/$id").onComplete {
      case Success(_) =>
        DialogHapus.tutup(kembalikanFokus = false)
        pesan("pesan-penerimaan", s"Batch $id berhasil dihapus.", true)
        muat()
      case Failure(e) =>
        DialogHapus.tutup()
        pesan("pesan-penerimaan", e.getMessage, false)
    }

  /** Dipanggil sekali saat aplikasi mulai. */
  def pasang(): Unit =
    setNilai("in-tanggal", hariIni())
    idInputFisik.foreach { id =>
      el(id).addEventListener("input", (_: dom.Event) => perbaruiPreview())
    }
    el("cari-batch").addEventListener("input", (_: dom.Event) => tampilkanBatch())
    saatKlik(el("btn-tambah-batch"))(_ => bukaForm(None))
    saatKlik(el("btn-kembali-penerimaan"))(_ => kembaliKeDaftar())
    saatKlik(el("btn-batal-edit-batch"))(_ => kembaliKeDaftar())
    saatKlik(el("btn-ke-petani"))(_ => HalamanPetani.bukaTambah(Some("penerimaan-form")))
    saatSubmit("form-batch")(() => kirimBatch())

    saatKlikDelegasi("tabel-batch", ".btn-edit-batch") { tombol =>
      val id = tombol.getAttribute("data-id")
      dataBatch.find(_.idBatch == id).foreach(b => bukaForm(Some(b)))
    }
    saatKlikDelegasi("tabel-batch", ".btn-hapus-batch") { tombol =>
      val id = tombol.getAttribute("data-id")
      dataBatch.find(_.idBatch == id).foreach { b =>
        DialogHapus.buka(
          s"Hapus batch ${b.idBatch} (${Format.kg(b.beratKg)}, tanggal ${b.tanggal})?",
          tombol.asInstanceOf[dom.html.Element]
        )(() => eksekusiHapusBatch(b.idBatch))
      }
    }

    perbaruiPreview()
