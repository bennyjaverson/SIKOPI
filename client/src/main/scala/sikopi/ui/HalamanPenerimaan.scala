package sikopi.ui

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js
import scala.util.{Failure, Success}
import org.scalajs.dom
import sikopi.logic.*
import sikopi.model.*
import Dom.*

object HalamanPenerimaan:

  private val idInputFisik = List("in-berat", "in-air", "in-cacat", "in-kotoran", "in-ukuran")
  private val headerPetani = List("ID Petani", "Nama Pemasok", "Aksi")
  private val headerBatch  = List("ID Batch", "Petani", "Tanggal", "Berat", "Kadar Air", "Nilai Cacat", "Kotoran", "Ukuran", "Aksi")

  private var dataPetani: List[Petani] = Nil
  private var dataBatch: List[BatchKopi] = Nil
  private var idSudahDigrading: Set[String] = Set.empty
  private var editPetaniId: Option[String] = None
  private var editBatchId: Option[String] = None
  private var aksiHapusTertunda: Option[() => Unit] = None
  private var pemicuHapus: Option[dom.html.Element] = None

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

  private def isiPilihanPetani(petani: List[Petani]): Unit =
    val terpilihSebelumnya = nilai("in-petani")
    el("in-petani").innerHTML =
      if petani.isEmpty then
        """<option value="">Belum ada petani (daftarkan petani dahulu)</option>"""
      else
        petani.map { p =>
          s"""<option value="${escape(p.idPetani)}">${escape(p.idPetani)}: ${escape(p.nama)}</option>"""
        }.mkString
    if petani.exists(_.idPetani == terpilihSebelumnya) then setNilai("in-petani", terpilihSebelumnya)

  private def tampilkanPetani(): Unit =
    val punyaBatch = dataBatch.map(_.idPetani).toSet
    el("tabel-petani").innerHTML = tabelHtml(
      headerPetani,
      dataPetani.map { p =>
        val terkunci = punyaBatch.contains(p.idPetani)
        val tombolHapus =
          if terkunci then
            s"""<button type="button" class="tombol-sekunder tombol-kecil tombol-bahaya" disabled title="Masih memiliki batch">Hapus</button>"""
          else
            s"""<button type="button" class="tombol-sekunder tombol-kecil tombol-bahaya btn-hapus-petani" data-id="${escape(p.idPetani)}" aria-label="Hapus petani ${escape(p.idPetani)}">Hapus</button>"""
        List(
          s"""<span class="teks-mono">${escape(p.idPetani)}</span>""",
          escape(p.nama),
          s"""<div class="aksi-tabel"><button type="button" class="tombol-sekunder tombol-kecil btn-edit-petani" data-id="${escape(p.idPetani)}" aria-label="Ubah petani ${escape(p.idPetani)}">Edit</button>$tombolHapus</div>"""
        )
      },
      "Belum ada petani terdaftar. Gunakan formulir Tambah Petani di atas untuk mendaftarkan pemasok pertama."
    )

  private def tampilkanBatch(): Unit =
    val namaPetani  = dataPetani.map(p => p.idPetani -> p.nama).toMap
    val kataKunci   = nilai("cari-batch")
    val tersaring   = Penerimaan.cariBatch(dataBatch, dataPetani, kataKunci)
    val pesanKosong =
      if kataKunci.trim.nonEmpty then "Tidak ada batch penerimaan yang cocok dengan kata kunci pencarian."
      else "Belum ada kiriman biji kopi yang dicatat. Isi formulir Catat Batch Penerimaan untuk menyimpan batch pertama."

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

  private def mulaiEditPetani(p: Petani): Unit =
    editPetaniId = Some(p.idPetani)
    el("judul-form-petani").textContent = s"Ubah Petani ${p.idPetani}"
    el("btn-simpan-petani").textContent = "Perbarui Petani"
    el("btn-batal-edit-petani").classList.remove("hidden")
    setNilai("in-nama-petani", p.nama)
    el("in-nama-petani").focus()

  private def batalEditPetani(): Unit =
    editPetaniId = None
    el("judul-form-petani").textContent = "Tambah Petani"
    el("btn-simpan-petani").textContent = "Simpan Petani"
    el("btn-batal-edit-petani").classList.add("hidden")
    setNilai("in-nama-petani", "")

  private def mulaiEditBatch(b: BatchKopi): Unit =
    editBatchId = Some(b.idBatch)
    el("judul-form-batch").textContent = s"Ubah Batch ${b.idBatch}"
    el("btn-simpan-batch").textContent = "Perbarui Batch"
    el("btn-batal-edit-batch").classList.remove("hidden")
    setNilai("in-petani", b.idPetani)
    setNilai("in-tanggal", b.tanggal)
    setNilai("in-berat", b.beratKg.toString)
    setNilai("in-ukuran", b.fisik.ukuran.toString)
    setNilai("in-air", b.fisik.kadarAir.toString)
    setNilai("in-cacat", b.fisik.nilaiCacat.toString)
    setNilai("in-kotoran", b.fisik.kadarKotoran.toString)
    perbaruiPreview()
    el("in-berat").focus()

  private def batalEditBatch(): Unit =
    editBatchId = None
    el("judul-form-batch").textContent = "Catat Batch Penerimaan"
    el("btn-simpan-batch").textContent = "Simpan Batch Penerimaan"
    el("btn-batal-edit-batch").classList.add("hidden")
    el("form-batch").asInstanceOf[dom.html.Form].reset()
    setNilai("in-tanggal", hariIni())
    perbaruiPreview()

  private def dialogHapusEl(): js.Dynamic =
    dom.document.getElementById("dialog-hapus").asInstanceOf[js.Dynamic]

  private def bukaDialogHapus(teks: String, pemicu: dom.html.Element)(aksi: () => Unit): Unit =
    aksiHapusTertunda = Some(aksi)
    pemicuHapus = Some(pemicu)
    el("teks-dialog-hapus").textContent = teks
    dialogHapusEl().showModal()

  private def tutupDialogHapus(): Unit =
    val d = dialogHapusEl()
    if d.open.asInstanceOf[Boolean] then d.close()
    aksiHapusTertunda = None
    pemicuHapus.foreach(_.focus())
    pemicuHapus = None

  def muat(): Unit =
    el("tabel-petani").innerHTML = tabelMemuat(headerPetani, "Memuat daftar petani...")
    el("tabel-batch").innerHTML  = tabelMemuat(headerBatch, "Memuat daftar batch penerimaan...")

    Api.get[List[Petani]]("/api/petani")
      .zip(Api.get[List[BatchKopi]]("/api/batch"))
      .zip(Api.get[List[HasilGrading]]("/api/grading"))
      .onComplete {
        case Success(((petani, batch), grading)) =>
          dataPetani = petani
          dataBatch = batch
          idSudahDigrading = grading.map(_.idBatch).toSet
          isiPilihanPetani(petani)
          tampilkanPetani()
          tampilkanBatch()
        case Failure(e) =>
          dataPetani = Nil
          dataBatch = Nil
          idSudahDigrading = Set.empty
          el("tabel-petani").innerHTML = tabel(
            headerPetani,
            Nil,
            "Daftar petani gagal dimuat dari server. Klik Muat Ulang untuk mencoba lagi."
          )
          el("tabel-batch").innerHTML = tabel(
            headerBatch,
            Nil,
            "Daftar batch penerimaan gagal dimuat dari server. Klik Muat Ulang untuk mencoba lagi."
          )
          pesan("pesan-penerimaan", s"Gagal memuat data penerimaan (${e.getMessage}).", false, Some(() => muat()))
      }

  private def kirimPetani(): Unit =
    val nama = nilai("in-nama-petani").trim
    if nama.isEmpty then
      pesan("pesan-penerimaan", "Nama petani wajib diisi sebelum disimpan.", false)
    else
      val labelNormal = if editPetaniId.isDefined then "Perbarui Petani" else "Simpan Petani"
      aturTombolKirim("btn-simpan-petani", true, labelNormal, "Menyimpan...")
      val req = editPetaniId match
        case Some(id) => Api.put[InputPetani, Petani](s"/api/petani/$id", InputPetani(nama))
        case None     => Api.post[InputPetani, Petani]("/api/petani", InputPetani(nama))
      val sedangEdit = editPetaniId.isDefined
      req.onComplete {
        case Success(p) =>
          aturTombolKirim("btn-simpan-petani", false, labelNormal, "Menyimpan...")
          val ket =
            if sedangEdit then s"Nama petani ${p.idPetani} diperbarui menjadi ${p.nama}."
            else s"Petani ${p.nama} terdaftar dengan kode ${p.idPetani}."
          pesan("pesan-penerimaan", ket, true)
          batalEditPetani()
          muat()
        case Failure(e) =>
          aturTombolKirim("btn-simpan-petani", false, labelNormal, "Menyimpan...")
          pesan("pesan-penerimaan", e.getMessage, false)
      }

  private def kirimBatch(): Unit =
    if nilai("in-petani").trim.isEmpty then
      pesan("pesan-penerimaan", "Daftarkan petani terlebih dahulu pada formulir Tambah Petani sebelum mencatat batch.", false)
    else
      val labelNormal = if editBatchId.isDefined then "Perbarui Batch" else "Simpan Batch Penerimaan"
      aturTombolKirim("btn-simpan-batch", true, labelNormal, "Menyimpan...")
      val input = InputBatch(nilai("in-petani"), nilai("in-tanggal"), angka("in-berat"), bacaFisik())
      val req = editBatchId match
        case Some(id) => Api.put[InputBatch, BatchKopi](s"/api/batch/$id", input)
        case None     => Api.post[InputBatch, BatchKopi]("/api/batch", input)
      val sedangEdit = editBatchId.isDefined
      req.onComplete {
        case Success(b) =>
          aturTombolKirim("btn-simpan-batch", false, labelNormal, "Menyimpan...")
          val ket =
            if sedangEdit then s"Data batch ${b.idBatch} berhasil diperbarui."
            else s"Batch ${b.idBatch} tersimpan. Buka menu Grading & Harga untuk menetapkan mutu."
          pesan("pesan-penerimaan", ket, true)
          batalEditBatch()
          muat()
        case Failure(e) =>
          aturTombolKirim("btn-simpan-batch", false, labelNormal, "Menyimpan...")
          pesan("pesan-penerimaan", e.getMessage, false)
      }

  private def eksekusiHapusPetani(id: String): Unit =
    Api.delete[Map[String, Boolean]](s"/api/petani/$id").onComplete {
      case Success(_) =>
        pemicuHapus = None
        tutupDialogHapus()
        if editPetaniId.contains(id) then batalEditPetani()
        pesan("pesan-penerimaan", s"Petani $id berhasil dihapus.", true)
        muat()
      case Failure(e) =>
        tutupDialogHapus()
        pesan("pesan-penerimaan", e.getMessage, false)
    }

  private def eksekusiHapusBatch(id: String): Unit =
    Api.delete[Map[String, Boolean]](s"/api/batch/$id").onComplete {
      case Success(_) =>
        pemicuHapus = None
        tutupDialogHapus()
        if editBatchId.contains(id) then batalEditBatch()
        pesan("pesan-penerimaan", s"Batch $id berhasil dihapus.", true)
        muat()
      case Failure(e) =>
        tutupDialogHapus()
        pesan("pesan-penerimaan", e.getMessage, false)
    }

  /** Dipanggil sekali saat aplikasi mulai. */
  def pasang(): Unit =
    setNilai("in-tanggal", hariIni())
    idInputFisik.foreach { id =>
      el(id).addEventListener("input", (_: dom.Event) => perbaruiPreview())
    }
    el("cari-batch").addEventListener("input", (_: dom.Event) => tampilkanBatch())
    saatSubmit("form-petani")(() => kirimPetani())
    saatSubmit("form-batch")(() => kirimBatch())
    saatKlik(el("btn-batal-edit-petani"))(_ => batalEditPetani())
    saatKlik(el("btn-batal-edit-batch"))(_ => batalEditBatch())

    saatKlikDelegasi("tabel-petani", ".btn-edit-petani") { tombol =>
      val id = tombol.getAttribute("data-id")
      dataPetani.find(_.idPetani == id).foreach(mulaiEditPetani)
    }
    saatKlikDelegasi("tabel-petani", ".btn-hapus-petani") { tombol =>
      val id = tombol.getAttribute("data-id")
      dataPetani.find(_.idPetani == id).foreach { p =>
        bukaDialogHapus(s"Hapus petani ${p.idPetani} (${p.nama})?", tombol.asInstanceOf[dom.html.Element]) { () =>
          eksekusiHapusPetani(p.idPetani)
        }
      }
    }
    saatKlikDelegasi("tabel-batch", ".btn-edit-batch") { tombol =>
      val id = tombol.getAttribute("data-id")
      dataBatch.find(_.idBatch == id).foreach(mulaiEditBatch)
    }
    saatKlikDelegasi("tabel-batch", ".btn-hapus-batch") { tombol =>
      val id = tombol.getAttribute("data-id")
      dataBatch.find(_.idBatch == id).foreach { b =>
        bukaDialogHapus(
          s"Hapus batch ${b.idBatch} (${Format.kg(b.beratKg)}, tanggal ${b.tanggal})?",
          tombol.asInstanceOf[dom.html.Element]
        )(() => eksekusiHapusBatch(b.idBatch))
      }
    }

    saatKlik(el("btn-batal-hapus"))(_ => tutupDialogHapus())
    saatKlik(el("btn-konfirmasi-hapus"))(_ => aksiHapusTertunda.foreach(_()))
    el("dialog-hapus").addEventListener("close", (_: dom.Event) => {
      aksiHapusTertunda = None
      pemicuHapus.foreach(_.focus())
      pemicuHapus = None
    })
    perbaruiPreview()
