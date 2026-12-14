package sikopi.ui

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.util.{Failure, Success}
import org.scalajs.dom
import sikopi.model.*
import Dom.*

object HalamanPetani:

  private val headerPetani = List("ID Petani", "Nama Pemasok", "Jumlah Batch", "Aksi")

  private var dataPetani: List[Petani] = Nil
  private var jumlahBatchPerPetani: Map[String, Int] = Map.empty
  private var editPetaniId: Option[String] = None
  private var tujuanKembali: Option[String] = None

  private def tampilkanPetani(): Unit =
    val kataKunci = nilai("cari-petani").trim.toLowerCase
    val tersaring =
      if kataKunci.isEmpty then dataPetani
      else
        dataPetani.filter { p =>
          p.idPetani.toLowerCase.contains(kataKunci) ||
          p.nama.toLowerCase.contains(kataKunci)
        }
    val pesanKosong =
      if kataKunci.nonEmpty then "Tidak ada petani yang cocok dengan kata kunci pencarian."
      else "Belum ada petani terdaftar. Klik Tambah Petani Baru untuk mendaftarkan pemasok pertama."

    el("tabel-petani").innerHTML = tabelHtml(
      headerPetani,
      tersaring.map { p =>
        val jumlahBatch = jumlahBatchPerPetani.getOrElse(p.idPetani, 0)
        val tombolHapus =
          s"""<button type="button" class="tombol-sekunder tombol-kecil tombol-bahaya btn-hapus-petani" data-id="${escape(p.idPetani)}" aria-label="Hapus petani ${escape(p.idPetani)}">Hapus</button>"""
        List(
          s"""<span class="teks-mono">${escape(p.idPetani)}</span>""",
          escape(p.nama),
          s"""<span class="teks-mono">$jumlahBatch batch</span>""",
          s"""<div class="aksi-tabel"><button type="button" class="tombol-sekunder tombol-kecil btn-edit-petani" data-id="${escape(p.idPetani)}" aria-label="Ubah petani ${escape(p.idPetani)}">Edit</button>$tombolHapus</div>"""
        )
      },
      pesanKosong
    )

  private def bukaForm(petani: Option[Petani], kembaliKe: Option[String] = None): Unit =
    tujuanKembali = kembaliKe
    editPetaniId = petani.map(_.idPetani)
    el("judul-halaman-petani-form").textContent =
      petani.fold("Tambah Petani Baru")(p => s"Ubah Petani ${p.idPetani}")
    el("btn-simpan-petani").textContent =
      if petani.isDefined then "Perbarui Petani" else "Simpan Petani"
    el("btn-kembali-petani").textContent =
      if kembaliKe.contains("penerimaan-form") then "← Kembali ke Form Batch"
      else "← Kembali ke Daftar Petani"
    setNilai("in-nama-petani", petani.fold("")(_.nama))
    pesan("pesan-petani-form", "", true)
    Main.buka("petani-form")
    el("in-nama-petani").focus()

  def bukaTambah(kembaliKe: Option[String] = None): Unit =
    bukaForm(None, kembaliKe)

  private def kembaliDariForm(baruDisimpan: Option[Petani] = None): Unit =
    val tujuan = tujuanKembali
    tujuanKembali = None
    editPetaniId = None
    setNilai("in-nama-petani", "")
    pesan("pesan-petani-form", "", true)
    if tujuan.contains("penerimaan-form") then
      Main.buka("penerimaan-form")
      HalamanPenerimaan.segarkanPetani(baruDisimpan.map(_.idPetani))
      baruDisimpan.foreach { p =>
        pesan("pesan-penerimaan-form", s"Petani ${p.nama} (${p.idPetani}) ditambahkan dan dipilih.", true)
      }
    else
      Main.buka("petani")

  def muat(): Unit =
    tujuanKembali = None
    editPetaniId = None
    el("tabel-petani").innerHTML = tabel(headerPetani, Nil, "Memuat daftar petani...")

    Api.get[List[Petani]]("/api/petani")
      .zip(Api.get[List[BatchKopi]]("/api/batch"))
      .onComplete {
        case Success((petani, batch)) =>
          dataPetani = petani.filter(_.aktif)
          jumlahBatchPerPetani = batch.groupBy(_.idPetani).view.mapValues(_.size).toMap
          bersihkanError("pesan-petani")
          tampilkanPetani()
        case Failure(e) =>
          dataPetani = Nil
          jumlahBatchPerPetani = Map.empty
          el("tabel-petani").innerHTML = tabel(
            headerPetani,
            Nil,
            "Daftar petani gagal dimuat dari server. Klik Muat Ulang untuk mencoba lagi."
          )
          pesan("pesan-petani", s"Gagal memuat data petani (${e.getMessage}).", false, Some(() => muat()))
      }

  private def kirimPetani(): Unit =
    val nama = nilai("in-nama-petani").trim
    if nama.isEmpty then
      pesan("pesan-petani-form", "Nama petani wajib diisi sebelum disimpan.", false)
    else
      val sedangEdit  = editPetaniId.isDefined
      val labelNormal = if sedangEdit then "Perbarui Petani" else "Simpan Petani"
      val kembaliKe   = tujuanKembali
      aturTombolKirim("btn-simpan-petani", true, labelNormal, "Menyimpan...")
      val req = editPetaniId match
        case Some(id) => Api.put[InputPetani, Petani](s"/api/petani/$id", InputPetani(nama))
        case None     => Api.post[InputPetani, Petani]("/api/petani", InputPetani(nama))
      req.onComplete { hasil =>
        aturTombolKirim("btn-simpan-petani", false, labelNormal, "Menyimpan...")
        hasil match
          case Success(p) =>
            val ket =
              if sedangEdit then s"Nama petani ${p.idPetani} diperbarui menjadi ${p.nama}."
              else s"Petani ${p.nama} terdaftar dengan kode ${p.idPetani}."
            kembaliDariForm(Some(p))
            if !kembaliKe.contains("penerimaan-form") then
              pesan("pesan-petani", ket, true)
          case Failure(e) =>
            pesan("pesan-petani-form", e.getMessage, false)
      }

  private def eksekusiHapusPetani(id: String): Unit =
    Api.delete[Map[String, Boolean]](s"/api/petani/$id").onComplete {
      case Success(_) =>
        DialogHapus.tutup(kembalikanFokus = false)
        pesan("pesan-petani", s"Petani $id berhasil dihapus.", true)
        muat()
      case Failure(e) =>
        DialogHapus.tutup()
        pesan("pesan-petani", e.getMessage, false)
    }

  /** Dipanggil sekali saat aplikasi mulai. */
  def pasang(): Unit =
    el("cari-petani").addEventListener("input", (_: dom.Event) => tampilkanPetani())
    saatKlik(el("btn-tambah-petani"))(_ => bukaTambah())
    saatKlik(el("btn-kembali-petani"))(_ => kembaliDariForm())
    saatKlik(el("btn-batal-edit-petani"))(_ => kembaliDariForm())
    saatSubmit("form-petani")(() => kirimPetani())

    saatKlikDelegasi("tabel-petani", ".btn-edit-petani") { tombol =>
      val id = tombol.getAttribute("data-id")
      dataPetani.find(_.idPetani == id).foreach(p => bukaForm(Some(p)))
    }
    saatKlikDelegasi("tabel-petani", ".btn-hapus-petani") { tombol =>
      val id = tombol.getAttribute("data-id")
      dataPetani.find(_.idPetani == id).foreach { p =>
        val jumlahBatch = jumlahBatchPerPetani.getOrElse(p.idPetani, 0)
        val catatan =
          if jumlahBatch > 0 then s" Riwayat $jumlahBatch batch miliknya tetap tersimpan."
          else ""
        DialogHapus.buka(s"Hapus petani ${p.idPetani} (${p.nama})?$catatan",tombol.asInstanceOf[dom.html.Element]) { () =>
          eksekusiHapusPetani(p.idPetani)
        }
      }
    }
