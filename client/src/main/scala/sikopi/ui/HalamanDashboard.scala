package sikopi.ui

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.util.{Failure, Success}
import sikopi.logic.Format
import sikopi.model.*
import Dom.*

object HalamanDashboard:

  private val headerRekap = List("Grade", "Total Berat", "Persentase", "Proporsi")

  def muat(): Unit =
    pesan("pesan-dashboard", "", true)
    el("d-petani").textContent    = "..."
    el("d-batch").textContent     = "..."
    el("d-belum").textContent     = "..."
    el("d-stok").textContent      = "Memuat..."
    el("d-pembelian").textContent = "Memuat..."
    el("d-rekap").innerHTML       = tabelMemuat(headerRekap, "Memuat ringkasan gudang...")

    Api.get[Ringkasan]("/api/ringkasan")
      .zip(Api.get[RekapStok]("/api/stok/rekap"))
      .onComplete {
        case Success((r, rekap)) =>
          el("d-petani").textContent    = r.jumlahPetani.toString
          el("d-batch").textContent     = r.jumlahBatch.toString
          el("d-belum").textContent     = r.belumDigrading.toString
          el("d-stok").textContent      = Format.kg(r.totalStokKg)
          el("d-pembelian").textContent = Format.rupiah(r.totalPembelian)
          el("btn-ke-grading").textContent =
            if r.belumDigrading > 0 then s"Proses ${r.belumDigrading} Batch Sekarang"
            else "Buka Modul Grading"
          el("d-rekap").innerHTML = HalamanStok.tabelRekap(
            rekap,
            "Belum ada stok kopi di gudang. Catat kiriman di menu Penerimaan Biji Kopi lalu tetapkan mutunya di menu Grading & Harga."
          )
        case Failure(e) =>
          el("d-petani").textContent    = "-"
          el("d-batch").textContent     = "-"
          el("d-belum").textContent     = "-"
          el("d-stok").textContent      = "-"
          el("d-pembelian").textContent = "-"
          el("d-rekap").innerHTML = tabel(
            headerRekap,
            Nil,
            "Ringkasan stok belum dapat ditampilkan karena koneksi ke server gagal."
          )
          pesan("pesan-dashboard", s"Gagal memuat ringkasan gudang (${e.getMessage}).", false, Some(() => muat()))
      }

  def pasang(): Unit =
    saatKlik(el("btn-muat-dashboard"))(_ => muat())
    saatKlik(el("btn-ke-grading"))(_ => Main.buka("grading"))
