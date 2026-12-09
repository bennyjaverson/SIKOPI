package sikopi.ui

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.util.{Failure, Success}
import sikopi.logic.Format
import sikopi.model.*
import Dom.*

object HalamanDashboard:

  private val headerRekap = List("Grade", "Total Berat", "Persentase", "Proporsi")

  private def isiRingkasan(
    petani: String,
    batch: String,
    belum: String,
    stok: String,
    pembelian: String
  ): Unit =
    el("d-petani").textContent    = petani
    el("d-batch").textContent     = batch
    el("d-belum").textContent     = belum
    el("d-stok").textContent      = stok
    el("d-pembelian").textContent = pembelian

  def muat(): Unit =
    pesan("pesan-dashboard", "", true)
    isiRingkasan("...", "...", "...", "Memuat...", "Memuat...")
    el("d-rekap").innerHTML = tabel(headerRekap, Nil, "Memuat ringkasan gudang...")

    Api.get[Ringkasan]("/api/ringkasan")
      .zip(Api.get[RekapStok]("/api/stok/rekap"))
      .onComplete {
        case Success((r, rekap)) =>
          isiRingkasan(
            r.jumlahPetani.toString,
            r.jumlahBatch.toString,
            r.belumDigrading.toString,
            Format.kg(r.totalStokKg),
            Format.rupiah(r.totalPembelian)
          )
          el("btn-ke-grading").textContent =
            if r.belumDigrading > 0 then s"Proses ${r.belumDigrading} Batch Sekarang"
            else "Buka Modul Grading"
          el("d-rekap").innerHTML = HalamanStok.tabelRekap(
            rekap,
            "Belum ada stok kopi di gudang. Catat kiriman di menu Penerimaan Biji Kopi lalu tetapkan mutunya di menu Grading & Harga."
          )
        case Failure(e) =>
          isiRingkasan("-", "-", "-", "-", "-")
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
