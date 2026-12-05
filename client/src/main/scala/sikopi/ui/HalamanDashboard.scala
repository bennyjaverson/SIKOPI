package sikopi.ui

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.util.{Failure, Success}
import sikopi.logic.Format
import sikopi.model.*
import Dom.*

object HalamanDashboard:

  def muat(): Unit =
    Api.get[Ringkasan]("/api/ringkasan")
      .zip(Api.get[RekapStok]("/api/stok/rekap"))
      .onComplete {
        case Success((r, rekap)) =>
          el("d-petani").textContent    = r.jumlahPetani.toString
          el("d-batch").textContent     = r.jumlahBatch.toString
          el("d-belum").textContent     = r.belumDigrading.toString
          el("d-stok").textContent      = Format.kg(r.totalStokKg)
          el("d-pembelian").textContent = Format.rupiah(r.totalPembelian)
          el("d-rekap").innerHTML       = HalamanStok.tabelRekap(rekap)
        case Failure(e) =>
          el("d-rekap").innerHTML = tabel(List("Gagal memuat"), List(List(e.getMessage)))
      }