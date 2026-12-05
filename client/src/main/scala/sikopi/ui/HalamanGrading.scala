package sikopi.ui

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.util.{Failure, Success}
import org.scalajs.dom
import sikopi.logic.*
import sikopi.model.*
import Dom.*

object HalamanGrading:

  private def tampilkanBelum(belum: List[BatchKopi]): Unit =
    el("tabel-belum").innerHTML = tabelHtml(
      List("ID Batch", "Tanggal", "Berat", "Perkiraan Grade", "Harga/kg", "Total", "Aksi"),
      belum.sortBy(_.idBatch).map { b =>
        val grade = Grading.tentukanGrade(b.fisik)
        val harga = Grading.rekomendasiHarga(AturanHarga.standar)(b.fisik)
        List(
          escape(b.idBatch),
          escape(b.tanggal),
          Format.kg(b.beratKg),
          badge(grade),
          Format.rupiah(harga),
          Format.rupiah(Grading.hitungTotalHarga(b.beratKg, harga)),
          s"""<button class="btn-proses" data-batch="${escape(b.idBatch)}">Proses</button>"""
        )
      }
    )
    semua(".btn-proses").foreach { tombol =>
      saatKlik(tombol)(_ => proses(tombol.getAttribute("data-batch")))
    }

  private def tampilkanHasil(hasil: List[HasilGrading]): Unit =
    el("tabel-hasil").innerHTML = tabelHtml(
      List("ID Batch", "Grade", "Harga/kg", "Total Harga", "Status Stok"),
      hasil.sortBy(_.idBatch).reverse.map { h =>
        List(
          escape(h.idBatch),
          badge(h.grade),
          Format.rupiah(h.hargaPerKg),
          Format.rupiah(h.totalHarga),
          if h.grade == Grade.Ditolak then "Tidak masuk stok" else "Masuk stok"
        )
      }
    )

  private def tampilkanAturan(): Unit =
    el("tabel-aturan").innerHTML = tabelHtml(
      List("Grade", "Harga per kg"),
      Grade.values.toList.map { g =>
        List(badge(g), Format.rupiah(Grading.tentukanHarga(AturanHarga.standar)(g)))
      }
    )

  private def proses(idBatch: String): Unit =
    if dom.window.confirm(s"Proses grading untuk batch $idBatch? Hasil tidak bisa diubah.") then
      Api.postKosong[HasilGrading](s"/api/grading/$idBatch").onComplete {
        case Success(h) =>
          pesan("pesan-grading",
            s"Batch ${h.idBatch}: ${Format.labelGrade(h.grade)}, ${Format.rupiah(h.hargaPerKg)}/kg, total ${Format.rupiah(h.totalHarga)}.",
            true)
          muat()
        case Failure(e) =>
          pesan("pesan-grading", e.getMessage, false)
      }

  def muat(): Unit =
    Api.get[List[BatchKopi]]("/api/batch/belum-digrading")
      .zip(Api.get[List[HasilGrading]]("/api/grading"))
      .onComplete {
        case Success((belum, hasil)) =>
          tampilkanBelum(belum)
          tampilkanHasil(hasil)
        case Failure(e) =>
          pesan("pesan-grading", e.getMessage, false)
      }

  def pasang(): Unit =
    tampilkanAturan()