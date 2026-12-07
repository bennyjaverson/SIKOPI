package sikopi.ui

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js
import scala.util.{Failure, Success}
import org.scalajs.dom
import sikopi.logic.*
import sikopi.model.*
import Dom.*

object HalamanGrading:

  private val headerBelum  = List("ID Batch", "Tanggal", "Berat", "Perkiraan Mutu", "Harga/kg", "Estimasi Total", "Tindakan")
  private val headerHasil  = List("ID Batch", "Mutu", "Harga/kg", "Total Harga", "Status Gudang")
  private val headerAturan = List("Kelas Mutu", "Syarat SNI 01-2907-2008", "Harga Beli/kg")

  private var petaBatchMenunggu: Map[String, BatchKopi] = Map.empty
  private var batchMenungguKonfirmasi: Option[String] = None
  private var pemicuTerakhir: Option[dom.html.Element] = None

  private def syaratSni(g: Grade): String = g match
    case Grade.Mutu1   => "Cacat maks. 11, air <= 12,5%, kotoran <= 0,5%"
    case Grade.Mutu2   => "Cacat 11,25 - 25"
    case Grade.Mutu3   => "Cacat 25,25 - 44"
    case Grade.Mutu4a  => "Cacat 44,25 - 60"
    case Grade.Mutu4b  => "Cacat 60,25 - 80"
    case Grade.Mutu5   => "Cacat 80,25 - 150"
    case Grade.Mutu6   => "Cacat 150,25 - 225"
    case Grade.Ditolak => "Cacat > 225, air > 12,5%, atau kotoran > 0,5%"

  private def dialogEl(): js.Dynamic =
    dom.document.getElementById("dialog-grading").asInstanceOf[js.Dynamic]

  private def bukaDialog(b: BatchKopi, tombolPemicu: dom.html.Element): Unit =
    val grade = Grading.tentukanGrade(b.fisik)
    val harga = Grading.tentukanHarga(AturanHarga.standar)(grade)
    val total = Grading.hitungTotalHarga(b.beratKg, harga)
    batchMenungguKonfirmasi = Some(b.idBatch)
    pemicuTerakhir = Some(tombolPemicu)
    el("teks-dialog-grading").textContent =
      s"Batch ${b.idBatch} (${Format.kg(b.beratKg)}) akan ditetapkan sebagai ${Format.labelGrade(grade)} dengan harga ${Format.rupiah(harga)}/kg (total ${Format.rupiah(total)}). Keputusan grading bersifat permanen."
    dialogEl().showModal()

  private def tutupDialog(): Unit =
    val d = dialogEl()
    if d.open.asInstanceOf[Boolean] then d.close()
    batchMenungguKonfirmasi = None
    pemicuTerakhir.foreach(_.focus())
    pemicuTerakhir = None

  private def tampilkanBelum(belum: List[BatchKopi]): Unit =
    petaBatchMenunggu = belum.map(b => b.idBatch -> b).toMap
    el("tabel-belum").innerHTML = tabelHtml(
      headerBelum,
      belum.sortBy(_.idBatch).map { b =>
        val grade = Grading.tentukanGrade(b.fisik)
        val harga = Grading.tentukanHarga(AturanHarga.standar)(grade)
        List(
          s"""<span class="teks-mono">${escape(b.idBatch)}</span>""",
          s"""<span class="teks-mono">${escape(b.tanggal)}</span>""",
          s"""<span class="teks-mono">${escape(Format.kg(b.beratKg))}</span>""",
          badge(grade),
          s"""<span class="teks-mono">${escape(Format.rupiah(harga))}</span>""",
          s"""<span class="teks-mono">${escape(Format.rupiah(Grading.hitungTotalHarga(b.beratKg, harga)))}</span>""",
          s"""<button type="button" class="btn-proses" data-batch="${escape(b.idBatch)}" aria-label="Proses grading batch ${escape(b.idBatch)}">Proses</button>"""
        )
      },
      "Semua batch sudah selesai digrading. Tambah kiriman baru di menu Penerimaan Biji Kopi apabila ada barang masuk."
    )

  private def tampilkanHasil(hasil: List[HasilGrading]): Unit =
    el("tabel-hasil").innerHTML = tabelHtml(
      headerHasil,
      hasil.sortBy(_.idBatch).reverse.map { h =>
        List(
          s"""<span class="teks-mono">${escape(h.idBatch)}</span>""",
          badge(h.grade),
          s"""<span class="teks-mono">${escape(Format.rupiah(h.hargaPerKg))}</span>""",
          s"""<span class="teks-mono">${escape(Format.rupiah(h.totalHarga))}</span>""",
          if h.grade == Grade.Ditolak then "Ditolak (tidak masuk stok)" else "Tersimpan di stok"
        )
      },
      "Belum ada riwayat hasil grading. Klik tombol Proses pada tabel antrean di atas untuk menetapkan mutu batch."
    )

  private def tampilkanAturan(): Unit =
    el("tabel-aturan").innerHTML = tabelHtml(
      headerAturan,
      Grade.values.toList.map { g =>
        List(
          badge(g),
          escape(syaratSni(g)),
          s"""<span class="teks-mono">${escape(Format.rupiah(Grading.tentukanHarga(AturanHarga.standar)(g)))}</span>"""
        )
      }
    )

  private def eksekusiProses(): Unit =
    batchMenungguKonfirmasi.foreach { idBatch =>
      aturTombolKirim("btn-konfirmasi-grading", true, "Ya, Proses Grading", "Memproses...")
      Api.postKosong[HasilGrading](s"/api/grading/$idBatch").onComplete {
        case Success(h) =>
          aturTombolKirim("btn-konfirmasi-grading", false, "Ya, Proses Grading", "Memproses...")
          pemicuTerakhir = None
          tutupDialog()
          pesan(
            "pesan-grading",
            s"Batch ${h.idBatch} ditetapkan sebagai ${Format.labelGrade(h.grade)} (${Format.rupiah(h.hargaPerKg)}/kg, total ${Format.rupiah(h.totalHarga)}).",
            true
          )
          muat()
        case Failure(e) =>
          aturTombolKirim("btn-konfirmasi-grading", false, "Ya, Proses Grading", "Memproses...")
          tutupDialog()
          pesan("pesan-grading", e.getMessage, false)
      }
    }

  def muat(): Unit =
    el("tabel-belum").innerHTML = tabelMemuat(headerBelum, "Memuat antrean batch...")
    el("tabel-hasil").innerHTML = tabelMemuat(headerHasil, "Memuat riwayat grading...")

    Api.get[List[BatchKopi]]("/api/batch/belum-digrading")
      .zip(Api.get[List[HasilGrading]]("/api/grading"))
      .onComplete {
        case Success((belum, hasil)) =>
          tampilkanBelum(belum)
          tampilkanHasil(hasil)
        case Failure(e) =>
          petaBatchMenunggu = Map.empty
          el("tabel-belum").innerHTML = tabel(
            headerBelum,
            Nil,
            "Antrean batch gagal dimuat dari server. Klik Muat Ulang untuk mencoba lagi."
          )
          el("tabel-hasil").innerHTML = tabel(
            headerHasil,
            Nil,
            "Riwayat hasil grading gagal dimuat dari server. Klik Muat Ulang untuk mencoba lagi."
          )
          pesan("pesan-grading", s"Gagal memuat data grading (${e.getMessage}).", false, Some(() => muat()))
      }

  def pasang(): Unit =
    tampilkanAturan()
    saatKlikDelegasi("tabel-belum", ".btn-proses") { tombol =>
      val id = tombol.getAttribute("data-batch")
      petaBatchMenunggu.get(id).foreach(b => bukaDialog(b, tombol.asInstanceOf[dom.html.Element]))
    }
    saatKlik(el("btn-batal-grading"))(_ => tutupDialog())
    saatKlik(el("btn-konfirmasi-grading"))(_ => eksekusiProses())
    el("dialog-grading").addEventListener("close", (_: dom.Event) => {
      batchMenungguKonfirmasi = None
      pemicuTerakhir.foreach(_.focus())
      pemicuTerakhir = None
    })
