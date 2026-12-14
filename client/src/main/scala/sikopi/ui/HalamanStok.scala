package sikopi.ui

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js
import scala.util.{Failure, Success}
import org.scalajs.dom
import sikopi.logic.*
import sikopi.model.*
import Dom.*

object HalamanStok:

  private val headerDasbor = List("Grade", "Total Berat", "Persentase", "Proporsi")
  private val headerStok   = List("Grade", "Total Berat", "Persentase", "Jumlah Batch", "Detail")
  private val headerDetail = List(
    "ID Batch", "Tanggal", "Petani", "Berat", "Kadar Air", "Nilai Cacat", "Kotoran", "Ukuran", "Harga/kg", "Total Harga"
  )

  // Data pendukung untuk rincian batch di tabel rekap stok
  private var batchPerId: Map[String, BatchKopi]      = Map.empty
  private var namaPetani: Map[String, String]         = Map.empty
  private var gradingPerId: Map[String, HasilGrading] = Map.empty
  private var stokPerGradeAktif: Map[Grade, List[StokKopi]] = Map.empty
  private var pemicuDetail: Option[dom.html.Element] = None

  private def warnaGrade(g: Grade): String = g match
    case Grade.Mutu1   => "#2e7d32"
    case Grade.Mutu2   => "#3b2a20"
    case Grade.Mutu3   => "#9c6334"
    case Grade.Mutu4a  => "#d49b4b"
    case Grade.Mutu4b  => "#6c7a58"
    case Grade.Mutu5   => "#7a685d"
    case Grade.Mutu6   => "#b8a99a"
    case Grade.Ditolak => "#a31d1d"

  private def dataRekap(rekap: RekapStok): List[(Grade, Double, Double)] =
    Grade.values.toList.flatMap { g =>
      rekap.perGrade.get(g).map { berat =>
        val persen = if rekap.total > 0 then berat / rekap.total * 100 else 0.0
        (g, berat, persen)
      }
    }

  /** Tabel rekap dashboard dengan bar proporsi. */
  def tabelRekap(
    rekap: RekapStok,
    pesanKosong: String = "Tidak ada stok yang sesuai untuk ditampilkan."
  ): String =
    val baris = dataRekap(rekap).map { case (g, berat, persen) =>
      List(
        badge(g),
        s"""<span class="teks-mono">${escape(Format.kg(berat))}</span>""",
        s"""<span class="teks-mono">${escape(Format.persen(persen))}</span>""",
        s"""<div class="bar" role="img" aria-label="Proporsi ${escape(Format.labelGrade(g))} sebesar ${escape(Format.persen(persen))}"><span style="width:${Format.angka(persen)}%"></span></div>"""
      )
    }
    tabelHtml(headerDasbor, baris, pesanKosong)

  private def mono(teks: String): String =
    s"""<span class="teks-mono">${escape(teks)}</span>"""

  /** Tabel rincian batch yang membentuk stok satu kelas mutu. */
  private def tabelDetailBatch(stokGrade: List[StokKopi]): String =
    val baris = stokGrade.sortBy(_.idBatch).map { s =>
      val batch   = batchPerId.get(s.idBatch)
      val grading = gradingPerId.get(s.idBatch)
      val petani  = batch.map(b => namaPetani.getOrElse(b.idPetani, b.idPetani)).getOrElse("-")
      List(
        mono(s.idBatch),
        mono(batch.fold("-")(_.tanggal)),
        escape(petani),
        mono(Format.kg(s.beratKg)),
        mono(batch.fold("-")(b => Format.persen(b.fisik.kadarAir))),
        mono(batch.fold("-")(b => Format.angka(b.fisik.nilaiCacat))),
        mono(batch.fold("-")(b => Format.persen(b.fisik.kadarKotoran))),
        escape(batch.fold("-")(_.fisik.ukuran.toString)),
        mono(grading.fold("-")(h => Format.rupiah(h.hargaPerKg))),
        mono(grading.fold("-")(h => Format.rupiah(h.totalHarga)))
      )
    }
    s"""<div class="bungkus-tabel"><table class="tabel-detail">${tabelHtml(headerDetail, baris, "Tidak ada batch.")}</table></div>"""

  /** Tabel rekap halaman stok: tombol Lihat Detail membuka pop-up rincian batch per grade. */
  private def tabelRekapStok(rekap: RekapStok, pesanKosong: String): String =
    stokPerGradeAktif = rekap.detail.groupBy(_.grade)
    tabelHtml(
      headerStok,
      dataRekap(rekap).map { case (g, berat, persen) =>
        val label = Format.labelGrade(g)
        List(
          badge(g),
          mono(Format.kg(berat)),
          mono(Format.persen(persen)),
          mono(s"${stokPerGradeAktif.getOrElse(g, Nil).size} batch"),
          s"""<button type="button" class="tombol-sekunder tombol-kecil btn-detail-grade" data-grade="$g" aria-haspopup="dialog" aria-label="Lihat detail batch ${escape(label)}">Lihat Detail</button>"""
        )
      },
      pesanKosong
    )

  /** Buka pop-up berisi rincian seluruh batch pada satu kelas mutu. */
  private def bukaDetail(g: Grade, pemicu: dom.html.Element): Unit =
    val stokGrade  = stokPerGradeAktif.getOrElse(g, Nil)
    val totalBerat = Stok.totalStokRekursif(stokGrade)
    val totalBeli  = stokGrade.flatMap(s => gradingPerId.get(s.idBatch)).map(_.totalHarga).sum
    pemicuDetail = Some(pemicu)
    el("judul-dialog-detail").innerHTML = s"Rincian Batch ${badge(g)}"
    el("ringkasan-dialog-detail").innerHTML =
      s"""<span>${mono(s"${stokGrade.size} batch")}</span>
         |<span>${mono(Format.kg(totalBerat))}</span>
         |<span>Total pembelian ${mono(Format.rupiah(totalBeli))}</span>""".stripMargin
    el("isi-dialog-detail").innerHTML = tabelDetailBatch(stokGrade)
    el("dialog-detail-stok").asInstanceOf[js.Dynamic].showModal()

  private def tutupDetail(): Unit =
    val d = el("dialog-detail-stok").asInstanceOf[js.Dynamic]
    if d.open.asInstanceOf[Boolean] then d.close()

  /** Diagram donat SVG sederhana berdasarkan persentase berat tiap kelas mutu. */
  private def diagramDonut(rekap: RekapStok): String =
    val irisan = dataRekap(rekap).filter { case (_, berat, _) => berat > 0 }
    if rekap.total <= 0 || irisan.isEmpty then
      """<p class="petunjuk-panel">Belum ada data stok untuk divisualisasikan.</p>"""
    else
      // pathLength="100" membuat keliling = 100 agar nilai persen bisa dipakai langsung
      val posisiAwal = irisan.scanLeft(0.0)((acc, item) => acc + item._3)
      val segmen = irisan.zip(posisiAwal).map { case ((g, berat, persen), posisi) =>
        val label = Format.labelGrade(g)
        s"""<circle cx="21" cy="21" r="15" fill="none" stroke="${warnaGrade(g)}" stroke-width="6" pathLength="100" stroke-dasharray="$persen 100" stroke-dashoffset="${-posisi}" transform="rotate(-90 21 21)"><title>${escape(label)}: ${escape(Format.kg(berat))} (${escape(Format.persen(persen))})</title></circle>"""
      }.mkString

      val legenda = irisan.map { case (g, berat, persen) =>
        s"""<li>
           |  <span class="kotak-warna" style="background:${warnaGrade(g)}" aria-hidden="true"></span>
           |  <span class="nama-legenda">${escape(Format.labelGrade(g))}</span>
           |  <span class="nilai-legenda teks-mono">${escape(Format.kg(berat))} (${escape(Format.persen(persen))})</span>
           |</li>""".stripMargin
      }.mkString

      s"""<div class="wadah-donut">
         |  <div class="bingkai-donut">
         |    <svg class="svg-donut" viewBox="0 0 42 42" role="img" aria-label="Diagram proporsi stok kopi per kelas mutu">
         |      <circle cx="21" cy="21" r="15" fill="none" stroke="var(--permukaan-aksen)" stroke-width="6"></circle>
         |      $segmen
         |    </svg>
         |    <div class="tengah-donut">
         |      <span>Total Stok</span>
         |      <strong class="teks-mono">${escape(Format.kg(rekap.total))}</strong>
         |    </div>
         |  </div>
         |  <ul class="legenda-donut">$legenda</ul>
         |</div>""".stripMargin

  private def sedangDifilter(): Boolean =
    List("f-grade", "f-dari", "f-sampai").exists(id => nilai(id).trim.nonEmpty)

  private def tampilkan(rekap: RekapStok): Unit =
    val kosongMsg =
      if sedangDifilter() then
        "Tidak ada stok kopi yang cocok dengan filter mutu atau rentang tanggal ini. Klik Reset Filter untuk menampilkan seluruh stok."
      else
        "Gudang belum memiliki stok masuk. Proses grading batch kopi terlebih dahulu di menu Grading & Harga."

    el("total-stok").textContent = Format.kg(rekap.total)
    el("tabel-rekap").innerHTML  = tabelRekapStok(rekap, kosongMsg)
    el("diagram-stok").innerHTML = diagramDonut(rekap)

  def muat(): Unit =
    el("tabel-rekap").innerHTML  = tabel(headerStok, Nil, "Memuat rekapitulasi stok...")
    el("diagram-stok").innerHTML = """<p class="petunjuk-panel">Memuat diagram proporsi...</p>"""

    //chaining
    val query = List("grade" -> nilai("f-grade"), "dari" -> nilai("f-dari"), "sampai" -> nilai("f-sampai"))
      .filter { case (_, v) => v.nonEmpty }
      .map { case (k, v) => s"$k=${js.URIUtils.encodeURIComponent(v)}" }
      .mkString("&")
    val url = if query.isEmpty then "/api/stok/rekap" else s"/api/stok/rekap?$query"

    Api.get[RekapStok](url)
      .zip(Api.get[List[BatchKopi]]("/api/batch"))
      .zip(Api.get[List[Petani]]("/api/petani"))
      .zip(Api.get[List[HasilGrading]]("/api/grading"))
      .onComplete {
        case Success((((rekap, batch), petani), grading)) =>
          batchPerId   = batch.map(b => b.idBatch -> b).toMap
          namaPetani   = petani.map(p => p.idPetani -> p.nama).toMap
          gradingPerId = grading.map(h => h.idBatch -> h).toMap
          tampilkan(rekap)
          pesan("pesan-stok", "", true)
        case Failure(e) =>
          el("total-stok").textContent  = "-"
          el("tabel-rekap").innerHTML  = tabel(
            headerStok,
            Nil,
            "Rekapitulasi stok gagal dimuat dari server. Klik Muat Ulang untuk mencoba lagi."
          )
          el("diagram-stok").innerHTML = """<p class="petunjuk-panel">Diagram tidak dapat ditampilkan karena data gagal dimuat.</p>"""
          pesan("pesan-stok", s"Gagal memuat data stok (${e.getMessage}).", false, Some(() => muat()))
      }

  private def resetFilter(): Unit =
    setNilai("f-grade", "")
    setNilai("f-dari", "")
    setNilai("f-sampai", "")
    muat()

  def pasang(): Unit =
    el("f-grade").innerHTML =
      ("""<option value="">Semua kelas mutu</option>""" ::
        Grade.values.toList.filter(_ != Grade.Ditolak).map(g =>
          s"""<option value="$g">${Format.labelGrade(g)}</option>""")).mkString
    saatSubmit("form-filter")(() => muat())
    saatKlik(el("btn-reset-filter"))(_ => resetFilter())

    // Pop-up rincian batch per kelas mutu
    saatKlikDelegasi("tabel-rekap", ".btn-detail-grade") { tombol =>
      Grade.values.find(_.toString == tombol.getAttribute("data-grade")).foreach { g =>
        bukaDetail(g, tombol.asInstanceOf[dom.html.Element])
      }
    }
    saatKlik(el("btn-tutup-detail"))(_ => tutupDetail())
    val dialog = el("dialog-detail-stok")
    // Klik di area gelap di luar kotak pop-up juga menutup
    dialog.addEventListener("click", (ev: dom.Event) => if ev.target == dialog then tutupDetail())
    // Setelah tertutup (tombol, Esc, atau klik luar), fokus kembali ke tombol pemicu
    dialog.addEventListener("close", (_: dom.Event) => {
      pemicuDetail.foreach(_.focus())
      pemicuDetail = None
    })
