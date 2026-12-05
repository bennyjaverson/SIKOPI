package sikopi.ui

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.util.{Failure, Success}
import org.scalajs.dom
import sikopi.logic.*
import sikopi.model.*
import Dom.*

object HalamanPenerimaan:

  private val idInputFisik = List("in-berat", "in-air", "in-cacat", "in-kotoran", "in-ukuran")

  private def bacaUkuran(): UkuranBiji =
    UkuranBiji.values.find(_.toString == nilai("in-ukuran")).getOrElse(UkuranBiji.Sedang)

  private def bacaFisik(): ParameterFisik =
    ParameterFisik(angka("in-air"), angka("in-cacat"), angka("in-kotoran"), bacaUkuran())

  /** Preview grade & harga dihitung di browser dengan logika shared — tanpa request ke server. */
  private def perbaruiPreview(): Unit =
    val belumLengkap = List("in-air", "in-cacat", "in-kotoran").exists(id => nilai(id).trim.isEmpty)
    el("preview").innerHTML =
      if belumLengkap then "Isi parameter fisik untuk melihat perkiraan grade dan harga."
      else
        val f     = bacaFisik()
        val grade = Grading.tentukanGrade(f)
        val harga = Grading.rekomendasiHarga(AturanHarga.standar)(f)
        val total = Grading.hitungTotalHarga(angka("in-berat"), harga)
        s"Perkiraan: ${badge(grade)} · ${Format.rupiah(harga)}/kg · total <b>${Format.rupiah(total)}</b>"

  private def isiPilihanPetani(petani: List[Petani]): Unit =
    el("in-petani").innerHTML =
      if petani.isEmpty then """<option value="">— tambah petani dulu —</option>"""
      else petani.map(p => s"""<option value="${escape(p.idPetani)}">${escape(p.idPetani)} — ${escape(p.nama)}</option>""").mkString

  private def tampilkanPetani(petani: List[Petani]): Unit =
    el("tabel-petani").innerHTML =
      tabel(List("ID Petani", "Nama"), petani.map(p => List(p.idPetani, p.nama)))

  private def tampilkanBatch(petani: List[Petani], batch: List[BatchKopi]): Unit =
    val namaPetani = petani.map(p => p.idPetani -> p.nama).toMap
    el("tabel-batch").innerHTML = tabel(
      List("ID Batch", "Petani", "Tanggal", "Berat", "Kadar Air", "Nilai Cacat", "Kotoran", "Ukuran"),
      batch.sortBy(_.idBatch).reverse.map { b =>
        List(
          b.idBatch,
          namaPetani.getOrElse(b.idPetani, b.idPetani),
          b.tanggal,
          Format.kg(b.beratKg),
          Format.persen(b.fisik.kadarAir),
          Format.angka(b.fisik.nilaiCacat),
          Format.persen(b.fisik.kadarKotoran),
          b.fisik.ukuran.toString
        )
      }
    )

  def muat(): Unit =
    Api.get[List[Petani]]("/api/petani")
      .zip(Api.get[List[BatchKopi]]("/api/batch"))
      .onComplete {
        case Success((petani, batch)) =>
          isiPilihanPetani(petani)
          tampilkanPetani(petani)
          tampilkanBatch(petani, batch)
        case Failure(e) =>
          pesan("pesan-penerimaan", e.getMessage, false)
      }

  private def kirimPetani(): Unit =
    Api.post[InputPetani, Petani]("/api/petani", InputPetani(nilai("in-nama-petani")))
      .onComplete {
        case Success(p) =>
          pesan("pesan-penerimaan", s"Petani ${p.nama} tersimpan dengan ID ${p.idPetani}.", true)
          setNilai("in-nama-petani", "")
          muat()
        case Failure(e) =>
          pesan("pesan-penerimaan", e.getMessage, false)
      }

  private def kirimBatch(): Unit =
    val input = InputBatch(nilai("in-petani"), nilai("in-tanggal"), angka("in-berat"), bacaFisik())
    Api.post[InputBatch, BatchKopi]("/api/batch", input)
      .onComplete {
        case Success(b) =>
          pesan("pesan-penerimaan", s"Batch ${b.idBatch} tersimpan. Lanjutkan ke menu Grading & Harga.", true)
          el("form-batch").asInstanceOf[dom.html.Form].reset()
          setNilai("in-tanggal", hariIni())
          perbaruiPreview()
          muat()
        case Failure(e) =>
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