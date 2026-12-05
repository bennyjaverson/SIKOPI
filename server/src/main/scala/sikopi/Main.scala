package sikopi

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}
import sikopi.logic.*
import sikopi.model.*
import sikopi.storage.JsonStore
import upickle.default.*

object Main extends cask.MainRoutes:
  override def port: Int = 8080

  private val staticDir: String =
    if Files.isDirectory(Paths.get("static")) then "static" else "server/static"

  // ---------- helper ----------
  private def json[A: Writer](a: A, status: Int = 200): cask.Response[String] =
    cask.Response(
      write(a),
      statusCode = status,
      headers = Seq("Content-Type" -> "application/json; charset=utf-8")
    )

  private def hasil[A: Writer](e: Either[String, A]): cask.Response[String] = e match
    case Right(a)    => json(a)
    case Left(pesan) => json(Map("error" -> pesan), 400)

  private def bacaBody[A: Reader](req: cask.Request): Either[String, A] =
    try Right(read[A](req.text()))
    catch case _: Exception => Left("Format data tidak valid")

  // ---------- halaman & file statis ----------
  @cask.get("/")
  def index(): cask.Response[String] =
    val html = Files.readString(Paths.get(staticDir, "index.html"), StandardCharsets.UTF_8)
    cask.Response(html, headers = Seq("Content-Type" -> "text/html; charset=utf-8"))

  @cask.staticFiles("/static")
  def staticFileRoutes(): String = staticDir

  // ---------- dashboard ----------
  @cask.get("/api/ringkasan")
  def ringkasan(): cask.Response[String] =
    json(Stok.ringkasan(JsonStore.muat()))

  // ---------- modul penerimaan ----------
  @cask.get("/api/petani")
  def daftarPetani(): cask.Response[String] =
    json(JsonStore.muat().petani)

  @cask.post("/api/petani")
  def tambahPetani(req: cask.Request): cask.Response[String] =
    val hasilTambah =
      for
        input  <- bacaBody[InputPetani](req)
        nama   <- Penerimaan.validasiNamaPetani(input.nama)
        petani <- JsonStore.ubah[Either[String, Petani]] { d =>
                    val p = Petani(Penerimaan.idBerikutnya("P", d.petani.map(_.idPetani)), nama)
                    (d.copy(petani = d.petani :+ p), Right(p))
                  }
      yield petani
    hasil(hasilTambah)

  @cask.get("/api/batch")
  def daftarBatch(): cask.Response[String] =
    json(JsonStore.muat().batch)

  @cask.get("/api/batch/belum-digrading")
  def batchBelumDigrading(): cask.Response[String] =
    val d = JsonStore.muat()
    json(Penerimaan.belumDigrading(d.batch, d.grading))

  @cask.post("/api/batch")
  def tambahBatch(req: cask.Request): cask.Response[String] =
    hasil(bacaBody[InputBatch](req).flatMap { input =>
      JsonStore.ubah[Either[String, BatchKopi]] { d =>
        val b = BatchKopi(
          idBatch  = Penerimaan.idBerikutnya("B", d.batch.map(_.idBatch)),
          idPetani = input.idPetani,
          tanggal  = input.tanggal.trim,
          beratKg  = input.beratKg,
          fisik    = input.fisik
        )
        Penerimaan.daftarKesalahan(b, d.petani.map(_.idPetani).toSet) match
          case Nil       => (d.copy(batch = d.batch :+ b), Right(b))
          case kesalahan => (d, Left(kesalahan.mkString("; ")))
      }
    })

  // ---------- modul grading & penetapan harga ----------
  @cask.get("/api/aturan-harga")
  def aturanHarga(): cask.Response[String] =
    json(AturanHarga.standar)

  @cask.get("/api/grading")
  def daftarGrading(): cask.Response[String] =
    json(JsonStore.muat().grading)

  @cask.post("/api/grading/:idBatch")
  def prosesGrading(idBatch: String): cask.Response[String] =
    hasil(JsonStore.ubah[Either[String, HasilGrading]] { d =>
      d.batch.find(_.idBatch == idBatch) match
        case None =>
          (d, Left(s"Batch $idBatch tidak ditemukan"))
        case Some(_) if d.grading.exists(_.idBatch == idBatch) =>
          (d, Left(s"Batch $idBatch sudah digrading"))
        case Some(b) =>
          val h        = Grading.prosesGrading(AturanHarga.standar)(b)
          val stokBaru = Stok.catatStokMasuk(b, h).toList
          (d.copy(grading = d.grading :+ h, stok = d.stok ++ stokBaru), Right(h))
    })

  // ---------- modul manajemen stok ----------
  @cask.get("/api/stok")
  def daftarStok(): cask.Response[String] =
    json(JsonStore.muat().stok)

  @cask.get("/api/stok/rekap")
  def rekapStok(grade: String = "", dari: String = "", sampai: String = ""): cask.Response[String] =
    val d          = JsonStore.muat()
    val pilihGrade = Grade.values.find(_.toString == grade)
    val terpilih   = Stok.filterGrade(Stok.stokDalamPeriode(d.stok, d.batch, dari, sampai), pilihGrade)
    json(Stok.buatRekap(terpilih))

  JsonStore.pastikanAda()
  initialize()