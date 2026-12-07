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
    if Files.isDirectory(Paths.get("static")) then "static"
    else "server/static"

  private def json[A: Writer](data: A, status: Int = 200): cask.Response[String] =
    cask.Response(
      write(data),
      statusCode = status,
      headers = Seq("Content-Type" -> "application/json; charset=utf-8")
    )

  private def hasil[A: Writer](nilai: Either[String, A]): cask.Response[String] =
    nilai match
      case Right(data) => json(data)
      case Left(pesan) => json(Map("error" -> pesan), 400)

  private def bacaBody[A: Reader](req: cask.Request): Either[String, A] =
    try Right(read[A](req.text()))
    catch
      case e: ujson.ParseException      => Left(s"Format JSON tidak valid: ${e.getMessage}")
      case e: upickle.core.AbortException => Left(s"Field data tidak sesuai: ${e.getMessage}")
      case _: Exception                  => Left("Format data tidak valid")

  private def ubahState[A](f: DataSikopi => Either[String, (DataSikopi, A)]): Either[String, A] =
    JsonStore.ubah { d =>
      f(d) match
        case Left(err)        => (d, Left(err))
        case Right((baru, a)) => (baru, Right(a))
    }

  private def hapusState(f: DataSikopi => Either[String, DataSikopi]): Either[String, Map[String, Boolean]] =
    ubahState(d => f(d).map(baru => (baru, Map("terhapus" -> true))))

  // Halaman utama & file statis
  @cask.get("/")
  def index(): cask.Response[String] =
    val html = Files.readString(Paths.get(staticDir, "index.html"), StandardCharsets.UTF_8)
    cask.Response(html, headers = Seq("Content-Type" -> "text/html; charset=utf-8"))

  @cask.staticFiles("/static")
  def staticFileRoutes(): String = staticDir

  // Modul dashboard
  @cask.get("/api/ringkasan")
  def ringkasan(): cask.Response[String] =
    json(Stok.ringkasan(JsonStore.muat()))

  // Modul penerimaan
  @cask.get("/api/petani")
  def daftarPetani(): cask.Response[String] =
    json(JsonStore.muat().petani)

  @cask.post("/api/petani")
  def tambahPetani(req: cask.Request): cask.Response[String] =
    val respons = bacaBody[InputPetani](req) match
      case Left(err) => Left(err)
      case Right(input) =>
        Penerimaan.validasiNamaPetani(input.nama) match
          case Left(err) => Left(err)
          case Right(namaBersih) =>
            JsonStore.ubah[Either[String, Petani]] { d =>
              val idBaru     = Penerimaan.idBerikutnya("P", d.petani.map(p => p.idPetani))
              val petaniBaru = Petani(idBaru, namaBersih)
              val dataBaru   = d.copy(petani = d.petani :+ petaniBaru)
              (dataBaru, Right(petaniBaru))
            }
    hasil(respons)

  @cask.put("/api/petani/:idPetani")
  def ubahPetani(idPetani: String, req: cask.Request): cask.Response[String] =
    val respons = bacaBody[InputPetani](req).flatMap { input =>
      ubahState(d => Penerimaan.ubahNamaPetani(d, idPetani, input.nama))
    }
    hasil(respons)

  @cask.delete("/api/petani/:idPetani")
  def hapusPetani(idPetani: String): cask.Response[String] =
    hasil(hapusState(d => Penerimaan.hapusPetani(d, idPetani)))

  @cask.get("/api/batch")
  def daftarBatch(): cask.Response[String] =
    json(JsonStore.muat().batch)

  @cask.get("/api/batch/belum-digrading")
  def batchBelumDigrading(): cask.Response[String] =
    val d = JsonStore.muat()
    json(Penerimaan.belumDigrading(d.batch, d.grading))

  @cask.post("/api/batch")
  def tambahBatch(req: cask.Request): cask.Response[String] =
    val respons = bacaBody[InputBatch](req) match
      case Left(err) => Left(err)
      case Right(input) =>
        JsonStore.ubah[Either[String, BatchKopi]] { d =>
          val batchBaru = BatchKopi(
            idBatch  = Penerimaan.idBerikutnya("B", d.batch.map(b => b.idBatch)),
            idPetani = input.idPetani,
            tanggal  = input.tanggal.trim,
            beratKg  = input.beratKg,
            fisik    = input.fisik
          )
          val idPetaniTerdaftar = d.petani.map(p => p.idPetani).toSet
          if Penerimaan.validasiPenerimaan(batchBaru, idPetaniTerdaftar) then
            val dataBaru = d.copy(batch = d.batch :+ batchBaru)
            (dataBaru, Right(batchBaru))
          else
            val pesan = Penerimaan.daftarKesalahan(batchBaru, idPetaniTerdaftar).mkString("; ")
            (d, Left(pesan))
        }
    hasil(respons)

  @cask.put("/api/batch/:idBatch")
  def ubahBatch(idBatch: String, req: cask.Request): cask.Response[String] =
    val respons = bacaBody[InputBatch](req).flatMap { input =>
      ubahState(d => Penerimaan.ubahBatch(d, idBatch, input))
    }
    hasil(respons)

  @cask.delete("/api/batch/:idBatch")
  def hapusBatch(idBatch: String): cask.Response[String] =
    hasil(hapusState(d => Penerimaan.hapusBatch(d, idBatch)))

  // Modul grading & penetapan harga
  @cask.get("/api/aturan-harga")
  def aturanHarga(): cask.Response[String] =
    json(AturanHarga.standar)

  @cask.get("/api/grading")
  def daftarGrading(): cask.Response[String] =
    json(JsonStore.muat().grading)

  @cask.post("/api/grading/:idBatch")
  def prosesGrading(idBatch: String): cask.Response[String] =
    val respons = JsonStore.ubah[Either[String, HasilGrading]] { d =>
      val sudahAda = d.grading.exists(h => h.idBatch == idBatch)
      if sudahAda then
        (d, Left(s"Batch $idBatch sudah digrading"))
      else
        d.batch.find(b => b.idBatch == idBatch) match
          case None =>
            (d, Left(s"Batch $idBatch tidak ditemukan"))
          case Some(batch) =>
            val hasilGrading = Grading.prosesGrading(AturanHarga.standar)(batch)
            val tambahanStok = Stok.catatStokMasuk(batch, hasilGrading).toList
            val dataBaru = d.copy(
              grading = d.grading :+ hasilGrading,
              stok    = d.stok ++ tambahanStok
            )
            (dataBaru, Right(hasilGrading))
    }
    hasil(respons)

  // Modul manajemen stok
  @cask.get("/api/stok")
  def daftarStok(): cask.Response[String] =
    json(JsonStore.muat().stok)

  @cask.get("/api/stok/rekap")
  def rekapStok(grade: String = "", dari: String = "", sampai: String = ""): cask.Response[String] =
    val d          = JsonStore.muat()
    val pilihGrade = Grade.values.find(g => g.toString == grade)
    val stokPeriode = Stok.stokDalamPeriode(d.stok, d.batch, dari, sampai)
    val stokTerpilih = Stok.filterGrade(stokPeriode, pilihGrade)
    json(Stok.buatRekap(stokTerpilih))

  JsonStore.pastikanAda()
  initialize()
