package sikopi

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}
import sikopi.auth.*
import sikopi.logic.*
import sikopi.model.*
import sikopi.storage.JsonStore
import upickle.default.*

object Main extends cask.MainRoutes:
  override def port: Int = 8080

  private val staticDir: String =
    if Files.isDirectory(Paths.get("static")) then "static"
    else "server/static"

  // ---------- autentikasi ----------
  private val namaCookie    = "sikopi_sesi"
  private val durasiSesiMs  = 8L * 60 * 60 * 1000 // 8 jam
  private val akunPengepul  = AkunPengepul.dariEnv()
  private val sesi          = new PenyimpanSesi(durasiSesiMs)
  private val pembatasLogin = new PembatasLogin(maksGagal = 5, jendelaMs = 5L * 60 * 1000)

  private val hanyaPengepul: Set[Peran] = Set(Peran.Pengepul)
  private val semuaPeran: Set[Peran]    = Peran.values.toSet

  private def namaTampilan(p: Peran): String = p match
    case Peran.Pengepul => "Pengepul"
    case Peran.Tamu     => "Petani / Tamu"

  private def tokenDari(req: cask.Request): Option[String] =
    Option(req.exchange.getRequestHeaders.getFirst("Cookie")).toList
      .flatMap(_.split(';').toList)
      .map(_.trim)
      .collectFirst { case c if c.startsWith(s"$namaCookie=") => c.drop(namaCookie.length + 1) }
      .filter(_.nonEmpty)

  private def peranDari(req: cask.Request): Option[Peran] =
    tokenDari(req).flatMap(sesi.cek)

  private def cookieSesi(token: String, maxAgeDetik: Long): (String, String) =
    "Set-Cookie" -> s"$namaCookie=$token; Path=/; HttpOnly; SameSite=Strict; Max-Age=$maxAgeDetik"

  /** Jalankan aksi hanya jika peran pengguna termasuk yang diizinkan. */
  private def dengan(req: cask.Request, diizinkan: Set[Peran])(aksi: => cask.Response[String]): cask.Response[String] =
    Akses.periksa(peranDari(req), diizinkan) match
      case None                  => aksi
      case Some((status, pesan)) => json(Map("error" -> pesan), status)

  private def pengepul(req: cask.Request)(aksi: => cask.Response[String]): cask.Response[String] =
    dengan(req, hanyaPengepul)(aksi)

  // ---------- helper respons ----------
  private def json[A: Writer](data: A, status: Int = 200, headerTambahan: Seq[(String, String)] = Nil): cask.Response[String] =
    cask.Response(
      write(data),
      statusCode = status,
      headers = Seq("Content-Type" -> "application/json; charset=utf-8", "Cache-Control" -> "no-store") ++ headerTambahan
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

  private def simpanBody[B: Reader, A: Writer](
    req: cask.Request
  )(f: (DataSikopi, B) => Either[String, (DataSikopi, A)]): cask.Response[String] =
    hasil(bacaBody[B](req).flatMap(input => ubahState(d => f(d, input))))

  private def hapusState(f: DataSikopi => Either[String, DataSikopi]): cask.Response[String] =
    hasil(ubahState(d => f(d).map(baru => (baru, Map("terhapus" -> true)))))

  // Halaman utama & file statis
  @cask.get("/")
  def index(): cask.Response[String] =
    val html = Files.readString(Paths.get(staticDir, "index.html"), StandardCharsets.UTF_8)
    cask.Response(html, headers = Seq("Content-Type" -> "text/html; charset=utf-8"))

  @cask.staticFiles("/static")
  def staticFileRoutes(): String = staticDir

  // Modul login
  @cask.post("/api/login")
  def login(req: cask.Request): cask.Response[String] =
    if pembatasLogin.terkunci then
      json(Map("error" -> "Terlalu banyak percobaan login gagal. Coba lagi dalam beberapa menit."), 429)
    else
      bacaBody[InputLogin](req) match
        case Left(err) => json(Map("error" -> err), 400)
        case Right(in) if akunPengepul.verifikasi(in.username, in.password) =>
          pembatasLogin.reset()
          tokenDari(req).foreach(sesi.hapus)
          val token = sesi.buat(Peran.Pengepul)
          json(InfoSesi(Peran.Pengepul, namaTampilan(Peran.Pengepul)), headerTambahan = Seq(cookieSesi(token, durasiSesiMs / 1000)))
        case Right(_) =>
          pembatasLogin.catatGagal()
          json(Map("error" -> "Username atau password salah."), 401)

  @cask.post("/api/login/tamu")
  def loginTamu(req: cask.Request): cask.Response[String] =
    tokenDari(req).foreach(sesi.hapus)
    val token = sesi.buat(Peran.Tamu)
    json(InfoSesi(Peran.Tamu, namaTampilan(Peran.Tamu)), headerTambahan = Seq(cookieSesi(token, durasiSesiMs / 1000)))

  @cask.post("/api/logout")
  def logout(req: cask.Request): cask.Response[String] =
    tokenDari(req).foreach(sesi.hapus)
    json(Map("keluar" -> true), headerTambahan = Seq(cookieSesi("", 0)))

  @cask.get("/api/me")
  def sesiSaatIni(req: cask.Request): cask.Response[String] =
    dengan(req, semuaPeran) {
      val p = peranDari(req).getOrElse(Peran.Tamu)
      json(InfoSesi(p, namaTampilan(p)))
    }

  // Modul dashboard
  @cask.get("/api/ringkasan")
  def ringkasan(req: cask.Request): cask.Response[String] =
    pengepul(req)(json(Stok.ringkasan(JsonStore.muat())))

  // Modul petani & penerimaan
  @cask.get("/api/petani")
  def daftarPetani(req: cask.Request): cask.Response[String] =
    pengepul(req)(json(JsonStore.muat().petani))

  @cask.post("/api/petani")
  def tambahPetani(req: cask.Request): cask.Response[String] =
    pengepul(req) {
      simpanBody[InputPetani, Petani](req)((d, in) => Penerimaan.tambahPetani(d, in.nama))
    }

  @cask.put("/api/petani/:idPetani")
  def ubahPetani(idPetani: String, req: cask.Request): cask.Response[String] =
    pengepul(req) {
      simpanBody[InputPetani, Petani](req)((d, in) => Penerimaan.ubahNamaPetani(d, idPetani, in.nama))
    }

  @cask.delete("/api/petani/:idPetani")
  def hapusPetani(idPetani: String, req: cask.Request): cask.Response[String] =
    pengepul(req)(hapusState(d => Penerimaan.hapusPetani(d, idPetani)))

  @cask.get("/api/batch")
  def daftarBatch(req: cask.Request): cask.Response[String] =
    pengepul(req)(json(JsonStore.muat().batch))

  @cask.get("/api/batch/belum-digrading")
  def batchBelumDigrading(req: cask.Request): cask.Response[String] =
    pengepul(req) {
      val d = JsonStore.muat()
      json(Penerimaan.belumDigrading(d.batch, d.grading))
    }

  @cask.post("/api/batch")
  def tambahBatch(req: cask.Request): cask.Response[String] =
    pengepul(req)(simpanBody[InputBatch, BatchKopi](req)(Penerimaan.tambahBatch))

  @cask.put("/api/batch/:idBatch")
  def ubahBatch(idBatch: String, req: cask.Request): cask.Response[String] =
    pengepul(req) {
      simpanBody[InputBatch, BatchKopi](req)((d, in) => Penerimaan.ubahBatch(d, idBatch, in))
    }

  @cask.delete("/api/batch/:idBatch")
  def hapusBatch(idBatch: String, req: cask.Request): cask.Response[String] =
    pengepul(req)(hapusState(d => Penerimaan.hapusBatch(d, idBatch)))

  // Modul grading & penetapan harga
  @cask.get("/api/aturan-harga")
  def aturanHarga(req: cask.Request): cask.Response[String] =
    dengan(req, semuaPeran)(json(AturanHarga.standar))

  @cask.get("/api/grading")
  def daftarGrading(req: cask.Request): cask.Response[String] =
    pengepul(req)(json(JsonStore.muat().grading))

  @cask.post("/api/grading/:idBatch")
  def prosesGrading(idBatch: String, req: cask.Request): cask.Response[String] =
    pengepul(req) {
      hasil(ubahState(d => Grading.jalankanGrading(AturanHarga.standar, d, idBatch)))
    }

  // Modul manajemen stok
  @cask.get("/api/stok")
  def daftarStok(req: cask.Request): cask.Response[String] =
    pengepul(req)(json(JsonStore.muat().stok))

  @cask.get("/api/stok/rekap")
  def rekapStok(req: cask.Request, grade: String = "", dari: String = "", sampai: String = ""): cask.Response[String] =
    pengepul(req) {
      val d            = JsonStore.muat()
      val pilihGrade   = Grade.values.find(_.toString == grade)
      val stokPeriode  = Stok.stokDalamPeriode(d.stok, d.batch, dari, sampai)
      val stokTerpilih = Stok.filterGrade(stokPeriode, pilihGrade)
      json(Stok.buatRekap(stokTerpilih))
    }

  JsonStore.pastikanAda()
  initialize()
