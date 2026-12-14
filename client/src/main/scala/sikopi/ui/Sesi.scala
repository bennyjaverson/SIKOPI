package sikopi.ui

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.util.{Failure, Success}
import org.scalajs.dom
import sikopi.model.*
import Dom.*

/** Login, logout, dan penyesuaian tampilan sesuai peran (Pengepul / Tamu). */
object Sesi:

  private var peranAktif: Option[Peran] = None

  def peran: Option[Peran] = peranAktif

  def kodePeran(p: Peran): String = p match
    case Peran.Pengepul => "pengepul"
    case Peran.Tamu     => "tamu"

  def halamanAwal(p: Peran): String = p match
    case Peran.Pengepul => "dashboard"
    case Peran.Tamu     => "tamu-harga"

  /** Halaman (section.page) boleh dibuka oleh peran aktif? */
  def bolehBuka(idHalaman: String): Boolean =
    peranAktif.exists { p =>
      Option(dom.document.getElementById(idHalaman))
        .flatMap(e => Option(e.getAttribute("data-peran")))
        .contains(kodePeran(p))
    }

  private def terapkan(info: InfoSesi): Unit =
    peranAktif = Some(info.peran)
    val kode = kodePeran(info.peran)
    val body = dom.document.body
    body.classList.remove("memeriksa-sesi")
    body.classList.remove("belum-login")
    body.classList.toggle("peran-pengepul", info.peran == Peran.Pengepul)
    body.classList.toggle("peran-tamu", info.peran == Peran.Tamu)
    semua("nav button[data-peran]").foreach { tombol =>
      tombol.classList.toggle("hidden", tombol.getAttribute("data-peran") != kode)
    }
    el("nama-sesi").textContent = info.nama
    el("logo-sub").textContent =
      if info.peran == Peran.Pengepul then "Gudang Pengepul Kopi" else "Info Harga & Mutu untuk Petani"
    Main.buka(halamanAwal(info.peran))
    el("konten-utama").focus()

  def tampilkanLogin(pesanInfo: Option[String] = None): Unit =
    peranAktif = None
    val body = dom.document.body
    body.classList.remove("memeriksa-sesi")
    body.classList.add("belum-login")
    body.classList.remove("peran-pengepul")
    body.classList.remove("peran-tamu")
    setNilai("in-password", "")
    pesanInfo match
      case Some(t) => pesan("pesan-login", t, false)
      case None    => pesan("pesan-login", "", true)
    el("in-username").focus()

  private def masukPengepul(): Unit =
    val user = nilai("in-username").trim
    val pass = nilai("in-password")
    if user.isEmpty || pass.isEmpty then
      pesan("pesan-login", "Username dan password wajib diisi.", false)
    else
      aturTombolKirim("btn-login", true, "Masuk", "Memeriksa...")
      Api.post[InputLogin, InfoSesi]("/api/login", InputLogin(user, pass)).onComplete { hasil =>
        aturTombolKirim("btn-login", false, "Masuk", "Memeriksa...")
        hasil match
          case Success(info) =>
            setNilai("in-password", "")
            pesan("pesan-login", "", true)
            terapkan(info)
          case Failure(e) =>
            setNilai("in-password", "")
            pesan("pesan-login", e.getMessage, false)
            el("in-password").focus()
      }

  private def masukTamu(): Unit =
    aturTombolKirim("btn-login-tamu", true, "Masuk sebagai Petani / Tamu", "Membuka...")
    Api.postKosong[InfoSesi]("/api/login/tamu").onComplete { hasil =>
      aturTombolKirim("btn-login-tamu", false, "Masuk sebagai Petani / Tamu", "Membuka...")
      hasil match
        case Success(info) =>
          pesan("pesan-login", "", true)
          terapkan(info)
        case Failure(e) =>
          pesan("pesan-login", e.getMessage, false)
    }

  private def keluar(): Unit =
    Api.postKosong[Map[String, Boolean]]("/api/logout").onComplete { _ =>
      tampilkanLogin()
    }

  /** Cek sesi yang masih tersimpan di cookie saat halaman dibuka. */
  def mulai(): Unit =
    Api.get[InfoSesi]("/api/me").onComplete {
      case Success(info) => terapkan(info)
      case Failure(_)    => tampilkanLogin()
    }

  def pasang(): Unit =
    // Sesi habis di tengah pemakaian: kembali ke layar login
    Api.saatTidakTerautentikasi = () =>
      if peranAktif.isDefined then
        tampilkanLogin(Some("Sesi Anda sudah berakhir. Silakan masuk kembali."))

    saatSubmit("form-login")(() => masukPengepul())
    saatKlik(el("btn-login-tamu"))(_ => masukTamu())
    saatKlik(el("btn-logout"))(_ => keluar())
