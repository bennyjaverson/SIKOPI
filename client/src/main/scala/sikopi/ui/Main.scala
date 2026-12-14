package sikopi.ui

import org.scalajs.dom

object Main:

  //first-class
  private val pemuatHalaman: Map[String, () => Unit] = Map(
    "dashboard"     -> (() => HalamanDashboard.muat()),
    "petani"        -> (() => HalamanPetani.muat()),
    "penerimaan"    -> (() => HalamanPenerimaan.muat()),
    "grading"       -> (() => HalamanGrading.muat()),
    "stok"          -> (() => HalamanStok.muat())
  )

  private val menuInduk: Map[String, String] = Map(
    "petani-form"     -> "petani",
    "penerimaan-form" -> "penerimaan"
  )

  def buka(id: String): Unit = {
    // Halaman di luar hak akses peran aktif dialihkan ke halaman awal peran tersebut
    val tujuan =
      if Sesi.bolehBuka(id) then Some(id)
      else Sesi.peran.map(Sesi.halamanAwal)
    tujuan.foreach { idTujuan =>
      val menuAktif = menuInduk.getOrElse(idTujuan, idTujuan)
      Dom.semua(".page").foreach { halaman =>
        halaman.classList.toggle("hidden", halaman.id != idTujuan)
      }
      Dom.semua("nav button[data-page]").foreach { tombol =>
        val aktif = tombol.getAttribute("data-page") == menuAktif
        tombol.classList.toggle("aktif", aktif)
        if aktif then tombol.setAttribute("aria-current", "page")
        else tombol.removeAttribute("aria-current")
      }
      pemuatHalaman.get(idTujuan).foreach(muat => muat())
    }
  }

  def main(args: Array[String]): Unit = {
    dom.document.documentElement.removeAttribute("data-theme")
    DialogHapus.pasang()
    DialogGrading.pasang()
    HalamanDashboard.pasang()
    HalamanPetani.pasang()
    HalamanPenerimaan.pasang()
    HalamanGrading.pasang()
    HalamanStok.pasang()
    HalamanTamu.pasang()
    Sesi.pasang()

    Dom.semua("nav button[data-page]").foreach { tombol =>
      Dom.saatKlik(tombol)(_ => buka(tombol.getAttribute("data-page")))
    }
    Sesi.mulai()
  }
