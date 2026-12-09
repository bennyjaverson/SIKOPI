package sikopi.ui

import org.scalajs.dom

object Main:

  //first-class
  private val pemuatHalaman: Map[String, () => Unit] = Map(
    "dashboard"  -> (() => HalamanDashboard.muat()),
    "petani"     -> (() => HalamanPetani.muat()),
    "penerimaan" -> (() => HalamanPenerimaan.muat()),
    "grading"    -> (() => HalamanGrading.muat()),
    "stok"       -> (() => HalamanStok.muat())
  )

  private val menuInduk: Map[String, String] = Map(
    "petani-form"     -> "petani",
    "penerimaan-form" -> "penerimaan"
  )

  def buka(id: String): Unit = {
    val menuAktif = menuInduk.getOrElse(id, id)
    Dom.semua(".page").foreach { halaman =>
      halaman.classList.toggle("hidden", halaman.id != id)
    }
    Dom.semua("nav button[data-page]").foreach { tombol =>
      val aktif = tombol.getAttribute("data-page") == menuAktif
      tombol.classList.toggle("aktif", aktif)
      if aktif then tombol.setAttribute("aria-current", "page")
      else tombol.removeAttribute("aria-current")
    }
    pemuatHalaman.get(id).foreach(muat => muat())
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

    Dom.semua("nav button[data-page]").foreach { tombol =>
      Dom.saatKlik(tombol)(_ => buka(tombol.getAttribute("data-page")))
    }
    buka("dashboard")
  }
