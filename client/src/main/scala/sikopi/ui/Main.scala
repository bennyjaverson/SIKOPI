package sikopi.ui

import org.scalajs.dom

object Main:

  // First-class function: setiap nama halaman dipetakan ke fungsi pemuatnya
  private val pemuatHalaman: Map[String, () => Unit] = Map(
    "dashboard"  -> (() => HalamanDashboard.muat()),
    "penerimaan" -> (() => HalamanPenerimaan.muat()),
    "grading"    -> (() => HalamanGrading.muat()),
    "stok"       -> (() => HalamanStok.muat())
  )

  def buka(id: String): Unit = {
    Dom.semua(".page").foreach { halaman =>
      halaman.classList.toggle("hidden", halaman.id != id)
    }
    Dom.semua("nav button[data-page]").foreach { tombol =>
      val aktif = tombol.getAttribute("data-page") == id
      tombol.classList.toggle("aktif", aktif)
      if aktif then tombol.setAttribute("aria-current", "page")
      else tombol.removeAttribute("aria-current")
    }
    pemuatHalaman.get(id).foreach(muat => muat())
  }

  def main(args: Array[String]): Unit = {
    dom.document.documentElement.removeAttribute("data-theme")
    HalamanDashboard.pasang()
    HalamanPenerimaan.pasang()
    HalamanGrading.pasang()
    HalamanStok.pasang()

    Dom.semua("nav button[data-page]").foreach { tombol =>
      Dom.saatKlik(tombol)(_ => buka(tombol.getAttribute("data-page")))
    }
    buka("dashboard")
  }
