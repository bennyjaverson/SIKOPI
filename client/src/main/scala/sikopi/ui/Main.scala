package sikopi.ui

object Main:

  /** First-class function: tiap halaman dipetakan ke fungsi pemuatnya. */
  private val pemuatHalaman: Map[String, () => Unit] = Map(
    "dashboard"  -> (() => HalamanDashboard.muat()),
    "penerimaan" -> (() => HalamanPenerimaan.muat()),
    "grading"    -> (() => HalamanGrading.muat()),
    "stok"       -> (() => HalamanStok.muat())
  )

  private def buka(id: String): Unit =
    Dom.semua(".page").foreach(p => p.classList.toggle("hidden", p.id != id))
    Dom.semua("nav button[data-page]").foreach(b =>
      b.classList.toggle("aktif", b.getAttribute("data-page") == id))
    pemuatHalaman.get(id).foreach(muat => muat())

  def main(args: Array[String]): Unit =
    HalamanPenerimaan.pasang()
    HalamanGrading.pasang()
    HalamanStok.pasang()

    Dom.semua("nav button[data-page]").foreach { tombol =>
      Dom.saatKlik(tombol)(_ => buka(tombol.getAttribute("data-page")))
    }
    buka("dashboard")