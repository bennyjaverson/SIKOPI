package sikopi

import munit.FunSuite
import sikopi.logic.*
import sikopi.model.*
import upickle.default.{read, write}

class SikopiSuite extends FunSuite:

  private def fisik(cacat: Double, air: Double = 12.0, kotoran: Double = 0.2) =
    ParameterFisik(air, cacat, kotoran, UkuranBiji.Besar)

  private val aturan = AturanHarga.standar

  private val stokContoh = List(
    StokKopi("B003", Grade.Mutu2, 30),
    StokKopi("B001", Grade.Mutu1, 50),
    StokKopi("B002", Grade.Mutu2, 20)
  )

  // ---------- serialisasi ----------
  test("serialisasi DataSikopi dasar"):
    val awal = DataSikopi()
    assertEquals(read[DataSikopi](write(awal)), awal)

  test("serialisasi DataSikopi berisi data"):
    val data = DataSikopi(
      petani = List(Petani("P001", "Pak Slamet")),
      batch = List(BatchKopi("B001", "P001", "2026-12-05", 100, fisik(10))),
      stok = stokContoh
    )
    assertEquals(read[DataSikopi](write(data)), data)

  // ---------- penerimaan ----------
  test("validasiPenerimaan: data valid"):
    val b = BatchKopi("B001", "P001", "2026-12-05", 100, fisik(10))
    assert(Penerimaan.validasiPenerimaan(b, Set("P001")))

  test("validasiPenerimaan: petani tidak terdaftar dan berat 0"):
    val b = BatchKopi("B001", "P999", "2026-12-05", 0, fisik(10))
    assert(!Penerimaan.validasiPenerimaan(b, Set("P001")))
    assertEquals(Penerimaan.daftarKesalahan(b, Set("P001")).size, 2)

  test("idBerikutnya"):
    assertEquals(Penerimaan.idBerikutnya("B", Nil), "B001")
    assertEquals(Penerimaan.idBerikutnya("B", List("B001", "B009")), "B010")

  // ---------- grading ----------
  test("tentukanGrade: nilai batas setiap mutu"):
    val kasus = List(
      0.0 -> Grade.Mutu1, 11.0 -> Grade.Mutu1, 11.25 -> Grade.Mutu2,
      25.0 -> Grade.Mutu2, 26.0 -> Grade.Mutu3, 44.0 -> Grade.Mutu3,
      60.0 -> Grade.Mutu4a, 80.0 -> Grade.Mutu4b, 150.0 -> Grade.Mutu5,
      225.0 -> Grade.Mutu6, 225.5 -> Grade.Ditolak
    )
    kasus.foreach { case (cacat, harapan) =>
      assertEquals(Grading.tentukanGrade(fisik(cacat)), harapan, s"nilai cacat $cacat")
    }

  test("tentukanGrade: ditolak karena kadar air atau kotoran"):
    assertEquals(Grading.tentukanGrade(fisik(5, air = 12.6)), Grade.Ditolak)
    assertEquals(Grading.tentukanGrade(fisik(5, kotoran = 0.6)), Grade.Ditolak)
    assertEquals(Grading.tentukanGrade(fisik(5, air = 12.5)), Grade.Mutu1)

  test("composition sama dengan pemanggilan berurutan"):
    val f = fisik(30)
    assertEquals(
      Grading.rekomendasiHarga(aturan)(f),
      Grading.tentukanHarga(aturan)(Grading.tentukanGrade(f))
    )

  test("hitungTotalHarga"):
    assertEquals(Grading.hitungTotalHarga(12.5, 60000L), 750000L)
    assertEquals(Grading.hitungTotalHarga(0, 60000L), 0L)

  test("prosesGrading deterministik"):
    val b = BatchKopi("B001", "P001", "2026-12-05", 100, fisik(18))
    assertEquals(Grading.prosesGrading(aturan)(b), Grading.prosesGrading(aturan)(b))
    assertEquals(Grading.prosesGrading(aturan)(b).grade, Grade.Mutu2)

  // ---------- stok ----------
  test("catatStokMasuk: batch ditolak tidak masuk stok"):
    val b = BatchKopi("B001", "P001", "2026-12-05", 100, fisik(5, air = 14))
    val h = Grading.prosesGrading(aturan)(b)
    assertEquals(Stok.catatStokMasuk(b, h), None)

  test("olahStok (HOF) dengan ambilBerat (first-class function)"):
    assertEquals(Stok.olahStok(stokContoh, Stok.ambilBerat), List(30.0, 50.0, 20.0))
    assertEquals(Stok.olahStok(stokContoh, _.idBatch), List("B003", "B001", "B002"))

  test("beratPerGrade: filter → sortBy → map"):
    assertEquals(Stok.beratPerGrade(stokContoh, Grade.Mutu2), List(20.0, 30.0))

  test("totalStokRekursif: base case dan banyak data"):
    assertEqualsDouble(Stok.totalStokRekursif(Nil), 0.0, 1e-9)
    assertEqualsDouble(Stok.totalStokRekursif(stokContoh), 100.0, 1e-9)
    val banyak = List.tabulate(10000)(i => StokKopi(s"B$i", Grade.Mutu1, 1.0))
    assertEqualsDouble(Stok.totalStokRekursif(banyak), 10000.0, 1e-9)

  test("rekapPerGrade: groupBy"):
    assertEquals(Stok.rekapPerGrade(stokContoh), Map(Grade.Mutu1 -> 50.0, Grade.Mutu2 -> 50.0))

  test("stokDalamPeriode"):
    val batch = List(
      BatchKopi("B001", "P001", "2026-11-01", 50, fisik(5)),
      BatchKopi("B002", "P001", "2026-12-01", 20, fisik(20)),
      BatchKopi("B003", "P001", "2026-12-10", 30, fisik(20))
    )
    val hasil = Stok.stokDalamPeriode(stokContoh, batch, "2026-12-01", "2026-12-31")
    assertEquals(hasil.map(_.idBatch).toSet, Set("B002", "B003"))

  test("immutability: data asli tidak berubah"):
    val s  = StokKopi("B001", Grade.Mutu2, 50)
    val s2 = s.copy(beratKg = 70)
    assertEqualsDouble(s.beratKg, 50.0, 1e-9)
    assertNotEquals(s, s2)

  test("Format.rupiah"):
    assertEquals(Format.rupiah(1250000L), "Rp 1.250.000")
    assertEquals(Format.rupiah(500L), "Rp 500")