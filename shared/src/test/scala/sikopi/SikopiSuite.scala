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

  test("validasiPenerimaan: petani tidak terdaftar, berat 0, dan tanggal/NaN invalid"):
    val b = BatchKopi("B001", "P999", "2026-12-05", 0, fisik(10))
    assert(!Penerimaan.validasiPenerimaan(b, Set("P001")))
    assertEquals(Penerimaan.daftarKesalahan(b, Set("P001")).size, 2)

    val tanggalSalah = BatchKopi("B002", "P001", "2025-02-29", 10, fisik(10))
    assert(!Penerimaan.validasiPenerimaan(tanggalSalah, Set("P001")))
    assert(Penerimaan.validasiPenerimaan(tanggalSalah.copy(tanggal = "2024-02-29"), Set("P001")))

    val nanBatch = BatchKopi("B003", "P001", "2026-12-05", Double.NaN, fisik(10))
    assert(!Penerimaan.validasiPenerimaan(nanBatch, Set("P001")))

  test("tambahPetani dan tambahBatch"):
    val d0 = DataSikopi()
    val Right((d1, p1)) = Penerimaan.tambahPetani(d0, "  Pak Budi  "): @unchecked
    assertEquals(p1, Petani("P001", "Pak Budi"))
    assert(Penerimaan.tambahPetani(d1, "   ").isLeft)

    val Right((d2, b1)) = Penerimaan.tambahBatch(d1, InputBatch("P001", "2026-12-07", 50, fisik(8))): @unchecked
    assertEquals(b1.idBatch, "B001")
    assertEquals(d2.batch.size, 1)
    assert(Penerimaan.tambahBatch(d2, InputBatch("P999", "2026-12-07", 50, fisik(8))).isLeft)

  test("ubah & hapus petani dan batch (termasuk proteksi batch tergrading)"):
    val data = DataSikopi(
      petani = List(Petani("P001", "Pak Slamet"), Petani("P002", "Bu Sari")),
      batch = List(
        BatchKopi("B001", "P001", "2026-12-05", 50, fisik(5)),
        BatchKopi("B002", "P001", "2026-12-06", 20, fisik(15))
      ),
      grading = List(HasilGrading("B001", Grade.Mutu1, 70000L, 3500000L))
    )
    // Soft delete: petani yang punya batch tetap bisa dihapus, datanya hanya ditandai tidak aktif
    val Right(dHapus) = Penerimaan.hapusPetani(data, "P001"): @unchecked
    assertEquals(dHapus.petani.size, 2)
    assertEquals(dHapus.petani.find(_.idPetani == "P001").map(_.aktif), Some(false))
    assertEquals(dHapus.batch, data.batch)
    assert(Penerimaan.hapusPetani(dHapus, "P001").isLeft)
    assert(Penerimaan.ubahNamaPetani(dHapus, "P001", "Baru").isLeft)
    assertEquals(Penerimaan.hapusPetani(data, "P002").map(_.petani.count(_.aktif)), Right(1))
    assertEquals(Penerimaan.ubahNamaPetani(data, "P001", "  Pak Slamet Baru ").map(_._2.nama), Right("Pak Slamet Baru"))

    val inputUpdate = InputBatch("P001", "2026-12-07", 25, fisik(12))
    assert(Penerimaan.ubahBatch(data, "B001", inputUpdate).isLeft)
    assert(Penerimaan.hapusBatch(data, "B001").isLeft)
    assertEquals(Penerimaan.ubahBatch(data, "B002", inputUpdate).map(_._2.beratKg), Right(25.0))
    assertEquals(Penerimaan.hapusBatch(data, "B002").map(_.batch.map(_.idBatch)), Right(List("B001")))

  test("cariBatch"):
    val petani = List(Petani("P001", "Pak Slamet"), Petani("P002", "Bu Sari"))
    val batch = List(
      BatchKopi("B001", "P001", "2026-12-05", 50, fisik(5)),
      BatchKopi("B002", "P002", "2026-12-06", 20, fisik(15))
    )
    assertEquals(Penerimaan.cariBatch(batch, petani, "sari").map(_.idBatch), List("B002"))
    assertEquals(Penerimaan.cariBatch(batch, petani, "2026-12-05").map(_.idBatch), List("B001"))

  test("idBerikutnya"):
    assertEquals(Penerimaan.idBerikutnya("B", Nil), "B001")
    assertEquals(Penerimaan.idBerikutnya("B", List("B001", "B009")), "B010")
    assertEquals(Penerimaan.idBerikutnya("B", List("B099")), "B100")

  test("validasiNamaPetani"):
    assertEquals(Penerimaan.validasiNamaPetani("  Pak Budi  "), Right("Pak Budi"))
    assert(Penerimaan.validasiNamaPetani("   ").isLeft)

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

  test("jalankanGrading: lolos masuk stok, ditolak tidak masuk stok, cegah duplikat"):
    val bOk    = BatchKopi("B001", "P001", "2026-12-05", 100, fisik(8))
    val bTolak = BatchKopi("B002", "P001", "2026-12-05", 40, fisik(5, air = 15))
    val d0     = DataSikopi(List(Petani("P001", "Pak Budi")), List(bOk, bTolak))

    val Right((d1, h1)) = Grading.jalankanGrading(aturan, d0, "B001"): @unchecked
    assertEquals(h1.grade, Grade.Mutu1)
    assertEquals(d1.stok, List(StokKopi("B001", Grade.Mutu1, 100)))
    assert(Grading.jalankanGrading(aturan, d1, "B001").isLeft)
    assert(Grading.jalankanGrading(aturan, d1, "B999").isLeft)

    val Right((d2, h2)) = Grading.jalankanGrading(aturan, d1, "B002"): @unchecked
    assertEquals(h2.grade, Grade.Ditolak)
    assertEquals(d2.stok.size, 1)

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

  test("totalStokRekursif: base case, presisi desimal, dan banyak data"):
    assertEqualsDouble(Stok.totalStokRekursif(Nil), 0.0, 1e-9)
    assertEqualsDouble(Stok.totalStokRekursif(stokContoh), 100.0, 1e-9)
    val presisi = List(StokKopi("B1", Grade.Mutu1, 0.1), StokKopi("B2", Grade.Mutu1, 0.2))
    assertEquals(Stok.totalStokRekursif(presisi), 0.3)
    val banyak = List.tabulate(10000)(i => StokKopi(s"B$i", Grade.Mutu1, 1.0))
    assertEqualsDouble(Stok.totalStokRekursif(banyak), 10000.0, 1e-9)

  test("rekapPerGrade: groupBy"):
    assertEquals(Stok.rekapPerGrade(stokContoh), Map(Grade.Mutu1 -> 50.0, Grade.Mutu2 -> 50.0))

  test("buatRekap dan ringkasan"):
    val rekap = Stok.buatRekap(stokContoh)
    assertEqualsDouble(rekap.total, 100.0, 1e-9)
    assertEquals(rekap.detail.map(_.idBatch), List("B001", "B002", "B003"))
    val data = DataSikopi(
      petani = List(Petani("P001", "Pak Slamet")),
      batch = List(BatchKopi("B001", "P001", "2026-12-05", 50, fisik(5))),
      grading = List(HasilGrading("B001", Grade.Mutu1, 70000L, 3500000L)),
      stok = List(StokKopi("B001", Grade.Mutu1, 50))
    )
    assertEquals(Stok.ringkasan(data), Ringkasan(1, 1, 0, 50.0, 3500000L))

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