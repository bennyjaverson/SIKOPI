package sikopi

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import munit.FunSuite
import sikopi.auth.*
import sikopi.logic.*
import sikopi.model.*
import sikopi.storage.JsonStore

class ServerSuite extends FunSuite:

  private def withTempDir(f: Path => Unit): Unit =
    val dir = Files.createTempDirectory("sikopi-test-")
    try f(dir)
    finally
      Files.walk(dir).sorted(java.util.Comparator.reverseOrder()).forEach(Files.deleteIfExists)

  test("JsonStore: inisialisasi, simpan, backup .bak, dan cache"):
    withTempDir { dir =>
      val path = dir.resolve("sikopi.json")
      val awal = JsonStore.muat(path)
      assertEquals(awal, DataSikopi())
      assert(Files.exists(path))

      val p1 = Petani("P001", "Pak Slamet")
      val tersimpan = JsonStore.ubahPada(path) { d =>
        val baru = d.copy(petani = List(p1))
        (baru, baru)
      }
      assertEquals(tersimpan.petani, List(p1))
      assert(Files.exists(dir.resolve("sikopi.json.bak")))
      assertEquals(JsonStore.muat(path), tersimpan)
    }

  test("JsonStore: alur penerimaan -> grading -> stok -> edit/hapus"):
    withTempDir { dir =>
      val path = dir.resolve("sikopi.json")
      val fisik = ParameterFisik(11.5, 10.0, 0.2, UkuranBiji.Besar)

      val batch = JsonStore.ubahPada(path) { d =>
        val b1 = BatchKopi("B001", "P001", "2026-12-07", 40.5, fisik)
        val b2 = BatchKopi("B002", "P001", "2026-12-07", 20.0, fisik)
        val baru = d.copy(petani = List(Petani("P001", "Pak Slamet")), batch = List(b1, b2))
        (baru, b1)
      }

      JsonStore.ubahPada(path) { d =>
        val h = Grading.prosesGrading(AturanHarga.standar)(batch)
        val s = Stok.catatStokMasuk(batch, h).toList
        (d.copy(grading = List(h), stok = s), h)
      }

      val data = JsonStore.muat(path)
      assertEquals(Stok.ringkasan(data), Ringkasan(1, 2, 1, 40.5, 2835000L))
      assert(Penerimaan.hapusBatch(data, "B001").isLeft)
      assert(Penerimaan.hapusBatch(data, "B002").isRight)
    }

  test("HashPassword: hash berbeda tiap kali, tapi tetap cocok dengan password aslinya"):
    val h1 = HashPassword.buat("rahasia", iterasi = 1000)
    val h2 = HashPassword.buat("rahasia", iterasi = 1000)
    assertNotEquals(h1, h2)
    assert(HashPassword.cocok("rahasia", h1))
    assert(!HashPassword.cocok("Rahasia", h1))
    assert(!HashPassword.cocok("rahasia", "bukan-format-hash"))

  test("AkunPengepul: username & password harus sama-sama benar"):
    val akun = AkunPengepul("pengepul", HashPassword.buat("kopi123", iterasi = 1000))
    assert(akun.verifikasi("pengepul", "kopi123"))
    assert(akun.verifikasi("  pengepul ", "kopi123"))
    assert(!akun.verifikasi("pengepul", "salah"))
    assert(!akun.verifikasi("admin", "kopi123"))

  test("PenyimpanSesi: token valid, kedaluwarsa, dan logout"):
    var jam    = 0L
    val sesi   = new PenyimpanSesi(durasiMs = 1000, sekarang = () => jam)
    val tPengepul = sesi.buat(Peran.Pengepul)
    val tTamu     = sesi.buat(Peran.Tamu)
    assertNotEquals(tPengepul, tTamu)
    assertEquals(sesi.cek(tPengepul), Some(Peran.Pengepul))
    assertEquals(sesi.cek(tTamu), Some(Peran.Tamu))
    assertEquals(sesi.cek("token-palsu"), None)
    sesi.hapus(tTamu)
    assertEquals(sesi.cek(tTamu), None)
    jam = 1000
    assertEquals(sesi.cek(tPengepul), None)

  test("PembatasLogin: terkunci setelah 5 gagal, terbuka lagi setelah jendela waktu"):
    var jam = 0L
    val batas = new PembatasLogin(maksGagal = 5, jendelaMs = 1000, sekarang = () => jam)
    (1 to 4).foreach(_ => batas.catatGagal())
    assert(!batas.terkunci)
    batas.catatGagal()
    assert(batas.terkunci)
    jam = 1001
    assert(!batas.terkunci)

  test("Akses: tamu ditolak 403 di fitur pengepul, tanpa sesi 401"):
    val hanyaPengepul = Set(Peran.Pengepul)
    assertEquals(Akses.periksa(Some(Peran.Pengepul), hanyaPengepul), None)
    assertEquals(Akses.periksa(Some(Peran.Tamu), hanyaPengepul).map(_._1), Some(403))
    assertEquals(Akses.periksa(None, hanyaPengepul).map(_._1), Some(401))
    assertEquals(Akses.periksa(Some(Peran.Tamu), Peran.values.toSet), None)

  test("JsonStore: lempar IllegalStateException saat JSON korup"):
    withTempDir { dir =>
      val path = dir.resolve("sikopi.json")
      Files.writeString(path, "{bukan json valid", StandardCharsets.UTF_8)
      intercept[IllegalStateException] {
        JsonStore.muat(path)
      }
    }
