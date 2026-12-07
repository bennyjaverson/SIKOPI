package sikopi

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import munit.FunSuite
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

  test("JsonStore: lempar IllegalStateException saat JSON korup"):
    withTempDir { dir =>
      val path = dir.resolve("sikopi.json")
      Files.writeString(path, "{bukan json valid", StandardCharsets.UTF_8)
      intercept[IllegalStateException] {
        JsonStore.muat(path)
      }
    }
