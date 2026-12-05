package sikopi

import munit.FunSuite
import sikopi.model.DataSikopi
import upickle.default.{read, write}

class SikopiSuite extends FunSuite:
  test("serialisasi DataSikopi dasar"):
    val awal = DataSikopi()
    assertEquals(read[DataSikopi](write(awal)), awal)
