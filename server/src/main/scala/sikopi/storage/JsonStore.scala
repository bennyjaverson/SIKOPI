package sikopi.storage

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths, StandardCopyOption}
import sikopi.model.DataSikopi
import upickle.default.{read, write}

object JsonStore:
  private def defaultPath: Path =
    val base =
      if Files.isDirectory(Paths.get("static")) then Paths.get(".")
      else if Files.isDirectory(Paths.get("server", "static")) then Paths.get("server")
      else Paths.get(".")
    base.resolve("data").resolve("sikopi.json")

  def pastikanAda(path: Path = defaultPath): Path =
    Option(path.getParent).foreach(Files.createDirectories(_))
    if !Files.exists(path) then simpan(DataSikopi(), path)
    path

  def muat(path: Path = defaultPath): DataSikopi = synchronized:
    val target = pastikanAda(path)
    read[DataSikopi](Files.readString(target, StandardCharsets.UTF_8))

  def simpan(data: DataSikopi, path: Path = defaultPath): Unit = synchronized:
    Option(path.getParent).foreach(Files.createDirectories(_))
    val tmp = path.resolveSibling(s"${path.getFileName}.tmp")
    Files.writeString(tmp, write(data, indent = 2), StandardCharsets.UTF_8)
    Files.move(tmp, path, StandardCopyOption.REPLACE_EXISTING)

  /** Baca → ubah → tulis dalam satu kunci.
    * f harus pure: data lama → (data baru, hasil). Efek samping hanya di sini. */
  def ubah[A](f: DataSikopi => (DataSikopi, A)): A = synchronized:
    val lama          = muat()
    val (baru, hasil) = f(lama)
    if baru != lama then simpan(baru)
    hasil