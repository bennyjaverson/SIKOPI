package sikopi.storage

import java.nio.charset.StandardCharsets
import java.nio.file.attribute.FileTime
import java.nio.file.{Files, Path, Paths, StandardCopyOption}
import scala.collection.mutable
import sikopi.model.DataSikopi
import upickle.default.{read, write}

object JsonStore:
  private case class CacheEntry(mtime: FileTime, size: Long, data: DataSikopi)
  private val cache = mutable.Map.empty[Path, CacheEntry]

  private def norm(path: Path): Path = path.toAbsolutePath.normalize

  private def defaultPath: Path =
    val base =
      if Files.isDirectory(Paths.get("static")) then Paths.get(".")
      else if Files.isDirectory(Paths.get("server", "static")) then Paths.get("server")
      else Paths.get(".")
    base.resolve("data").resolve("sikopi.json")

  def pastikanAda(path: Path = defaultPath): Path = synchronized:
    Option(path.getParent).foreach(Files.createDirectories(_))
    if !Files.exists(path) then simpan(DataSikopi(), path)
    path

  def muat(path: Path = defaultPath): DataSikopi = synchronized:
    val target = norm(pastikanAda(path))
    val mtime  = Files.getLastModifiedTime(target)
    val size   = Files.size(target)
    cache.get(target) match
      case Some(entry) if entry.mtime == mtime && entry.size == size => entry.data
      case _ =>
        val isi = Files.readString(target, StandardCharsets.UTF_8)
        if isi.trim.isEmpty then
          throw new IllegalStateException(s"File data $target kosong atau rusak.")
        val parsed =
          try read[DataSikopi](isi)
          catch
            case e: Exception =>
              throw new IllegalStateException(s"File data $target rusak atau format JSON tidak valid.", e)
        cache(target) = CacheEntry(mtime, size, parsed)
        parsed

  def simpan(data: DataSikopi, path: Path = defaultPath): Unit = synchronized:
    val target = norm(path)
    Option(target.getParent).foreach(Files.createDirectories(_))
    if Files.exists(target) && Files.size(target) > 0 then
      val bak = target.resolveSibling(s"${target.getFileName}.bak")
      Files.copy(target, bak, StandardCopyOption.REPLACE_EXISTING)
    val tmp = target.resolveSibling(s"${target.getFileName}.tmp")
    Files.writeString(tmp, write(data, indent = 2), StandardCharsets.UTF_8)
    Files.move(tmp, target, StandardCopyOption.REPLACE_EXISTING)
    cache(target) = CacheEntry(Files.getLastModifiedTime(target), Files.size(target), data)

  /** Baca → ubah → tulis dalam satu kunci pada path tertentu. */
  def ubahPada[A](path: Path)(f: DataSikopi => (DataSikopi, A)): A = synchronized:
    val lama          = muat(path)
    val (baru, hasil) = f(lama)
    if baru != lama then simpan(baru, path)
    hasil

  /** Baca → ubah → tulis dalam satu kunci.
    * f harus pure: data lama → (data baru, hasil). Efek samping hanya di sini. */
  def ubah[A](f: DataSikopi => (DataSikopi, A)): A =
    ubahPada(defaultPath)(f)