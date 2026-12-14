package sikopi.auth

import java.security.{MessageDigest, SecureRandom}
import java.util.Base64
import java.util.concurrent.ConcurrentHashMap
import javax.crypto.SecretKeyFactory
import javax.crypto.spec.PBEKeySpec
import sikopi.model.Peran

/** Hash password memakai PBKDF2-HMAC-SHA256.
  * Format tersimpan: pbkdf2$<iterasi>$<salt base64>$<hash base64> */
object HashPassword:
  private val algoritma      = "PBKDF2WithHmacSHA256"
  private val iterasiDefault = 120000
  private val panjangBit     = 256
  private val acak           = new SecureRandom()

  private def turunkan(password: String, salt: Array[Byte], iterasi: Int): Array[Byte] =
    val spec = new PBEKeySpec(password.toCharArray, salt, iterasi, panjangBit)
    try SecretKeyFactory.getInstance(algoritma).generateSecret(spec).getEncoded
    finally spec.clearPassword()

  def buat(password: String, iterasi: Int = iterasiDefault): String =
    val salt = new Array[Byte](16)
    acak.nextBytes(salt)
    val enc = Base64.getEncoder
    s"pbkdf2$$$iterasi$$${enc.encodeToString(salt)}$$${enc.encodeToString(turunkan(password, salt, iterasi))}"

  def cocok(password: String, tersimpan: String): Boolean =
    tersimpan.split('$') match
      case Array("pbkdf2", iter, saltB64, hashB64) =>
        try
          val dec      = Base64.getDecoder
          val harapan  = dec.decode(hashB64)
          val hasil    = turunkan(password, dec.decode(saltB64), iter.toInt)
          // Perbandingan waktu-konstan agar tidak bocor lewat timing
          MessageDigest.isEqual(harapan, hasil)
        catch case _: Exception => false
      case _ => false

/** Satu-satunya akun pengepul. Dibaca dari environment variable:
  *   SIKOPI_USER       (default: pengepul)
  *   SIKOPI_PASS_HASH  (hasil `sbt "server/runMain sikopi.auth.BuatHash <password>"`)
  * Jika SIKOPI_PASS_HASH kosong, dipakai password bawaan pengembangan "sikopi123". */
final case class AkunPengepul(username: String, hashPassword: String):
  def verifikasi(user: String, password: String): Boolean =
    // Hash tetap dihitung walau username salah supaya waktu respons serupa
    val passCocok = HashPassword.cocok(password, hashPassword)
    val userCocok = MessageDigest.isEqual(user.trim.getBytes("UTF-8"), username.getBytes("UTF-8"))
    passCocok && userCocok

object AkunPengepul:
  val passwordBawaan = "sikopi123"

  def dariEnv(): AkunPengepul =
    val user = sys.env.get("SIKOPI_USER").map(_.trim).filter(_.nonEmpty).getOrElse("pengepul")
    sys.env.get("SIKOPI_PASS_HASH").map(_.trim).filter(_.nonEmpty) match
      case Some(hash) => AkunPengepul(user, hash)
      case None =>
        System.err.println(
          s"[SIKOPI] PERINGATAN: SIKOPI_PASS_HASH belum di-set. Login pengepul memakai password bawaan " +
            s"'$passwordBawaan' (username '$user'). Ganti sebelum dipakai sungguhan."
        )
        AkunPengepul(user, HashPassword.buat(passwordBawaan))

/** Penyimpanan sesi login di memori (hilang saat server restart). */
final class PenyimpanSesi(durasiMs: Long, sekarang: () => Long = () => System.currentTimeMillis()):
  private case class Sesi(peran: Peran, kedaluwarsa: Long)
  private val sesi  = new ConcurrentHashMap[String, Sesi]()
  private val acak  = new SecureRandom()

  def buat(peran: Peran): String =
    val bytes = new Array[Byte](32)
    acak.nextBytes(bytes)
    val token = Base64.getUrlEncoder.withoutPadding.encodeToString(bytes)
    sesi.put(token, Sesi(peran, sekarang() + durasiMs))
    token

  def cek(token: String): Option[Peran] =
    Option(sesi.get(token)).flatMap { s =>
      if s.kedaluwarsa > sekarang() then Some(s.peran)
      else
        sesi.remove(token)
        None
    }

  def hapus(token: String): Unit =
    sesi.remove(token)

/** Membatasi percobaan login gagal: setelah `maksGagal` kali dalam `jendelaMs`,
  * login pengepul dikunci sampai jendela waktu itu lewat. */
final class PembatasLogin(maksGagal: Int, jendelaMs: Long, sekarang: () => Long = () => System.currentTimeMillis()):
  private var gagal: List[Long] = Nil

  private def bersihkan(): Unit =
    val batas = sekarang() - jendelaMs
    gagal = gagal.filter(_ > batas)

  def terkunci: Boolean = synchronized:
    bersihkan()
    gagal.size >= maksGagal

  def catatGagal(): Unit = synchronized:
    bersihkan()
    gagal = sekarang() :: gagal

  def reset(): Unit = synchronized:
    gagal = Nil

/** Aturan akses endpoint: None = boleh, Some((status, pesan)) = ditolak. */
object Akses:
  //pure-function
  def periksa(peran: Option[Peran], diizinkan: Set[Peran]): Option[(Int, String)] =
    peran match
      case None                              => Some((401, "Sesi berakhir atau belum login. Silakan masuk terlebih dahulu."))
      case Some(p) if diizinkan.contains(p)  => None
      case Some(_)                           => Some((403, "Akses ditolak: fitur ini hanya untuk pengepul."))

/** Alat bantu membuat nilai SIKOPI_PASS_HASH dari password pilihan. */
object BuatHash:
  def main(args: Array[String]): Unit =
    args.headOption match
      case Some(pw) if pw.nonEmpty => println(HashPassword.buat(pw))
      case _ => System.err.println("Pemakaian: sbt \"server/runMain sikopi.auth.BuatHash <password>\"")
