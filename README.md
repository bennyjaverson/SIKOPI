# SIKOPI

**SIKOPI** (*Sistem Informasi Grading dan Stok Biji Kopi*) adalah aplikasi web berbasis **Scala 3** dan pemrograman fungsional untuk mengelola penerimaan biji kopi, klasifikasi mutu sesuai **SNI 01-2907-2008**, penetapan harga beli, dan stok gudang pengepul.

## Fitur Utama

- **Login Peran**:
  - **Pengepul**: akses penuh ke dashboard, data petani, penerimaan, grading, dan stok.
  - **Petani / Tamu**: masuk tanpa akun untuk melihat informasi mutu SNI dan harga beli (*read-only*).
- **Dashboard**: ringkasan jumlah petani aktif, total batch, antrean grading, total stok, dan total pembelian.
- **Data Petani**: tambah, ubah nama, cari, dan hapus (*soft delete*) data petani (`P001`, `P002`, dst.).
- **Penerimaan Biji Kopi**: catat batch masuk (`B001`, `B002`, dst.) lengkap dengan validasi dan pratinjau langsung mutu serta estimasi harga di browser.
- **Grading & Harga**: proses klasifikasi mutu permanen berdasarkan kadar air, kadar kotoran, dan nilai cacat (sampel 300 g).
- **Manajemen Stok**: rekap berat per mutu, filter periode tanggal dan kelas mutu, diagram donat, serta rincian batch.

## Tampilan Web

Laman login 
<img width="1600" height="770" alt="WhatsApp Image 2026-12-17 at 10 43 48" src="https://github.com/user-attachments/assets/8af5e61d-7010-404f-802c-744cddecaffd" />

Dashboard Pengepul
<img width="1600" height="748" alt="WhatsApp Image 2026-12-17 at 10 44 41" src="https://github.com/user-attachments/assets/1efd475b-ba35-4a5e-a30b-6b1ee0f1e7c2" />

Dashboard Petani/Tamu
<img width="1600" height="770" alt="WhatsApp Image 2026-12-17 at 10 49 27" src="https://github.com/user-attachments/assets/55f2c08e-f8d6-4908-9c0e-a13a6ca02475" />

Data Petani 
<img width="1920" height="921" alt="image" src="https://github.com/user-attachments/assets/6c148aa6-16e0-46d4-89f7-75c6f3a9993f" />

Penerimaan Biji Kopi
<img width="1599" height="764" alt="WhatsApp Image 2026-12-17 at 10 46 40" src="https://github.com/user-attachments/assets/2a7bf057-5f41-4ec0-a410-f97077697a4e" />

Grading & Harga
<img width="1600" height="770" alt="WhatsApp Image 2026-12-17 at 10 47 10" src="https://github.com/user-attachments/assets/2c181072-f092-4eef-92f2-eb844118ccc8" />

Manajemen Stok
<img width="1600" height="769" alt="WhatsApp Image 2026-12-17 at 10 48 57" src="https://github.com/user-attachments/assets/db5c6d85-704e-4fd5-baa0-4147da83a1a2" />

## Acuan Mutu & Harga (SNI 01-2907-2008)

Syarat umum penerimaan: **kadar air ≤ 12,5%**, **kadar kotoran ≤ 0,5%**, dan **nilai cacat ≤ 225**.

| Mutu | Nilai Cacat | Harga / kg |
| :--- | :--- | ---: |
| Mutu 1 | 0 – 11 | Rp 70.000 |
| Mutu 2 | > 11 – 25 | Rp 66.000 |
| Mutu 3 | > 25 – 44 | Rp 62.000 |
| Mutu 4a | > 44 – 60 | Rp 58.000 |
| Mutu 4b | > 60 – 80 | Rp 55.000 |
| Mutu 5 | > 80 – 150 | Rp 50.000 |
| Mutu 6 | > 150 – 225 | Rp 45.000 |
| Ditolak | > 225 / gagal syarat umum | Rp 0 |

## Teknologi & Struktur

- **Scala 3.3.4** & **sbt 1.13.0**
- **Shared** (`shared/`): model imutabel, serialisasi JSON (**uPickle**), dan logika murni lintas JVM/JS.
- **Backend** (`server/`): REST API (**Cask**), autentikasi PBKDF2 & sesi cookie, serta penyimpanan JSON (`server/data/sikopi.json`).
- **Frontend** (`client/`): antarmuka web SPA (**Scala.js** & `scalajs-dom`).
- **Testing**: **MUnit**.

## Cara Menjalankan

Prasyarat: **JDK (21+)** dan **sbt**.

```bash
git clone https://github.com/bennyjaverson/SIKOPI.git
cd SIKOPI
sbt "server/run"
```

Buka `http://localhost:8080` di browser.

- **Login Pengepul bawaan**: username `pengepul`, password `sikopi123`.
- Untuk mengubah akun lewat environment variable, set `SIKOPI_USER` dan `SIKOPI_PASS_HASH` (generate hash dengan `sbt "server/runMain sikopi.auth.BuatHash <password>"`).
- **Jalankan test**:
  ```bash
  sbt test
  ```

## Anggota Kelompok

- **Muhammad Davin Ardiansyah** — mdavinardiansyah@gmail.com
- **Dinar Atha Dwi Novelian** — athanovelian@gmail.com
- **Benny Javerson D A** — bennyjaverson@gmail.com
