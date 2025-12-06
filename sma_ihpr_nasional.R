library(tidyverse) 
library(readr)     
library(zoo)       

#Preprocessing Data


file_nasional <- "D:/Riset/Moving Average/ihpr_nasional.csv"

# Langkah 1: Muat baris header (Tahun dan Triwulan) secara terpisah
# Baris 1 berisi header Tahun (2020, 2021, ...)
header_tahun <- read_csv(file_nasional, n_max = 1, col_names = FALSE) %>%
  unlist(use.names = FALSE)

# Baris 2 berisi header Triwulan (QI, QII, ...)
header_triwulan <- read_csv(file_nasional, skip = 1, n_max = 1, col_names = FALSE) %>%
  unlist(use.names = FALSE)

# Langkah 2: Buat label periode yang benar (contoh: 2020-QI)
periode_labels <- c("Tipe")
tahun_sekarang <- ""
for (i in 2:length(header_tahun)) {
  
  # Isi tahun yang kosong
  if (!is.na(header_tahun[i])) {
    tahun_sekarang <- header_tahun[i]
  }
  
  # Perbaiki typo 2005 -> 2025 (sesuai temuan kita)
  if (tahun_sekarang == "2005") {
    tahun_sekarang <- "2025"
  }
  
  # Gabungkan Tahun dan Triwulan
  periode_labels[i] <- paste0(tahun_sekarang, "-", header_triwulan[i])
}

# Langkah 3: Muat data utama (mulai dari baris 3)
df_data_nasional <- read_csv(file_nasional, skip = 2, col_names = periode_labels)

# Langkah 4: Ubah dari format "lebar" ke "panjang" (Tidy Data)
df_tidy_nasional <- df_data_nasional %>%
  pivot_longer(
    cols = -Tipe,             # Ambil semua kolom kecuali 'Tipe'
    names_to = "Periode",     # Kolom baru untuk nama (2020-QI, dst)
    values_to = "Nilai_str"   # Kolom baru untuk nilai (masih string)
  )

# Langkah 5: Bersihkan nilai numerik
# Langkah 5: Bersihkan nilai numerik
df_tidy_nasional <- df_tidy_nasional %>%
  mutate(
    Nilai = as.numeric(str_replace(Nilai_str, ",", ".")) / 100,
    
    Periode = factor(Periode, levels = unique(Periode)) 
  ) %>%
  select(Tipe, Periode, Nilai) %>% 
  na.omit() 

# --------------------------------------------------------------------
# --- Bagian 2: Analisis Bab 3.1 (Tren Nasional TOTAL & MA) ---
# --------------------------------------------------------------------

print("Menghitung Moving Average untuk IHPR Nasional (TOTAL)...")

# Filter hanya data "TOTAL"
df_total_sma <- df_tidy_nasional %>%
  filter(Tipe == "TOTAL") %>%
  mutate(
    # Hitung MA-3 Triwulan
    MA_3 = rollmean(Nilai, k = 3, fill = NA, align = "right"),
    
    # Hitung MA-5 Triwulan
    MA_5 = rollmean(Nilai, k = 5, fill = NA, align = "right")
  )

# Menampilkan 7 baris pertama dari hasil (cek di konsol RStudio)
print(head(df_total_sma, 7))


# --- Bagian 3: Visualisasi Bab 3.1 ---

print("Membuat grafik untuk Bab 3.1...")

grafik_bab_3_1 <- ggplot(df_total_sma, aes(x = Periode, group = 1)) +
  
  # Garis Data Asli (TOTAL)
  geom_line(aes(y = Nilai, linetype = "Data Asli"), color = "blue", alpha = 0.6) +
  geom_point(aes(y = Nilai), color = "blue", alpha = 0.6, size = 1.5) +
  
  # Garis MA-3
  geom_line(aes(y = MA_3, linetype = "MA (3 Triwulan)"), color = "#E69F00", size = 1.2) +
  
  # Garis MA-5
  geom_line(aes(y = MA_5, linetype = "MA (5 Triwulan)"), color = "#009E73", size = 1.2) +
  
  # Judul dan Label
 
  labs(
    title = "Analisis Moving Average IHPR Nasional (TOTAL)",
    subtitle = "Perbandingan Data Asli dengan Tren Jangka Pendek (MA-3) dan Jangka Panjang (MA-5)",
    x = "Periode (Tahun-Triwulan)",
    y = "Nilai Indeks (2018=100)",
    linetype = "Legenda" # Judul untuk legenda
  ) +
  
  # Mengatur label sumbu-x agar tidak tumpang tindih
  scale_x_discrete(breaks = df_total_sma$Periode[seq(1, nrow(df_total_sma), by = 3)]) +
  
  # Tema
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "bottom"
  )

# Menyimpan grafik
ggsave("grafik_bab_3_1_nasional_tren_total.png", plot = grafik_bab_3_1, width = 12, height = 7, dpi = 300)

print("Grafik Bab 3.1 berhasil disimpan sebagai 'grafik_bab_3_1_nasional_tren_total.png'")

# --------------------------------------------------------------------
# --- Bagian 4: Analisis Bab 3.2 (Perbandingan Tipe Rumah) ---
# --------------------------------------------------------------------

print("Menghitung Moving Average untuk Bab 3.2 (Per Tipe)...")

# Filter data untuk tipe Kecil, Menengah, dan Besar
# DAN hitung MA untuk masing-masing tipe
df_tipe <- df_tidy_nasional %>%
  filter(Tipe %in% c("KECIL", "MENENGAH", "BESAR")) %>%
  group_by(Tipe) %>% # <-- KATA KUNCI: Hitung MA per Tipe
  mutate(
    # Hitung MA-3 Triwulan per tipe
    MA_3 = rollmean(Nilai, k = 3, fill = NA, align = "right"),
    
    # Hitung MA-5 Triwulan per tipe
    MA_5 = rollmean(Nilai, k = 5, fill = NA, align = "right")
  ) %>%
  ungroup() # <-- Selesaikan grouping agar tidak memengaruhi plot

print("Data MA per tipe (Kecil, Menengah, Besar) berhasil dihitung.")

# --- Bagian 5: Visualisasi Bab 3.2 ---

# --------------------------------------------------------------------
# --- Bagian 5: Visualisasi Bab 3.2 ---
# --------------------------------------------------------------------

print("Membuat grafik untuk Bab 3.2...")

# Ambil label periode yang unik untuk sumbu-x
# (Ini cara yang lebih aman untuk 'breaks' setelah grouping)
periode_breaks_3_2 <- unique(df_tipe$Periode)[seq(1, length(unique(df_tipe$Periode)), by = 3)]

grafik_bab_3_2 <- ggplot(df_tipe, aes(x = Periode, group = Tipe, color = Tipe)) +
  
  # Garis Data Asli (dibuat solid dan sedikit transparan)
  geom_line(aes(y = Nilai, linetype = "Data Asli"), size = 1.0, alpha = 0.7) +
  
  # Garis MA-5 (dibuat putus-putus dan tebal)
  # Anda bisa ganti y = MA_5 menjadi y = MA_3 jika mau
  geom_line(aes(y = MA_5, linetype = "MA (5 Triwulan)"), size = 1.2) +
  
  # Judul dan Label
  labs(
    title = "Analisis Tren IHPR Nasional Berdasarkan Tipe Rumah",
    subtitle = "Perbandingan Data Asli dengan Tren Jangka Panjang (MA-5)", # <-- Subjudul diupdate
    x = "Periode (Tahun-Triwulan)",
    y = "Nilai Indeks (2018=100)",
    color = "Tipe Rumah",   # Legenda untuk warna
    linetype = "Tipe Garis"  # Legenda untuk jenis garis
  ) +
  
  # Mengatur jenis garis secara manual
  scale_linetype_manual(values = c("Data Asli" = "solid", "MA (5 Triwulan)" = "dashed")) +
  
  # Mengatur label sumbu-x agar tidak tumpang tindih
  scale_x_discrete(breaks = periode_breaks_3_2) +
  
  # Tema
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "bottom"
  )

# Menyimpan grafik
ggsave("grafik_bab_3_2_nasional_per_tipe_dengan_MA.png", plot = grafik_bab_3_2, width = 12, height = 7, dpi = 300)

print("Grafik Bab 3.2 (dengan MA) berhasil disimpan sebagai 'grafik_bab_3_2_nasional_per_tipe_dengan_MA.png'")
