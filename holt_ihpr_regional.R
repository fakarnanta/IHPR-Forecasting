library(tidyverse)
library(readr)
library(forecast)
library(scales)

# --- Bagian 1: Preprocessing Data (Data Nasional) ---
# (Kita ulangi preprocessing agar skrip ini mandiri)

print("Memulai pembersihan data 'SHPR-rapi - IHPR Nasional.csv'...")

# SESUAIKAN PATH INI
file_nasional <- "D:/Riset/Moving Average/ihpr_nasional.csv"

# Langkah 1: Muat header
header_tahun <- read_csv(file_nasional, n_max = 1, col_names = FALSE) %>%
  unlist(use.names = FALSE)
header_triwulan <- read_csv(file_nasional, skip = 1, n_max = 1, col_names = FALSE) %>%
  unlist(use.names = FALSE)

# Langkah 2: Buat label periode
periode_labels <- c("Tipe")
tahun_sekarang <- ""
for (i in 2:length(header_tahun)) {
  if (!is.na(header_tahun[i])) {
    tahun_sekarang <- header_tahun[i]
  }
  if (tahun_sekarang == "2005") {
    tahun_sekarang <- "2025"
  }
  periode_labels[i] <- paste0(tahun_sekarang, "-", header_triwulan[i])
}

# Langkah 3: Muat data utama
df_data_nasional <- read_csv(file_nasional, skip = 2, col_names = periode_labels)

# Langkah 4: Ubah ke format "panjang" (Tidy Data)
df_tidy_nasional <- df_data_nasional %>%
  pivot_longer(
    cols = -Tipe,
    names_to = "Periode",
    values_to = "Nilai_str"
  )

# Langkah 5: Bersihkan nilai numerik
df_tidy_nasional <- df_tidy_nasional %>%
  mutate(
    Nilai = as.numeric(str_replace(Nilai_str, ",", ".")),
    Periode = factor(Periode, levels = unique(Periode)) 
  ) %>%
  select(Tipe, Periode, Nilai) %>%
  na.omit()

print("Data Nasional (TOTAL, Kecil, Menengah, Besar) berhasil dibersihkan.")

# --------------------------------------------------------------------
# --- Bagian 2: Loop Analisis Peramalan per Tipe ---
# --------------------------------------------------------------------

# Tentukan tipe yang ingin dianalisis
tipe_list <- c("KECIL", "MENENGAH", "BESAR")

# Loop melalui setiap tipe
for (tipe_sekarang in tipe_list) {
  
  print(paste("--------------------------------------------------"))
  print(paste("--- MEMULAI ANALISIS PERAMALAN UNTUK TIPE:", tipe_sekarang, "---"))
  print(paste("--------------------------------------------------"))
  
  # Filter data untuk tipe saat ini
  df_current <- df_tidy_nasional %>%
    filter(Tipe == tipe_sekarang)
  
  # Ubah data frame menjadi objek Time Series (ts)
  # Data kita mulai dari 2020-QI (Triwulan 1 2020)
  ts_current <- ts(df_current$Nilai, start = c(2020, 1), frequency = 4)
  
  # Terapkan model Holt's Linear Trend
  fit_current <- holt(ts_current)
  
  # --- Hasil Akurasi Model ---
  print(paste("--- AKURASI MODEL (IN-SAMPLE) TIPE:", tipe_sekarang, "---"))
  print(accuracy(fit_current))
  
  # --- Hasil Prediksi ---
  prediksi_current <- forecast(fit_current, h = 4)
  print(paste("--- PREDIKSI 4 TRIWULAN KE DEPAN TIPE:", tipe_sekarang, "---"))
  print(prediksi_current)
  
  # --- Visualisasi Prediksi ---
  grafik_current <- autoplot(prediksi_current) +
    
    # Memaksa format sumbu Y menggunakan TITIK
    scale_y_continuous(labels = scales::number_format(accuracy = 0.1, decimal.mark = ".")) +
    
    labs(
      title = paste("Peramalan IHPR Nasional (Tipe", tipe_sekarang, ")"),
      subtitle = "Data Aktual (2020-2025) dan Prediksi 4 Triwulan ke Depan (2025-2026)",
      x = "Tahun",
      y = "Nilai Indeks (2018=100)"
    ) +
    theme_minimal(base_size = 12) +
    theme(legend.position = "none")
  
  # Menyimpan grafik
  nama_file_grafik <- paste0("grafik_bab_3_5_prediksi_tipe_", tipe_sekarang, ".png")
  ggsave(nama_file_grafik, plot = grafik_current, width = 12, height = 7, dpi = 300)
  
  print(paste("Grafik prediksi disimpan sebagai '", nama_file_grafik, "'"))
  print(paste("--- Selesai Menganalisis Tipe:", tipe_sekarang, "---"))
  
} # Akhir dari loop

print("--- Analisis Peramalan per Tipe Selesai ---")

