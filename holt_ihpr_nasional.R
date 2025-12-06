library(tidyverse) # Untuk manipulasi data
library(readr)     # Untuk membaca CSV
library(forecast)  # Untuk fungsi holt(), accuracy(), dan autoplot()
library(scales)    # Untuk format label sumbu (titik desimal)

# --- Bagian 1: Preprocessing Data (Data Nasional TOTAL) ---

# SESUAIKAN PATH INI
file_nasional <- "D:/Riset/Moving Average/ihpr_nasional.csv" 

# Langkah 1: Muat header Tahun (Baris 1) dan Triwulan (Baris 2)
header_tahun <- read_csv(file_nasional, n_max = 1, col_names = FALSE) %>%
  unlist(use.names = FALSE)
header_triwulan <- read_csv(file_nasional, skip = 1, n_max = 1, col_names = FALSE) %>%
  unlist(use.names = FALSE)

# Langkah 2: Buat label periode yang benar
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

# Langkah 5: Bersihkan nilai numerik dan filter HANYA data "TOTAL"
df_total <- df_tidy_nasional %>%
  filter(Tipe == "TOTAL") %>% # Langsung filter data TOTAL
  mutate(
    Nilai = as.numeric(str_replace(Nilai_str, ",", ".")),
    Periode = factor(Periode, levels = unique(Periode)) 
  ) %>%
  select(Periode, Nilai) %>%
  na.omit()

print("Data Nasional (TOTAL) berhasil dibersihkan.")

# --------------------------------------------------------------------
# --- Bagian 2: Analisis Peramalan (Holt's Linear Trend) ---
# --------------------------------------------------------------------

# Langkah 6: Ubah data frame menjadi objek Time Series (ts)
# Model forecast di R paling baik bekerja dengan objek 'ts'
# Data kita mulai dari 2020-QI (Triwulan 1 2020)
# Frekuensinya adalah 4 (karena 4 triwulan dalam setahun)

ts_nasional <- ts(df_total$Nilai, start = c(2020, 1), frequency = 4)

print("Data berhasil diubah menjadi objek Time Series (ts).")

# Langkah 7: Terapkan model Holt's Linear Trend
# Kita gunakan fungsi holt() dari paket 'forecast'
fit_holt <- holt(ts_nasional)

print("Model Holt's Linear Trend berhasil dijalankan.")

# --------------------------------------------------------------------
# --- Bagian 3: Evaluasi Model (MAPE, MAE, RMSE) ---
# --------------------------------------------------------------------

# Inilah yang Anda tanyakan: "MAPE dan kawan-kawan"
# Kita gunakan fungsi accuracy() untuk mengukur kecocokan model (in-sample fit)

print("--------------------------------------------------")
print("--- HASIL BAB 3.4.1: AKURASI MODEL (IN-SAMPLE) ---")
print("--------------------------------------------------")
print(accuracy(fit_holt))
print("--------------------------------------------------")
# (Salin tabel ini ke Bab 3.4 di artikel Anda)


# --------------------------------------------------------------------
# --- Bagian 4: Membuat Prediksi (Forecasting) ---
# --------------------------------------------------------------------

# Kita akan memprediksi 4 triwulan ke depan
prediksi_holt <- forecast(fit_holt, h = 4)

print("--------------------------------------------------")
print("--- HASIL BAB 3.4.2: PREDIKSI 4 TRIWULAN KE DEPAN ---")
print("--------------------------------------------------")
print(prediksi_holt)
print("--------------------------------------------------")
# (Salin tabel prediksi ini ke Bab 3.4 di artikel Anda)


# --------------------------------------------------------------------
# --- Bagian 5: Visualisasi Prediksi ---
# --------------------------------------------------------------------

print("Membuat grafik prediksi...")

# Kita gunakan autoplot() yang secara otomatis memvisualisasikan 
# data asli, garis tren, dan interval prediksi

grafik_bab_3_4 <- autoplot(prediksi_holt) +
  
  # Memaksa format sumbu Y menggunakan TITIK
  scale_y_continuous(labels = scales::number_format(accuracy = 0.1, decimal.mark = ".")) +
  
  labs(
    title = "Peramalan IHPR Nasional (Holt's Linear Trend)",
    subtitle = "Data Aktual (2020-2025) dan Prediksi 4 Triwulan ke Depan (2025-2026)",
    x = "Tahun",
    y = "Nilai Indeks (2018=100)"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "none") # Menghilangkan legenda yang tidak perlu

# Menyimpan grafik
ggsave("grafik_bab_3_4_prediksi_nasional.png", plot = grafik_bab_3_4, width = 12, height = 7, dpi = 300)

print("Grafik Bab 3.4 (Prediksi) berhasil disimpan sebagai 'grafik_bab_3_4_prediksi_nasional.png'")
print("--- Analisis Bab 3.4 Selesai ---")

# --------------------------------------------------------------------
# --- Bagian 6: Tabel Data Aktual vs. Prediksi Model (In-Sample) ---
# --------------------------------------------------------------------

# Membuat tabel yang membandingkan data aktual dengan data fitted (prediksi in-sample)
df_aktual_vs_fitted <- data.frame(
  Periode = df_total$Periode,
  Data_Aktual = fit_holt$x,
  Prediksi_Model = fit_holt$fitted,
  Residual_Error = fit_holt$residuals
)

print("--------------------------------------------------")
print("--- HASIL: TABEL AKTUAL vs. PREDIKSI (IN-SAMPLE) ---")
print("--------------------------------------------------")
print(df_aktual_vs_fitted)
print("--------------------------------------------------")
# (Ini adalah tabel per data yang Anda minta)


print("--------------------------------------------------")
print("--- HASIL: PREDIKSI MASA DEPAN (OUT-OF-SAMPLE) ---")
print("--------------------------------------------------")
print(prediksi_holt)
print("--------------------------------------------------")
# (Ini adalah tabel prediksi 4 triwulan ke depan)

# --------------------------------------------------------------------
# --- Bagian 7: Menyimpan Semua Hasil ke File CSV ---
# --------------------------------------------------------------------

# Menyiapkan data prediksi (forecast) untuk digabung
df_forecast_raw <- as.data.frame(prediksi_holt)
df_forecast_tabel <- data.frame(
  # Asumsi h=4 dan data aktual berakhir di 2025-QIV
  Periode = c("2026-QI", "2026-QII", "2026-QIII", "2026-QIV"), 
  Data_Aktual = NA,
  Prediksi_Model = df_forecast_raw$`Point Forecast`,
  Residual_Error = NA
)

# Menggabungkan tabel data aktual/fitted dengan tabel prediksi
df_gabungan_lengkap <- rbind(df_aktual_vs_fitted, df_forecast_tabel)

# Menyesuaikan nama kolom agar lebih rapi
colnames(df_gabungan_lengkap) <- c("Periode", "Data_Aktual", "Prediksi_Model", "Residual")

# Menyimpan ke file CSV
nama_file_csv <- "hasil_prediksi_holt_lengkap.csv"
write.csv(df_gabungan_lengkap, nama_file_csv, row.names = FALSE, quote = TRUE, fileEncoding = "UTF-8")

print(paste("Tabel gabungan (Aktual, Fitted, dan Prediksi) telah disimpan ke file:", nama_file_csv))
print("--- Analisis Tabel Lengkap Selesai ---")