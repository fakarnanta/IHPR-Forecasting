library(tidyverse) # Untuk manipulasi data (dplyr, tidyr) dan visualisasi (ggplot2)
library(readr)     # Untuk membaca CSV
library(zoo)       # Untuk fungsi rollmean() (Moving Average)
library(scales)    # Untuk format label sumbu (titik desimal)

# --- Bagian 1: Preprocessing Data (Pembersihan Data Regional) ---

# SESUAIKAN PATH INI
file_regional <- "D:/Riset/Moving Average/ihpr_triwulan_regional.csv" 

# Langkah 1: Muat header Tahun (Baris 3) dan Triwulan (Baris 4)
header_tahun <- read_csv(file_regional, skip = 2, n_max = 1, col_names = FALSE) %>%
  unlist(use.names = FALSE)
header_triwulan <- read_csv(file_regional, skip = 3, n_max = 1, col_names = FALSE) %>%
  unlist(use.names = FALSE)

# Langkah 2: Buat label periode yang benar
periode_labels <- c("No", "KOTA", "Drop1", "TIPE")
tahun_sekarang <- ""
for (i in 5:length(header_tahun)) {
  if (!is.na(header_tahun[i])) {
    tahun_sekarang <- header_tahun[i]
  }
  if (!is.na(tahun_sekarang) && tahun_sekarang == "2005") {
    tahun_sekarang <- "2025"
  }
  periode_labels[i] <- paste0(tahun_sekarang, "-", header_triwulan[i])
}

# Langkah 3: Muat data utama
df_data_regional <- read_csv(file_regional, skip = 4, col_names = periode_labels)
print("Data mentah regional berhasil dimuat.")

# --- Bagian 2: Agregasi per Pulau ---

# Definisikan kelompok pulau
pulau_map <- list(
  'Sumatera' = c('MEDAN', 'PADANG', 'PEKANBARU', 'BATAM', 'PALEMBANG', 'BANDAR LAMPUNG'),
  'Jawa' = c('JABODEBEK-BANTEN', 'BANDUNG', 'SEMARANG', 'YOGYAKARTA', 'SURABAYA'),
  'Kalimantan' = c('PONTIANAK', 'BANJARMASIN', 'SAMARINDA', 'BALIKPAPAN'),
  'Sulawesi' = c('MANADO', 'MAKASSAR'),
  'BaliNusra' = c('DENPASAR')
)

# Buat dataframe pemetaan: Kota -> Pulau
df_map <- stack(pulau_map) %>%
  rename(KOTA = values, Pulau = ind)

# Langkah 4: Ubah ke format "panjang" (Tidy Data)
df_tidy_regional <- df_data_regional %>%
  fill(KOTA) %>%
  filter(TIPE == "TOTAL") %>%
  left_join(df_map, by = "KOTA") %>%
  select(-No, -Drop1, -TIPE) %>%
  pivot_longer(
    cols = -c(KOTA, Pulau),
    names_to = "Periode",
    values_to = "Nilai_str"
  )

# Langkah 5: Bersihkan nilai numerik
df_tidy_regional <- df_tidy_regional %>%
  mutate(
    # Ganti koma (,), ubah ke angka, DAN BAGI 100
    Nilai = as.numeric(str_replace(Nilai_str, ",", ".")) / 100, 
    Periode = factor(Periode, levels = unique(Periode))
  ) %>%
  select(Pulau, Periode, Nilai) %>%
  na.omit()

# --- Bagian 3: Analisis Rata-rata Pulau & MA ---

# Langkah 6: Hitung Rata-rata per Pulau per Periode
df_pulau_avg <- df_tidy_regional %>%
  group_by(Pulau, Periode) %>%
  summarise(IHPR_Avg = mean(Nilai, na.rm = TRUE)) %>%
  ungroup()

# Langkah 7: Hitung Moving Average (MA-3)
df_pulau_final <- df_pulau_avg %>%
  arrange(Pulau, Periode) %>%
  group_by(Pulau) %>%
  mutate(
    MA_3_Pulau = rollmean(IHPR_Avg, k = 3, fill = NA, align = "right")
  ) %>%
  ungroup()

print("Rata-rata per pulau dan MA-3 berhasil dihitung.")
write_csv(df_pulau_final, "analisis_regional_per_pulau_final.csv")
print("Data olahan regional disimpan ke 'analisis_regional_per_pulau_final.csv'")

# --------------------------------------------------------------------
# --- Bagian 4 (REVISI): Visualisasi Data Asli DAN Data Dihaluskan ---
# --------------------------------------------------------------------

print("Membuat grafik untuk Bab 3.3 (Asli vs. Dihaluskan)...")

# Kita akan memplot 'IHPR_Avg' (asli) dan 'MA_3_Pulau' (dihaluskan)
# Kita bisa menggunakan 'pivot_longer' untuk membuat legenda otomatis

df_plot_long <- df_pulau_final %>%
  select(Pulau, Periode, IHPR_Avg, MA_3_Pulau) %>%
  pivot_longer(
    cols = c(IHPR_Avg, MA_3_Pulau),
    names_to = "Tipe_Data",
    values_to = "Nilai"
  ) %>%
  # Hapus NA agar garis MA-3 tidak mulai dari awal
  filter(!is.na(Nilai)) %>% 
  mutate(
    Tipe_Data = factor(Tipe_Data, levels = c("IHPR_Avg", "MA_3_Pulau"))
  )


grafik_bab_3_3_revisi <- ggplot(df_plot_long, 
                                aes(x = Periode, 
                                    y = Nilai, 
                                    color = Pulau, 
                                    group = interaction(Pulau, Tipe_Data),
                                    linetype = Tipe_Data)) + # Linetype membedakan Asli vs MA
  
  # Atur ukuran garis berdasarkan Tipe_Data
  geom_line(aes(size = Tipe_Data)) +
  
  # Atur legenda dan tampilan garis
  scale_linetype_manual(
    name = "Tipe Data", 
    values = c("IHPR_Avg" = "dashed", "MA_3_Pulau" = "solid"), # Asli (putus-putus), MA (solid)
    labels = c("IHPR_Avg" = "Data Asli (Rata-rata Pulau)", "MA_3_Pulau" = "Dihaluskan (MA-3)")
  ) +
  scale_size_manual(
    name = "Tipe Data",
    values = c("IHPR_Avg" = 0.8, "MA_3_Pulau" = 1.3), # Asli (tipis), MA (tebal)
    labels = c("IHPR_Avg" = "Data Asli (Rata-rata Pulau)", "MA_3_Pulau" = "Dihaluskan (MA-3)")
  ) +
  
  # Memaksa format sumbu Y menggunakan TITIK
  scale_y_continuous(labels = scales::number_format(accuracy = 0.1, decimal.mark = ".")) +
  
  # Judul dan Label
  labs(
    title = "Analisis Tren Komparatif IHPR per Pulau (Data Asli vs. MA-3)",
    subtitle = "Perbandingan data rata-rata asli (putus-putus) dengan tren yang dihaluskan (solid)",
    x = "Periode (Tahun-Triwulan)",
    y = "Nilai Indeks (2018=100)",
    color = "Pulau"
  ) +
  
  # Mengatur label sumbu-x
  scale_x_discrete(breaks = df_pulau_final$Periode[seq(1, length(unique(df_pulau_final$Periode)), by = 2)]) +
  
  # Tema
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "bottom"
  ) +
  # Memastikan legenda linetype dan size digabung
  guides(linetype = guide_legend(title = "Tipe Data"), 
         size = guide_legend(title = "Tipe Data"))


# Menyimpan grafik
ggsave("grafik_bab_3_3_regional_lengkap.png", plot = grafik_bab_3_3_revisi, width = 12, height = 8, dpi = 300)

print("Grafik Bab 3.3 (Revisi) berhasil disimpan sebagai 'grafik_bab_3_3_regional_lengkap.png'")
print("--- Analisis Bab 3.3 Selesai ---")

