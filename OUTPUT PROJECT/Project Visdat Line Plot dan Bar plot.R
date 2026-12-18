# ==========================================================
# Proyek Visualisasi Data - SDG 9
# Hasil: line plot IMK, bar plot upah A dan B 
# ==========================================================


# ---- 1. Persiapan ----
# install.packages(c("tidyverse", "readxl", "scales"))

library(tidyverse)   # memuat ggplot2, dplyr, tidyr, dll.
library(readxl)
library(scales)

dir.create("output", showWarnings = FALSE)
dir.create("data", showWarnings = FALSE)


# ---- 2. Pengaturan ----
file_data <- "C:/Users/asus_/Downloads/Upah_Tenaga_Usaha_Penjualan_per_Provinsi (2).xlsx"

rentang <- 2017:2025                  # rentang tahun line plot
pilih   <- "Tenaga Usaha Penjualan"   # jenis pekerjaan untuk bar B
tahun_B <- 2024:2026                  # tahun yang ditampilkan di bar B

# Fungsi baca sheet: judul di baris 1-2, header baris 4-5, data mulai baris 6
baca_sheet <- function(sheet) {
  read_excel(file_data, sheet = sheet, skip = 5, col_names = FALSE,
             col_types = "text")
}

# Tema yang dipakai di semua grafik
tema <- theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold", size = 12),
        plot.title.position = "plot",
        plot.caption = element_text(color = "grey40", hjust = 0),
        plot.caption.position = "plot",
        panel.grid.minor = element_blank())


# ---- 3. Data Upah per Jenis Pekerjaan ----
upah <- baca_sheet("Rata-rata Jenis Pekerjaan") |>
  select(1:4) |>
  set_names(c("jenis_pekerjaan", "2024", "2025", "2026")) |>
  filter(!is.na(jenis_pekerjaan)) |>
  pivot_longer(-jenis_pekerjaan, names_to = "tahun", values_to = "upah") |>
  mutate(tahun = as.integer(tahun),
         upah  = suppressWarnings(as.numeric(upah)))

upah
count(upah, tahun)


# ---- 4. Data Industri Mikro dan Kecil per Provinsi ----
# Header ada 2 baris: baris 4 = skala usaha, baris 5 = tahun
hdr <- read_excel(file_data, sheet = "Industri Mikro & Kecil",
                  range = cell_rows(4:5), col_names = FALSE,
                  col_types = "text")

kamus <- tibble(kolom = paste0("k", 1:ncol(hdr)),
                skala = unlist(hdr[1, ], use.names = FALSE),
                tahun = unlist(hdr[2, ], use.names = FALSE)) |>
  fill(skala, .direction = "down") |>   # isi sel gabungan ke kanan
  filter(!is.na(tahun)) |>              # buang kolom provinsi dan kolom pemisah
  mutate(tahun = as.integer(as.numeric(tahun)),
         skala = str_to_lower(skala))

kamus

imk_raw <- baca_sheet("Industri Mikro & Kecil")
names(imk_raw) <- paste0("k", 1:ncol(imk_raw))

# Angka 0 pada provinsi pemekaran berarti provinsi belum ada, diganti NA
imk <- imk_raw |>
  rename(provinsi = k1) |>
  filter(!is.na(provinsi)) |>
  pivot_longer(-provinsi, names_to = "kolom", values_to = "jumlah") |>
  inner_join(kamus, by = "kolom") |>
  mutate(jumlah = suppressWarnings(as.numeric(jumlah)),
         jumlah = na_if(jumlah, 0)) |>
  select(provinsi, skala, tahun, jumlah)

imk
count(imk, skala, tahun)

# Data nasional: pakai baris "INDONESIA" sebagaimana diterbitkan BPS
imk_nas <- imk |>
  filter(provinsi == "INDONESIA", tahun %in% rentang) |>
  pivot_wider(names_from = skala, values_from = jumlah) |>
  select(tahun, mikro, kecil) |>
  arrange(tahun)

imk_nas   # harus 9 baris (2017-2025)
write_csv(imk_nas, "data/imk_nasional_mikro_kecil.csv")


# ---- 5. Line Plot Industri Mikro dan Kecil ----
sumber_imk <- "Sumber: Badan Pusat Statistik (BPS), diolah."

# Tahun yang hilang menjadi NA, sehingga garis terputus
imk_long <- imk_nas |>
  pivot_longer(c(mikro, kecil), names_to = "skala", values_to = "jumlah") |>
  mutate(skala = factor(skala, levels = c("mikro", "kecil"),
                        labels = c("Industri Mikro", "Industri Kecil"))) |>
  complete(tahun = rentang, skala) |>
  mutate(label = ifelse(is.na(jumlah), NA,
                        format(round(jumlah / 1000), big.mark = ".", decimal.mark = ",")))

imk_long

# Dua panel dengan skala sumbu Y masing-masing, karena jumlah mikro dan kecil
# berbeda sekitar sepuluh kali lipat
p_line <- ggplot(imk_long, aes(x = tahun, y = jumlah, color = skala)) +
  geom_line(linewidth = 1.2, na.rm = TRUE) +
  geom_point(size = 3, na.rm = TRUE) +
  geom_text(aes(label = label), vjust = -1.1, size = 3.3, na.rm = TRUE) +
  facet_wrap(~ skala, ncol = 1, scales = "free_y") +
  scale_color_manual(values = c("Industri Mikro" = "#1F6FB2",
                                "Industri Kecil" = "#D9822B"), guide = "none") +
  scale_x_continuous(breaks = rentang) +
  scale_y_continuous(labels = label_number(big.mark = ".", decimal.mark = ","),
                     expand = expansion(mult = c(0.1, 0.18))) +
  labs(
    title = str_wrap(paste0("Perkembangan Jumlah Perusahaan Industri Mikro dan Kecil di Indonesia, ",
                            min(rentang), "-", max(rentang)), 70),
    subtitle = "Label titik dalam ribu unit. Skala sumbu Y tiap panel berbeda.",
    x = "Tahun", y = "Jumlah perusahaan (unit)",
    caption = sumber_imk
  ) +
  tema +
  theme(strip.text = element_text(face = "bold", hjust = 0, size = 12),
        plot.subtitle = element_text(color = "grey30"),
        panel.grid.major.x = element_blank(),
        axis.text.x = element_text(angle = 45, hjust = 1))

p_line
ggsave("output/line_plot_imk_terpisah.png", p_line, width = 11, height = 8, dpi = 300)


# ---- 6. Bar Plot Upah ----
sumber_upah <- "Sumber: Badan Pusat Statistik (BPS), Survei Angkatan Kerja Nasional (Sakernas), diolah. Upah nominal (harga berlaku)."

# ---- 6.1 Bar A: antarjenis pekerjaan pada tahun terakhir ----
thn <- max(upah$tahun[!is.na(upah$upah)])
thn

barA <- upah |>
  filter(tahun == thn, !str_detect(jenis_pekerjaan, "^Jumlah"), !is.na(upah))

barA

# Diurutkan dari terbesar; sumbu dimulai dari nol
p_barA <- ggplot(barA, aes(x = upah, y = reorder(jenis_pekerjaan, upah))) +
  geom_col(fill = "#1F6FB2", width = 0.75) +
  geom_text(aes(label = paste0("Rp", comma(upah, accuracy = 1, big.mark = ".", decimal.mark = ","))),
            hjust = -0.05, size = 3.6) +
  scale_x_continuous(labels = label_number(big.mark = ".", decimal.mark = ","),
                     expand = expansion(mult = c(0, 0.25))) +
  scale_y_discrete(labels = label_wrap(35)) +
  labs(
    title = str_wrap(paste("Rata-rata Upah/Gaji Bersih Sebulan menurut Jenis Pekerjaan Utama, Februari", thn), 70),
    x = "Rata-rata upah (rupiah)", y = NULL,
    caption = str_wrap(sumber_upah, 90)
  ) +
  tema +
  theme(panel.grid.major.y = element_blank())

p_barA
ggsave("output/bar_plot_upah_A.png", p_barA, width = 11, height = 6.5, dpi = 300)

# ---- 6.2 Bar B: satu jenis pekerjaan, Februari tiap tahun ----
barB <- upah |>
  filter(jenis_pekerjaan == pilih, tahun %in% tahun_B, !is.na(upah)) |>
  arrange(tahun)

barB

# Sumbu Y dimulai dari nol agar selisih antartahun tidak tampak berlebihan
p_barB <- ggplot(barB, aes(x = factor(tahun), y = upah)) +
  geom_col(fill = "#1F6FB2", width = 0.7) +
  geom_text(aes(label = paste0("Rp", comma(upah, accuracy = 1, big.mark = ".", decimal.mark = ","))),
            vjust = -0.4, size = 3.8) +
  scale_y_continuous(labels = label_number(big.mark = ".", decimal.mark = ","),
                     expand = expansion(mult = c(0, 0.12))) +
  labs(
    title = str_wrap(paste("Rata-rata Upah/Gaji Bersih Sebulan:", pilih, "(Februari, Nasional)"), 70),
    x = "Tahun", y = "Rata-rata upah (rupiah)",
    caption = str_wrap(sumber_upah, 90)
  ) +
  tema +
  theme(panel.grid.major.x = element_blank())

p_barB
ggsave("output/bar_plot_upah_B.png", p_barB, width = 10, height = 6, dpi = 300)
