# ==========================================================
# PROYEK VISUALISASI DATA - SDG 9
# Analisis upah tenaga usaha penjualan dan industri mikro-kecil
#
# Sumber utama:
# Upah_Tenaga_Usaha_Penjualan_per_Provinsi (2).xlsx
#
# Sheet dalam workbook:
# 1. "Rata-rata Jenis Pekerjaan" : upah nasional menurut jenis pekerjaan,
#    Februari 2024-2026.
# 2. "Tenaga Usaha Penjualan"   : upah tenaga usaha penjualan per provinsi,
#    Februari 2024-2026.
# 3. "Industri Mikro & Kecil"   : jumlah perusahaan IMK per provinsi,
#    skala mikro dan kecil, 2017-2025.
#
# Visualisasi:
# 1. Bar plot upah menurut jenis pekerjaan (nasional, tahun terbaru)
# 2. Bar plot tren upah tenaga usaha penjualan (nasional, 2024-2026)
# 3. Line plot perkembangan IMK nasional (2017-2025)
# 4. Peta choropleth jumlah IMK per provinsi (2025)
#
# Analisis statistik:
# Statistik deskriptif, uji normalitas Shapiro-Wilk, dan korelasi Spearman
# (beberapa pasangan variabel, termasuk analisis tanpa provinsi di Jawa).
# ==========================================================


# ==========================================================
# 0. MEMANGGIL PACKAGE DAN PENGATURAN
# ==========================================================
library(tidyverse)
library(readxl)
library(scales)
library(sf)
library(stringr)

if (!requireNamespace("classInt", quietly = TRUE)) {
  install.packages("classInt")
}

dir.create("output", showWarnings = FALSE)

# Sesuaikan lokasi file jika file berada di folder lain.
file_data <- "C:/Users/donna/Downloads/Upah_Tenaga_Usaha_Penjualan_per_Provinsi (2).xlsx"
file_peta <- "C:/Users/donna/Downloads/indonesia-38-provinces.geojson"

stopifnot(file.exists(file_data))
stopifnot(file.exists(file_peta))

rentang_imk <- 2017:2025
tahun_upah <- 2024:2026
jenis_pilihan <- "Tenaga Usaha Penjualan"

# Membaca angka dengan format Indonesia.
# Titik dianggap pemisah ribuan dan koma sebagai pemisah desimal.
parse_angka <- function(x) {
  readr::parse_number(
    as.character(x),
    locale = readr::locale(
      decimal_mark = ",",
      grouping_mark = "."
    )
  )
}

tema_proyek <- theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 12),
    plot.title.position = "plot",
    plot.subtitle = element_text(color = "grey30"),
    plot.caption = element_text(color = "grey40", hjust = 0),
    plot.caption.position = "plot",
    panel.grid.minor = element_blank()
  )


# ==========================================================
# 1. MEMBACA DAN MENGOLAH DATA UPAH NASIONAL
# ==========================================================

# Sheet ini berisi upah nasional menurut jenis pekerjaan
# untuk Februari 2024, 2025, dan 2026.

upah_raw <- read_excel(
  file_data,
  sheet = "Rata-rata Jenis Pekerjaan",
  skip = 5,
  col_names = FALSE,
  col_types = "text"
)

upah_jenis <- upah_raw %>%
  select(1:4) %>%
  set_names(c("jenis_pekerjaan", "2024", "2025", "2026")) %>%
  filter(
    !is.na(jenis_pekerjaan),
    str_squish(jenis_pekerjaan) != ""
  ) %>%
  mutate(
    jenis_pekerjaan = str_squish(jenis_pekerjaan)
  ) %>%
  pivot_longer(
    cols = c("2024", "2025", "2026"),
    names_to = "tahun",
    values_to = "upah"
  ) %>%
  mutate(
    tahun = as.integer(tahun),
    upah = parse_angka(upah)
  ) %>%
  filter(!is.na(upah))

cat("\nData upah nasional menurut jenis pekerjaan:\n")
print(upah_jenis)


# ==========================================================
# 2. MEMBACA DAN MENGOLAH DATA UPAH PER PROVINSI
# ==========================================================

# Diimpor 38 provinsi; baris rata-rata nasional tidak dibaca.
# Kolom: provinsi, upah 2024, upah 2025, upah 2026.

upah_prov <- read_excel(
  file_data,
  sheet = "Tenaga Usaha Penjualan",
  range = "A6:D43",
  col_names = c("provinsi", "w24", "w25", "w26"),
  col_types = c("text", "numeric", "numeric", "numeric")
)

cat("\nPemeriksaan data upah per provinsi:\n")
cat("Jumlah provinsi:", nrow(upah_prov), "\n")
print(colSums(is.na(upah_prov)))


# ==========================================================
# 3. MEMBACA DAN MENGOLAH DATA IMK 2017-2025
# ==========================================================

# Header IMK terdiri atas dua baris:
# Baris 4 berisi skala usaha (Mikro/Kecil).
# Baris 5 berisi tahun.
# Data dimulai dari baris 6.

header_imk <- read_excel(
  file_data,
  sheet = "Industri Mikro & Kecil",
  range = cell_rows(4:5),
  col_names = FALSE,
  col_types = "text"
)

kamus_imk <- tibble(
  kolom = paste0("k", seq_len(ncol(header_imk))),
  skala = unlist(header_imk[1, ], use.names = FALSE),
  tahun = unlist(header_imk[2, ], use.names = FALSE)
) %>%
  fill(skala, .direction = "down") %>%
  filter(!is.na(tahun), str_squish(tahun) != "") %>%
  mutate(
    tahun = as.integer(parse_angka(tahun)),
    skala = str_to_lower(str_squish(skala))
  ) %>%
  filter(!is.na(tahun))

imk_raw <- read_excel(
  file_data,
  sheet = "Industri Mikro & Kecil",
  range = "A6:T44",
  col_names = FALSE,
  col_types = "text"
)

names(imk_raw) <- paste0("k", seq_len(ncol(imk_raw)))

imk_prov <- imk_raw %>%
  rename(provinsi = k1) %>%
  filter(
    !is.na(provinsi),
    str_squish(provinsi) != ""
  ) %>%
  mutate(provinsi = str_squish(provinsi)) %>%
  pivot_longer(
    cols = -provinsi,
    names_to = "kolom",
    values_to = "jumlah"
  ) %>%
  inner_join(kamus_imk, by = "kolom") %>%
  mutate(
    jumlah = parse_angka(jumlah),
    # Nilai 0 pada provinsi pemekaran Papua diperlakukan sebagai
    # data belum tersedia, bukan sebagai jumlah perusahaan nol.
    jumlah = na_if(jumlah, 0)
  ) %>%
  select(provinsi, skala, tahun, jumlah)

cat("\nPemeriksaan data IMK:\n")
print(count(imk_prov, skala, tahun))


# ==========================================================
# 4. DATA IMK NASIONAL DAN LINE PLOT 2017-2025
# ==========================================================

# Menggunakan baris INDONESIA sebagaimana diterbitkan BPS.

imk_nasional <- imk_prov %>%
  filter(
    str_to_upper(provinsi) == "INDONESIA",
    tahun %in% rentang_imk
  ) %>%
  pivot_wider(
    names_from = skala,
    values_from = jumlah
  ) %>%
  select(tahun, mikro, kecil) %>%
  arrange(tahun)

cat("\nData IMK nasional:\n")
print(imk_nasional)

write_csv(
  imk_nasional,
  "output/imk_nasional_mikro_kecil.csv"
)

imk_long <- imk_nasional %>%
  pivot_longer(
    cols = c(mikro, kecil),
    names_to = "skala",
    values_to = "jumlah"
  ) %>%
  mutate(
    skala = factor(
      skala,
      levels = c("mikro", "kecil"),
      labels = c("Industri Mikro", "Industri Kecil")
    ),
    label = ifelse(
      is.na(jumlah),
      NA,
      format(
        round(jumlah / 1000),
        big.mark = ".",
        decimal.mark = ","
      )
    )
  ) %>%
  complete(tahun = rentang_imk, skala)

tahun_tidak_ada <- setdiff(rentang_imk, imk_nasional$tahun)

catatan_imk <- if (length(tahun_tidak_ada) > 0) {
  paste0(
    "Data tahun ",
    paste(tahun_tidak_ada, collapse = ", "),
    " tidak tersedia."
  )
} else {
  ""
}

p_line <- ggplot(
  imk_long,
  aes(x = tahun, y = jumlah, color = skala)
) +
  geom_line(linewidth = 1.2, na.rm = TRUE) +
  geom_point(size = 3, na.rm = TRUE) +
  geom_text(
    aes(label = label),
    vjust = -1.1,
    size = 3.3,
    na.rm = TRUE,
    show.legend = FALSE
  ) +
  facet_wrap(
    ~ skala,
    ncol = 1,
    scales = "free_y"
  ) +
  scale_color_manual(
    values = c(
      "Industri Mikro" = "#1F6FB2",
      "Industri Kecil" = "#D9822B"
    ),
    guide = "none"
  ) +
  scale_x_continuous(breaks = rentang_imk) +
  scale_y_continuous(
    labels = label_number(big.mark = ".", decimal.mark = ","),
    expand = expansion(mult = c(0.1, 0.18))
  ) +
  labs(
    title = str_wrap(
      paste0(
        "Perkembangan Jumlah Perusahaan Industri Mikro dan Kecil di Indonesia, ",
        min(rentang_imk), "-", max(rentang_imk)
      ),
      70
    ),
    subtitle = "Label titik dalam ribu unit. Skala sumbu Y tiap panel berbeda.",
    x = "Tahun",
    y = "Jumlah perusahaan (unit)",
    caption = str_wrap(
      trimws(paste("Sumber: Badan Pusat Statistik (BPS), diolah.", catatan_imk)),
      90
    )
  ) +
  tema_proyek +
  theme(
    strip.text = element_text(face = "bold", hjust = 0, size = 12),
    panel.grid.major.x = element_blank(),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

print(p_line)

ggsave(
  "output/line_plot_imk_terpisah.png",
  p_line,
  width = 11,
  height = 8,
  dpi = 300
)


# ==========================================================
# 5. DUA BAR PLOT UPAH NASIONAL
# ==========================================================

sumber_upah <- paste(
  "Sumber: Badan Pusat Statistik (BPS),",
  "Survei Angkatan Kerja Nasional (Sakernas), diolah.",
  "Upah nominal (harga berlaku)."
)

# ----------------------------------------------------------
# 5A. BAR PLOT UPAH MENURUT JENIS PEKERJAAN TAHUN TERBARU
# ----------------------------------------------------------

tahun_terbaru <- max(upah_jenis$tahun, na.rm = TRUE)

barA <- upah_jenis %>%
  filter(
    tahun == tahun_terbaru,
    !str_detect(jenis_pekerjaan, regex("^Jumlah", ignore_case = TRUE)),
    !is.na(upah)
  )

p_barA <- ggplot(
  barA,
  aes(x = upah, y = reorder(jenis_pekerjaan, upah))
) +
  geom_col(fill = "#1F6FB2", width = 0.75) +
  geom_text(
    aes(
      label = paste0(
        "Rp",
        comma(upah, accuracy = 1, big.mark = ".", decimal.mark = ",")
      )
    ),
    hjust = -0.05,
    size = 3.6
  ) +
  scale_x_continuous(
    labels = label_number(big.mark = ".", decimal.mark = ","),
    expand = expansion(mult = c(0, 0.25))
  ) +
  scale_y_discrete(labels = label_wrap(35)) +
  labs(
    title = str_wrap(
      paste(
        "Rata-rata Upah/Gaji Bersih Sebulan menurut Jenis Pekerjaan Utama, Februari",
        tahun_terbaru
      ),
      70
    ),
    x = "Rata-rata upah (rupiah)",
    y = NULL,
    caption = str_wrap(sumber_upah, 90)
  ) +
  tema_proyek +
  theme(panel.grid.major.y = element_blank())

print(p_barA)

ggsave(
  "output/bar_plot_upah_A.png",
  p_barA,
  width = 11,
  height = 6.5,
  dpi = 300
)


# ----------------------------------------------------------
# 5B. BAR PLOT UPAH TENAGA USAHA PENJUALAN 2024-2026
# ----------------------------------------------------------

barB <- upah_jenis %>%
  filter(
    jenis_pekerjaan == jenis_pilihan,
    tahun %in% tahun_upah,
    !is.na(upah)
  ) %>%
  arrange(tahun)

cat("\nData upah tenaga usaha penjualan:\n")
print(barB)

p_barB <- ggplot(
  barB,
  aes(x = factor(tahun), y = upah)
) +
  geom_col(fill = "#1F6FB2", width = 0.7) +
  geom_text(
    aes(
      label = paste0(
        "Rp",
        comma(upah, accuracy = 1, big.mark = ".", decimal.mark = ",")
      )
    ),
    vjust = -0.4,
    size = 3.8
  ) +
  scale_y_continuous(
    labels = label_number(big.mark = ".", decimal.mark = ","),
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    title = str_wrap(
      paste(
        "Rata-rata Upah/Gaji Bersih Sebulan:",
        jenis_pilihan,
        "(Februari, Nasional)"
      ),
      70
    ),
    x = "Tahun",
    y = "Rata-rata upah (rupiah)",
    caption = str_wrap(sumber_upah, 90)
  ) +
  tema_proyek +
  theme(panel.grid.major.x = element_blank())

print(p_barB)

ggsave(
  "output/bar_plot_upah_B.png",
  p_barB,
  width = 10,
  height = 6,
  dpi = 300
)


# ==========================================================
# 6. MENGGABUNGKAN DATA IMK DAN UPAH PER PROVINSI
# ==========================================================

# Mengambil mikro & kecil tahun 2024 dan 2025 dari data IMK
# yang sudah diolah (format long), lalu dipivot ke format wide.

imk_corr <- imk_prov %>%
  filter(
    tahun %in% c(2024, 2025),
    str_to_upper(provinsi) != "INDONESIA"
  ) %>%
  mutate(kolom = paste0(skala, tahun - 2000)) %>%
  select(provinsi, kolom, jumlah) %>%
  pivot_wider(names_from = kolom, values_from = jumlah)

# Gabungkan dengan upah per provinsi
d <- upah_prov %>%
  left_join(imk_corr, by = "provinsi") %>%
  mutate(
    imk24 = mikro24 + kecil24,
    imk25 = mikro25 + kecil25
  )

stopifnot(nrow(d) == 38)

cat("\nPemeriksaan data gabungan:\n")
cat("Jumlah provinsi:", nrow(d), "\n")
print(colSums(is.na(d)))


# ==========================================================
# 7. ANALISIS STATISTIK KORELASI SPEARMAN
# ==========================================================

cat("\nStatistik deskriptif total IMK 2025:\n")
print(summary(d$imk25))

cat("\nUji normalitas Shapiro-Wilk (log10 IMK 2025):\n")
print(shapiro.test(log10(d$imk25)))

# Fungsi bantu korelasi Spearman
sp <- function(x, y, label) {
  ok <- complete.cases(x, y)
  t <- cor.test(x[ok], y[ok], method = "spearman", exact = FALSE)
  data.frame(
    pasangan = label,
    n = sum(ok),
    rho = unname(t$estimate),
    p = t$p.value
  )
}

# Provinsi di Jawa (untuk analisis tanpa Jawa)
java <- c("DKI JAKARTA", "JAWA BARAT", "JAWA TENGAH",
          "DI YOGYAKARTA", "JAWA TIMUR", "BANTEN")
luar <- !(d$provinsi %in% java)

hasil <- rbind(
  sp(d$w25, d$imk25,   "Upah 2025 x IMK 2025 (utama)"),
  sp(d$w26, d$imk25,   "Upah 2026 x IMK 2025"),
  sp(d$w24, d$imk24,   "Upah 2024 x IMK 2024"),
  sp(d$w25, d$mikro25, "Upah 2025 x mikro 2025"),
  sp(d$w25, d$kecil25, "Upah 2025 x kecil 2025"),
  sp(d$w25[luar], d$imk25[luar], "Upah 2025 x IMK 2025 (tanpa Jawa)")
)

cat("\nHasil korelasi Spearman:\n")
print(hasil, digits = 3)

write_csv(hasil, "output/hasil_korelasi_spearman.csv")


# ==========================================================
# 8. PETA CHOROPLETH PERSEBARAN IMK TAHUN 2025
# ==========================================================

# Data peta menggunakan total IMK 2025 yang sudah diolah
# dari sheet "Industri Mikro & Kecil" pada workbook utama.

data_industri <- imk_prov %>%
  filter(
    tahun == 2025,
    str_to_upper(provinsi) != "INDONESIA"
  ) %>%
  pivot_wider(names_from = skala, values_from = jumlah) %>%
  mutate(Total_IMK = mikro + kecil) %>%
  select(provinsi, Total_IMK) %>%
  rename(total = Total_IMK) %>%
  filter(!is.na(total))

# Fungsi untuk menyeragamkan nama provinsi.
kunci_provinsi <- function(x) {
  x <- toupper(str_squish(as.character(x)))
  x <- str_replace_all(x, "DAERAH ISTIMEWA", "DI")
  x <- str_replace_all(x, "DAERAH KHUSUS IBUKOTA", "DKI")
  x <- str_replace_all(x, "KEPULAUAN", "KEP")
  x <- str_replace_all(x, "[^A-Z]", "")
  
  x <- case_when(
    x %in% c("NANGGROEACEHDARUSSALAM", "NAD") ~ "ACEH",
    x == "BANGKABELITUNG" ~ "KEPBANGKABELITUNG",
    x == "YOGYAKARTA" ~ "DIYOGYAKARTA",
    TRUE ~ x
  )
  
  return(x)
}

data_industri <- data_industri %>%
  mutate(kunci = kunci_provinsi(provinsi))

peta_indonesia <- st_read(
  file_peta,
  quiet = TRUE
) %>%
  st_make_valid()

if (!"PROVINSI" %in% names(peta_indonesia)) {
  stop(
    paste(
      "Kolom PROVINSI tidak ditemukan dalam GeoJSON.",
      "Periksa nama kolom atribut pada file peta."
    )
  )
}

peta_indonesia <- peta_indonesia %>%
  mutate(kunci = kunci_provinsi(PROVINSI))

cat("\nProvinsi Excel yang tidak cocok dengan peta:\n")
print(setdiff(data_industri$kunci, peta_indonesia$kunci))

cat("\nProvinsi peta yang tidak cocok dengan Excel:\n")
print(setdiff(peta_indonesia$kunci, data_industri$kunci))

cat("Jumlah provinsi dalam data IMK:", nrow(data_industri), "\n")

peta <- peta_indonesia %>%
  left_join(
    data_industri %>% select(kunci, total),
    by = "kunci"
  )

cat("Jumlah wilayah pada peta:", nrow(peta), "\n")
cat("Jumlah nilai total yang kosong pada peta:", sum(is.na(peta$total)), "\n")

if (nrow(peta) != 38 || anyNA(peta$total)) {
  stop(
    paste(
      "Pencocokan data peta belum berhasil untuk 38 provinsi.",
      "Periksa daftar nama provinsi yang tidak cocok pada output console."
    )
  )
}

# Klasifikasi Natural Breaks (Jenks).
hasil_jenks <- classInt::classIntervals(
  peta$total,
  n = 3,
  style = "jenks"
)

batas_jenks <- hasil_jenks$brks

cat("\nBatas klasifikasi Jenks:\n")
print(batas_jenks)

peta <- peta %>%
  mutate(
    kelompok = cut(
      total,
      breaks = batas_jenks,
      include.lowest = TRUE,
      labels = c("Sedikit", "Sedang", "Banyak")
    )
  )

peta <- peta %>%
  group_by(kelompok) %>%
  mutate(
    intensitas = if (max(total) == min(total)) {
      0.5
    } else {
      (total - min(total)) / (max(total) - min(total))
    }
  ) %>%
  ungroup()

warna_hijau <- col_numeric(
  palette = c("#D9F0D3", "#41AB5D", "#005A32"),
  domain = c(0, 1)
)

warna_biru <- col_numeric(
  palette = c("#DEEBF7", "#3182BD", "#08306B"),
  domain = c(0, 1)
)

warna_merah <- col_numeric(
  palette = c("#FEE0D2", "#FB6A4A", "#99000D"),
  domain = c(0, 1)
)

peta <- peta %>%
  mutate(
    warna = case_when(
      kelompok == "Sedikit" ~ warna_hijau(intensitas),
      kelompok == "Sedang" ~ warna_biru(intensitas),
      kelompok == "Banyak" ~ warna_merah(intensitas)
    )
  )

label_sedikit <- paste0(
  "Sedikit (Hijau): ",
  format(round(batas_jenks[1]), big.mark = "."),
  " - ",
  format(round(batas_jenks[2]), big.mark = ".")
)

label_sedang <- paste0(
  "Sedang (Biru): ",
  format(round(batas_jenks[2]), big.mark = "."),
  " - ",
  format(round(batas_jenks[3]), big.mark = ".")
)

label_banyak <- paste0(
  "Banyak (Merah): ",
  format(round(batas_jenks[3]), big.mark = "."),
  " - ",
  format(round(batas_jenks[4]), big.mark = ".")
)

p_choro <- ggplot() +
  geom_sf(
    data = peta,
    aes(fill = warna),
    color = "white",
    linewidth = 0.25
  ) +
  scale_fill_identity(
    name = "Jumlah Perusahaan",
    guide = "legend",
    breaks = c("#99000D", "#08306B", "#005A32"),
    labels = c(label_banyak, label_sedang, label_sedikit)
  ) +
  labs(
    title = "Persebaran Jumlah Perusahaan Industri Mikro dan Kecil",
    subtitle = "Menurut Provinsi di Indonesia Tahun 2025",
    caption = paste(
      "Gradasi warna terang ke gelap menunjukkan peningkatan jumlah perusahaan",
      "dalam masing-masing kelompok."
    )
  ) +
  theme_void() +
  theme(
    plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 10, hjust = 0.5),
    plot.caption = element_text(size = 9, hjust = 0),
    plot.title.position = "plot",
    legend.position = "right",
    legend.title = element_text(size = 10, face = "bold"),
    legend.text = element_text(size = 9)
  )

print(p_choro)

ggsave(
  "output/Peta_Industri_Mikro_Kecil_2025.png",
  p_choro,
  width = 12,
  height = 8,
  dpi = 300
)

# Ringkasan klasifikasi peta.
ringkasan_peta <- peta %>%
  st_drop_geometry() %>%
  group_by(kelompok) %>%
  summarise(
    Jumlah_Provinsi = n(),
    Minimum = min(total),
    Maksimum = max(total),
    .groups = "drop"
  )

cat("\nRingkasan klasifikasi peta:\n")
print(ringkasan_peta)

cat("\nUrutan provinsi berdasarkan jumlah IMK:\n")
peta %>%
  st_drop_geometry() %>%
  select(PROVINSI, total, kelompok, intensitas) %>%
  arrange(desc(total)) %>%
  print(n = 38)


# ==========================================================
# 9. ANALISIS TREN LINEAR IMK NASIONAL
# ==========================================================

# Analisis tren dilakukan terpisah untuk industri mikro dan kecil.
# Model ini menggambarkan kecenderungan linear jumlah perusahaan
# berdasarkan tahun, bukan hubungan sebab-akibat.

tren_mikro <- lm(mikro ~ tahun, data = imk_nasional)
tren_kecil <- lm(kecil ~ tahun, data = imk_nasional)

cat("\nHasil regresi tren linear industri mikro:\n")
print(summary(tren_mikro))

cat("\nHasil regresi tren linear industri kecil:\n")
print(summary(tren_kecil))


# ==========================================================
# 10. SELESAI
# ==========================================================

cat("\nSeluruh analisis dan visualisasi selesai.\n")
cat("Seluruh hasil tersimpan dalam folder output.\n")

