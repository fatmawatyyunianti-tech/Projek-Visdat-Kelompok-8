# ==========================================================
# 4.3 Hasil Analisis Statistik
# Rumusan masalah 5: hubungan jumlah industri mikro-kecil (IMK) dengan upah
# tenaga usaha penjualan antarprovinsi -> korelasi Spearman
# Letakkan file xlsx di folder yang sama dengan skrip ini.
# ==========================================================
library(readxl)
library(dplyr)
library(tidyr)

f <- "C:/Users/asus_/Downloads/Upah_Tenaga_Usaha_Penjualan_per_Provinsi (2) (1).xlsx"

# ---- 1. Impor data (38 provinsi; baris rata-rata nasional tidak dibaca) ----
upah <- read_excel(f, sheet = "Tenaga Usaha Penjualan", range = "A6:D43",
                   col_names = c("provinsi", "w24", "w25", "w26"),
                   col_types = c("text", "numeric", "numeric", "numeric"))

ind_raw <- read_excel(f, sheet = "Industri Mikro & Kecil", range = "A6:T43",
                      col_names = FALSE, col_types = c("text", rep("numeric", 19)))
# kolom: 1 = provinsi; 9 = mikro 2024; 10 = mikro 2025; 19 = kecil 2024; 20 = kecil 2025
ind <- ind_raw[, c(1, 9, 10, 19, 20)]
names(ind) <- c("provinsi", "mikro24", "mikro25", "kecil24", "kecil25")

d <- upah |>
  left_join(ind, by = "provinsi") |>
  mutate(imk24 = mikro24 + kecil24,
         imk25 = mikro25 + kecil25)

stopifnot(nrow(d) == 38)
colSums(is.na(d))   # missing value: w24 = 2, w25 = 1

# ---- 2. Asumsi: jumlah IMK sangat miring -> korelasi peringkat (Spearman) ----
summary(d$imk25)
shapiro.test(log10(d$imk25))$p.value      # 0.028 -> tidak normal walau di-log

# ---- 3. Korelasi Spearman ----
sp <- function(x, y, label) {
  ok <- complete.cases(x, y)
  t <- cor.test(x[ok], y[ok], method = "spearman", exact = FALSE)
  data.frame(pasangan = label, n = sum(ok), rho = unname(t$estimate), p = t$p.value)
}
java <- c("DKI JAKARTA", "JAWA BARAT", "JAWA TENGAH", "DI YOGYAKARTA", "JAWA TIMUR", "BANTEN")
luar <- !(d$provinsi %in% java)

hasil <- rbind(
  sp(d$w25, d$imk25,   "Upah 2025 x IMK 2025 (utama)"),
  sp(d$w24, d$imk24,   "Upah 2024 x IMK 2024"),
  sp(d$w25, d$mikro25, "Upah 2025 x mikro 2025"),
  sp(d$w25, d$kecil25, "Upah 2025 x kecil 2025"),
  sp(d$w25[luar], d$imk25[luar], "Upah 2025 x IMK 2025 (tanpa Jawa)")
)
print(hasil, digits = 3)

# diagram pencar (untuk memeriksa pola monoton; skala log pada sumbu x)
plot(d$imk25, d$w25, log = "x", xlab = "Jumlah IMK 2025 (unit, skala log)",
     ylab = "Upah tenaga usaha penjualan Feb 2025 (Rp)", pch = 19)

