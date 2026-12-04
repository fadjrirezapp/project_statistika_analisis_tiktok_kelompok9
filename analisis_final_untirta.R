# ============================================================
# PBL STATISTIKA - ANALISIS FINAL (56 RESPONDEN)
# Topik: Intensitas Penggunaan Media Sosial dan Konsentrasi Belajar
# Populasi sasaran: Mahasiswa UNTIRTA
# Catatan: gunakan hanya jika seluruh responden benar mahasiswa aktif UNTIRTA.
# Data: data_bersih_media_sosial.csv
# ============================================================

# 1. Instalasi paket (hanya jika belum tersedia)
packages <- c("tidyverse", "psych", "car", "lmtest", "sandwich")
new_packages <- packages[!(packages %in% installed.packages()[, "Package"])]
if (length(new_packages) > 0) install.packages(new_packages)

# 2. Memuat paket
library(tidyverse)
library(psych)
library(car)
library(lmtest)
library(sandwich)

# 3. Impor data
# Pilih file data_bersih_media_sosial.csv saat jendela file muncul.
data <- read.csv(file.choose(), stringsAsFactors = FALSE, check.names = FALSE)

# Pastikan jumlah baris/kolom, nama kolom, dan data kosong
cat("Jumlah responden:", nrow(data), "\n")
cat("Jumlah kolom:", ncol(data), "\n")
cat("Jumlah data kosong:", sum(is.na(data)), "\n")
cat("Duplikat baris identik:", sum(duplicated(data)), "\n")

# 4. Pastikan kolom item berupa numerik dan rentang skala 1-5
item_x1 <- c("x1_durasi_1", "x1_durasi_2")
item_x2 <- c("x2_frekuensi_1", "x2_frekuensi_2")
item_x3 <- c("x3_notifikasi_1", "x3_notifikasi_2", "x3_notifikasi_3")
item_y  <- c("y_konsentrasi_1", "y_konsentrasi_2", "y_konsentrasi_3")
all_items <- c(item_x1, item_x2, item_x3, item_y)

stopifnot(all(all_items %in% names(data)))
data[all_items] <- lapply(data[all_items], as.numeric)
stopifnot(all(unlist(data[all_items]) >= 1 & unlist(data[all_items]) <= 5))

# 5. Hitung skor rata-rata setiap variabel
# Skor tinggi X1/X2/X3 = intensitas/gangguan lebih tinggi.
# Skor tinggi Y = konsentrasi belajar yang dilaporkan lebih tinggi.
data <- data %>%
  mutate(
    x1_durasi = rowMeans(across(all_of(item_x1))),
    x2_frekuensi = rowMeans(across(all_of(item_x2))),
    x3_notifikasi = rowMeans(across(all_of(item_x3))),
    y_konsentrasi = rowMeans(across(all_of(item_y)))
  )

# 6. Profil responden
cat("\nDistribusi program studi:\n")
print(data %>% count(prodi, sort = TRUE))
cat("\nDistribusi angkatan:\n")
print(data %>% count(angkatan, sort = TRUE))
cat("\nDistribusi jenis kelamin:\n")
print(data %>% count(jenis_kelamin, sort = TRUE))

# 7. Statistik deskriptif
variabel <- c("x1_durasi", "x2_frekuensi", "x3_notifikasi", "y_konsentrasi")
stat_deskriptif <- psych::describe(data[variabel])
print(stat_deskriptif)
write.csv(stat_deskriptif, "hasil_statistik_deskriptif.csv")

# 8. Uji validitas dan reliabilitas
# r.drop dari psych::alpha adalah corrected item-total correlation.
# Dengan n=56, r-kritis Pearson (dua arah, alpha 0,05) sekitar 0,263.
alpha_x1 <- psych::alpha(data[item_x1])
alpha_x2 <- psych::alpha(data[item_x2])
alpha_x3 <- psych::alpha(data[item_x3])
alpha_y  <- psych::alpha(data[item_y])

cat("\nRELIABILITAS X1\n"); print(alpha_x1$total); print(alpha_x1$item.stats[, c("r.drop")])
cat("\nRELIABILITAS X2\n"); print(alpha_x2$total); print(alpha_x2$item.stats[, c("r.drop")])
cat("\nRELIABILITAS X3\n"); print(alpha_x3$total); print(alpha_x3$item.stats[, c("r.drop")])
cat("\nRELIABILITAS Y\n");  print(alpha_y$total);  print(alpha_y$item.stats[, c("r.drop")])

# 9. Korelasi antarvariabel
matriks_korelasi <- cor(data[variabel], use = "complete.obs", method = "pearson")
print(round(matriks_korelasi, 3))
write.csv(matriks_korelasi, "matriks_korelasi.csv")

# 10. Regresi linear berganda
model <- lm(y_konsentrasi ~ x1_durasi + x2_frekuensi + x3_notifikasi,
            data = data)
cat("\nHASIL REGRESI OLS\n")
print(summary(model))
cat("\nINTERVAL KEPERCAYAAN 95%\n")
print(confint(model))

# Koefisien terstandarisasi untuk membandingkan skala prediktor
data_z <- data %>%
  mutate(across(all_of(variabel), ~ as.numeric(scale(.x))))
model_standar <- lm(y_konsentrasi ~ x1_durasi + x2_frekuensi + x3_notifikasi,
                    data = data_z)
cat("\nKOEFISIEN TERSTANDARISASI\n")
print(coef(model_standar))

# 11. Uji asumsi dan diagnostik
cat("\nUJI SHAPIRO-WILK (NORMALITAS RESIDUAL)\n")
print(shapiro.test(residuals(model)))

cat("\nUJI BREUSCH-PAGAN (HETEROSKEDASTISITAS)\n")
print(lmtest::bptest(model))

cat("\nVIF (MULTIKOLINEARITAS)\n")
print(car::vif(model))

cat("\nUJI RESET (SPESIFIKASI MODEL)\n")
print(lmtest::resettest(model, power = 2:3, type = "fitted"))

# Breusch-Godfrey ditampilkan sesuai materi; interpretasikan hati-hati
# karena data ini cross-sectional, bukan runtut waktu.
cat("\nUJI BREUSCH-GODFREY (INTERPRETASI TERBATAS UNTUK DATA CROSS-SECTIONAL)\n")
print(lmtest::bgtest(model, order = 1))

# Karena uji Shapiro-Wilk pada data ini menunjukkan residual tidak normal,
# tampilkan juga standard error robust HC3 sebagai pemeriksaan sensitivitas.
cat("\nKOEFISIEN DENGAN STANDARD ERROR ROBUST HC3\n")
print(lmtest::coeftest(model, vcov. = sandwich::vcovHC(model, type = "HC3")))

# 12. Grafik diagnostik regresi
png("plot_diagnostik_regresi.png", width = 1400, height = 1200, res = 160)
par(mfrow = c(2, 2))
plot(model)
dev.off()
par(mfrow = c(1, 1))

# 13. Grafik rata-rata variabel untuk bahan poster
plot_data <- data %>%
  summarise(
    `Durasi (X1)` = mean(x1_durasi),
    `Frekuensi (X2)` = mean(x2_frekuensi),
    `Notifikasi (X3)` = mean(x3_notifikasi),
    `Konsentrasi (Y)` = mean(y_konsentrasi)
  ) %>%
  pivot_longer(everything(), names_to = "variabel", values_to = "rata_rata")

grafik_rata <- ggplot(plot_data, aes(x = variabel, y = rata_rata)) +
  geom_col() +
  coord_cartesian(ylim = c(0, 5)) +
  labs(title = "Rata-rata Skor Setiap Variabel",
       x = NULL, y = "Rata-rata skor (1-5)") +
  theme_minimal(base_size = 12)
ggsave("grafik_rata_rata_variabel.png", grafik_rata, width = 8, height = 5, dpi = 300)

# 14. Simpan data berisi skor variabel
write.csv(data, "data_final_dengan_skor.csv", row.names = FALSE)

cat("\nSelesai. File output tersimpan di working directory R Studio.\n")
