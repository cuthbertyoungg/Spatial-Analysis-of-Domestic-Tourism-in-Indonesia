
library(sf)
library(tidyverse)
library(stringr)
library(GWmodel)
library(spdep)
library(readxl) 



XLSX_FILENAME <- "~/docs/spatial chelsea/data_Lengkap (1).xlsx"
SHAPEFILE_NAME <- "~/docs/spatial chelsea/gadm41_IDN_1.shp"



data_tabular <- read_excel(XLSX_FILENAME)
peta_provinsi <- st_read(SHAPEFILE_NAME)

# --- 1.3 Perbaikan Nama Provinsi ---
# Membersihkan dan menstandardisasi nama provinsi agar sesuai antara data tabular dan shapefile.
data_tabular_fixed <- data_tabular %>%
  mutate(
    Provinsi_Clean = case_when(
      Provinsi == "KEP. BANGKA BELITUNG" ~ "Bangka Belitung",
      Provinsi == "DKI JAKARTA"          ~ "Jakarta Raya",
      Provinsi == "KEP. RIAU"            ~ "Kepulauan Riau",
      Provinsi == "DI YOGYAKARTA"        ~ "Yogyakarta",
      TRUE ~ as.character(Provinsi)
    ),
    Provinsi_Clean = str_to_title(Provinsi_Clean)
  )

# --- 1.4 Memproses dan Menyeragamkan Skala Variabel ---
# Membuat variabel baru dan melakukan standardisasi (scaling).
data_processed <- data_tabular_fixed %>%
  mutate(
    Total_Penumpang = Datang + Berangkat,
    Total_Pengeluaran = Makro + Kecil
  ) %>%
  mutate(
    Total_Penumpang_Scaled = as.numeric(scale(Total_Penumpang)),
    Total_Pengeluaran_Scaled = as.numeric(scale(Total_Pengeluaran))
  ) %>%
  # Menggunakan backticks (`) untuk merujuk ke kolom "total_wis" tetap merupakan praktik terbaik.
  dplyr::select(Provinsi_Clean, `total_wis`, Total_Penumpang_Scaled, Total_Pengeluaran_Scaled)

# --- 1.5 Join Data Spasial dan Tabular ---
# Menggabungkan data geografis dari shapefile dengan data tabular yang sudah diproses.
data.spasial <- peta_provinsi %>%
  left_join(data_processed, by = c("NAME_1" = "Provinsi_Clean")) %>%
  filter(!is.na(`total_wis`))

# Verifikasi hasil join
print(paste("Jumlah provinsi yang berhasil digabungkan:", nrow(data.spasial)))

# Mengubah dari format 'sf' ke 'Spatial' yang dibutuhkan oleh paket GWmodel.
data_sp <- as(data.spasial, "Spatial")

# --- 1.6 Membuat Matriks Jarak (Distance Matrix) ---
coords <- sp::coordinates(data_sp)
dMat <- GWmodel::gw.dist(dp.locat = coords, longlat = TRUE)



#  PEMODELAN SPASIAL
formula_scaled <- `total_wis` ~ Total_Penumpang_Scaled + Total_Pengeluaran_Scaled

# --- 2.1 OLS (Ordinary Least Squares) sebagai Benchmark ---
ols.model <- lm(formula_scaled, data = data.spasial)
print("--- Hasil Model OLS (Benchmark) ---")
summary(ols.model)

# --- 2.2 GWR (Geographically Weighted Regression) ---
print("--- Mencari Bandwidth Optimal untuk GWR (CV) ---")
bw_gwr <- bw.gwr(formula_scaled, data = data_sp, dMat = dMat, approach = "CV", kernel = "bisquare", adaptive = TRUE)

print("--- Menjalankan Model GWR ---")
gwr.model <- gwr.basic(formula_scaled, data = data_sp, dMat = dMat, bw = bw_gwr, kernel = "bisquare", adaptive = TRUE)
print("--- Hasil Model GWR ---")
print(gwr.model)

# --- 2.3 GWPR (Geographically Weighted Poisson Regression) ---
print("--- Mencari Bandwidth Optimal untuk GWPR (AICc) ---")
bw_gwpr <- bw.ggwr(formula_scaled, data = data_sp, dMat = dMat, family = "poisson", approach = "AICc", adaptive = TRUE, kernel = "bisquare")
print(paste("Bandwidth adaptif optimal untuk GWPR:", bw_gwpr))

print("--- Menjalankan Model GWPR ---")
gwpr.model <- gwr.generalised(formula_scaled, data = data_sp, dMat = dMat, family = "poisson", bw = bw_gwpr, adaptive = TRUE, kernel = "bisquare")
print("--- Hasil Model GWPR ---")
print(gwpr.model)
# Ambil koefisien lokal
koefisien_gwpr <- gwpr.model$SDF@data

# Gabungkan dengan nama provinsi
hasil_akhir <- data.spasial %>%
  dplyr::select(NAME_1) %>%
  cbind(koefisien_gwpr)

# Tampilkan hasil
head(hasil_akhir)

# Kalau mau lihat semua provinsi
# View(hasil_akhir)


library(ggplot2)

# Gabungkan hasil koefisien ke peta (sf object)
peta_koef <- data.spasial %>%
  mutate(
    Penumpang_Efek = gwpr.model$SDF@data$Total_Penumpang_Scaled,
    Pengeluaran_Efek = gwpr.model$SDF@data$Total_Pengeluaran_Scaled
  )

# Contoh: peta efek penumpang
ggplot(peta_koef) +
  geom_sf(aes(fill = Penumpang_Efek)) +
  scale_fill_viridis_c(option = "C") +
  labs(title = "Efek Penumpang terhadap Wisatawan (GWPR)", fill = "Koefisien")

# FASE 3: GEOGRAPHICALLY WEIGHTED LOGISTIC REGRESSION (GWLR)

# --- 3.1 Membuat Variabel Dependen Biner ---

data.spasial <- data.spasial %>%
  mutate(
    # as.integer() mengubah TRUE/FALSE menjadi 1/0
    wisata_tinggi = as.integer(total_wis > median(total_wis, na.rm = TRUE))
  )

# Mari kita lihat distribusi variabel baru kita (berapa banyak 0 dan 1)
print("--- Distribusi Variabel Biner 'wisata_tinggi' ---")
print(table(data.spasial$wisata_tinggi))


# --- 3.2 Update Objek Spasial ---
# kita perlu memperbarui objek 'data_sp' (format Spatial) agar berisi kolom baru ini.
data_sp <- as(data.spasial, "Spatial")


# --- 3.3 Mendefinisikan Formula untuk GWLR ---
# Variabel dependen sekarang adalah 'wisata_tinggi'.
formula_gwlr <- wisata_tinggi ~ Total_Penumpang_Scaled + Total_Pengeluaran_Scaled


# --- 3.4 Menjalankan Model GWLR ---

print("--- Mencari Bandwidth Optimal untuk GWLR (AICc) ---")
bw_gwlr <- bw.ggwr(formula_gwlr, data = data_sp, dMat = dMat, family = "binomial", approach = "AICc", adaptive = TRUE, kernel = "bisquare")
print(paste("Bandwidth adaptif optimal untuk GWLR:", bw_gwlr))


print("--- Menjalankan Model GWLR dengan gwr.generalised() ---")
# Menggunakan bandwidth yang ditemukan untuk menjalankan model akhir
gwlr.model <- gwr.generalised(formula_gwlr, data = data_sp, dMat = dMat, family = "binomial", bw = bw_gwlr, adaptive = TRUE, kernel = "bisquare")

print("--- Hasil Model GWLR ---")
print(gwlr.model)
# Cek dulu nama-nama kolom di SDF
names(gwlr.model$SDF@data)

#  Misal kolom probabilitasnya bernama "prediction", ambil beberapa nilai teratas:
#  Ringkasan distribusi probabilitas
summary(gwlr.model$SDF@data$yhat)

# Beberapa nilai pertama
head(gwlr.model$SDF@data$yhat)

library(ggplot2)
data.spasial <- data.spasial %>%
  mutate(
    yhat    = gwlr.model$SDF@data$yhat,
    pred    = ifelse(yhat >= 0.5, "High", "Low")
  )
summary(data.spasial$yhat)
table(data.spasial$pred)
head(data.frame(
  Provinsi           = data.spasial$NAME_1,
  Probabilitas       = round(data.spasial$yhat, 3),
  Kelas_Prediksi     = data.spasial$pred,
  Koef_Penumpang     = round(gwlr.model$SDF@data$Total_Penumpang_Scaled, 3),
  Koef_Pengeluaran   = round(gwlr.model$SDF@data$Total_Pengeluaran_Scaled, 3)
))
ggplot(data.spasial) +
  geom_sf(aes(fill = yhat)) +
  scale_fill_viridis_c(option = "D") +
  labs(fill = "P(wisata_tinggi=1)", title = "Peta Probabilitas GWLR") +
  theme_minimal()

