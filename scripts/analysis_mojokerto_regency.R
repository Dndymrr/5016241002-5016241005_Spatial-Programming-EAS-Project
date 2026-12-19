# =====================================================================
# ANALISIS INDEKS SPEKTRAL DAN KLASIFIKASI TUTUPAN LAHAN
# Kabupaten Mojokerto - Sentinel-2 L2A, 14 September 2026
# Tugas Pemrograman Spasial
#
# Cara pakai: jalankan per BAGIAN (blok-blok bertanda ====) dari atas ke
# bawah. Setiap bagian menyimpan hasilnya ke file, jadi bagian berikutnya
# bisa dijalankan lagi walaupun R sudah ditutup.
# =====================================================================


# ==== 0. PENGATURAN (jalankan selalu di awal) ========================

# install.packages(c("terra", "sf", "dplyr"))   # cukup sekali

library(terra)
library(sf)
library(dplyr)

proj <- "C:/Users/ASUS/Downloads/PEMSPA PROJECT"
out  <- paste0(proj, "/KAB. MOJOKERTO/")

setwd(proj)   # supaya R punya folder kerja yang valid

img <- paste0(proj, "/S2B_MSIL2A_20260914T023529_N0512_R089_T49MFM_20260914T061835.SAFE",
              "/GRANULE/L2A_T49MFM_A049736_20260914T025454/IMG_DATA")
pre <- "T49MFM_20260914T023529_"

terraOptions(todisk = TRUE, memfrac = 0.5)   # hemat RAM


# ==== 1. BATAS ADMINISTRASI (Ina-Geoportal) ==========================

desa <- st_read(paste0(out, "ADMINISTRASIDESA_AR_25K.shp"))

# (opsional) kalau desa Mojoanyar ingin dipisah dari Bangsal:
# desa_mojoanyar <- c("NAMA1", "NAMA2")   # isi dari daftar resmi, huruf besar
# desa$WADMKC[desa$WADMKK == "MOJOKERTO" & desa$WADMKC == "BANGSAL" &
#             desa$NAMOBJ %in% desa_mojoanyar] <- "MOJOANYAR"

desa_kab <- desa[desa$WADMKK == "MOJOKERTO", ]     # 330 fitur (Kabupaten saja)

kec <- desa_kab |>
  group_by(KECAMATAN = WADMKC) |>
  summarise(jumlah_fitur = n(), .groups = "drop")  # 17 kecamatan

kec_utm <- st_transform(kec, 32749)

# tutup celah tipis akibat sambungan lembar peta
kec_fix <- st_make_valid(kec_utm)
kec_fix <- st_buffer(st_buffer(kec_fix, 5), -5)
kab_fix <- st_sf(KABUPATEN = "MOJOKERTO", geometry = st_union(kec_fix))

sum(as.numeric(st_area(kec_fix))) / 1e6            # luas (km2)

st_write(kec_fix, paste0(out, "kec_mojokerto_utm49s.gpkg"), delete_dsn = TRUE)
st_write(kab_fix, paste0(out, "kab_mojokerto_utm49s.gpkg"), delete_dsn = TRUE)


# ==== 2. BAND SENTINEL-2: CROP, RESAMPLE, REFLEKTANSI, MASKER ========

kab <- vect(paste0(out, "kab_mojokerto_utm49s.gpkg"))

baca <- function(band, res) {
  rast(file.path(img, paste0("R", res, "m"), paste0(pre, band, "_", res, "m.jp2")))
}

b03 <- crop(baca("B03", 10), kab, snap = "out")
b04 <- crop(baca("B04", 10), kab, snap = "out")
b08 <- crop(baca("B08", 10), kab, snap = "out")
b05 <- crop(baca("B05", 20), kab, snap = "out")
b11 <- crop(baca("B11", 20), kab, snap = "out")
scl <- crop(baca("SCL", 20), kab, snap = "out")

# samakan ke grid 10 m (B04 sebagai acuan)
b05 <- resample(b05, b04, method = "bilinear")
b11 <- resample(b11, b04, method = "bilinear")
scl <- resample(scl, b04, method = "near")

# DN -> reflektansi: (DN - 1000) / 10000 ; piksel kosong (DN = 0) jadi NA
ref <- function(x) clamp((subst(x, 0, NA) - 1000) / 10000, lower = 0, values = TRUE)
b03 <- ref(b03); b04 <- ref(b04); b08 <- ref(b08)
b05 <- ref(b05); b11 <- ref(b11)

# masker dengan batas kabupaten
b03 <- mask(b03, kab); b04 <- mask(b04, kab); b08 <- mask(b08, kab)
b05 <- mask(b05, kab); b11 <- mask(b11, kab); scl <- mask(scl, kab)


# ==== 3. INDEKS SPEKTRAL ============================================

hitung <- function(a, b, nama) {
  lapp(c(a, b), fun = function(x, y) (x - y) / (x + y),
       filename = paste0(out, nama, "_mojokerto.tif"), overwrite = TRUE)
}
hitung(b08, b04, "NDVI")
hitung(b03, b08, "NDWI")
hitung(b11, b08, "NDBI")
hitung(b05, b04, "NDCI")      # rumus standar; konfirmasi ke dosen

writeRaster(scl, paste0(out, "scl_mojokerto.tif"), overwrite = TRUE, datatype = "INT1U")

idx <- rast(paste0(out, c("NDVI", "NDWI", "NDBI", "NDCI"), "_mojokerto.tif"))
names(idx) <- c("NDVI", "NDWI", "NDBI", "NDCI")
global(idx, c("min", "max", "mean"), na.rm = TRUE)

# persentase kelas SCL (awan = kelas 8, 9, 10 ; bayangan awan = 3)
f_scl <- freq(scl)
f_scl$persen <- round(100 * f_scl$count / sum(f_scl$count), 2)
f_scl


# ==== 4. KLASIFIKASI 4 KELAS ========================================
# 1 = Vegetasi, 2 = Bangunan, 3 = Air, 4 = Awan

idx <- rast(paste0(out, c("NDVI", "NDWI", "NDBI", "NDCI"), "_mojokerto.tif"))
names(idx) <- c("NDVI", "NDWI", "NDBI", "NDCI")
scl <- rast(paste0(out, "scl_mojokerto.tif"))

klas <- lapp(idx, fun = function(NDVI, NDWI, NDBI, NDCI) {
  ok <- !is.na(NDVI) & !is.na(NDWI) & !is.na(NDBI) & !is.na(NDCI)
  k <- rep(NA_integer_, length(NDVI))
  k[ok] <- 1L                                         # vegetasi (dasar)
  k[ok & NDBI > 0.05 & NDVI < 0.45] <- 2L             # bangunan
  k[ok & NDWI > -0.15 & NDCI < 0.08] <- 4L            # awan
  k[ok & NDWI > 0.05] <- 3L                           # air (ditimpa paling akhir)
  k
}, filename = paste0(out, "klasifikasi_mojokerto.tif"), overwrite = TRUE,
   wopt = list(datatype = "INT1U"))

f <- freq(klas)
f$kelas  <- c("Vegetasi", "Bangunan", "Air", "Awan")[f$value]
f$luas_km2 <- round(f$count * 100 / 1e6, 2)     # piksel 10 m = 100 m2
f$persen <- round(100 * f$count / sum(f$count), 2)
f

crosstab(c(klas, scl))     # perbandingan dengan SCL (validasi kasar)


# ==== 5. PETA KOMPOSIT ===============================================

klas <- rast(paste0(out, "klasifikasi_mojokerto.tif"))
kec  <- vect(paste0(out, "kec_mojokerto_utm49s.gpkg"))
levels(klas) <- data.frame(value = 1:4,
                           kelas = c("Vegetasi", "Bangunan", "Air", "Awan"))
warna <- c("#2E8B3E", "#D62728", "#1F77B4", "#C8C8C8")

png(paste0(out, "peta_klasifikasi_mojokerto.png"),
    width = 2400, height = 3200, res = 300)

plot(klas, col = warna, type = "classes", maxcell = 3e6,
     mar = c(8, 4, 6, 2),
     main = "Peta Klasifikasi Tutupan Lahan\nKabupaten Mojokerto (Sentinel-2 L2A, 14 September 2026)",
     cex.main = 1.1,
     plg = list(title = "Kelas", x = "bottomleft", cex = 0.9))
plot(kec, add = TRUE, border = "black", lwd = 0.5)
sbar(10000, xy = "bottomright", type = "bar", divs = 2, below = "km", labels = c(0, 5, 10))
north(xy = "topright", type = 1)

text(658500, 9173500, "Kota\nMojokerto", cex = 0.5, col = "grey30")
text(665000, 9136000, "Area kosong (putih): Kota Mojokerto, di luar wilayah studi",
     cex = 0.6, xpd = NA)
text(665000, 9134000, "Sistem koordinat: WGS 84 / UTM zona 49S (EPSG:32749)",
     cex = 0.6, xpd = NA)
text(665000, 9132000, "Sumber data: Sentinel-2 L2A (Copernicus Browser); batas administrasi: Ina-Geoportal",
     cex = 0.6, xpd = NA)

dev.off()


# ==== 6. STATISTIK ZONAL PER KECAMATAN ===============================

kec <- vect(paste0(out, "kec_mojokerto_utm49s.gpkg"))
idx <- rast(paste0(out, c("NDVI", "NDWI", "NDBI", "NDCI"), "_mojokerto.tif"))
names(idx) <- c("NDVI", "NDWI", "NDBI", "NDCI")

fn <- list(mean = mean, min = min, max = max, median = median, sd = sd)
tabel <- data.frame(Kecamatan = kec$KECAMATAN)
for (s in names(fn)) {
  z <- zonal(idx, kec, fun = fn[[s]], na.rm = TRUE)
  names(z) <- paste0(names(z), "_", s)
  tabel <- cbind(tabel, z)
}
tabel[, -1] <- round(tabel[, -1], 3)
write.csv(tabel, paste0(out, "zonal_stat_kecamatan.csv"), row.names = FALSE)
tabel

# satu tabel per indeks (untuk laporan cetak)
for (n in c("NDVI", "NDBI", "NDWI", "NDCI")) {
  t <- tabel[, c("Kecamatan", paste0(n, "_", c("mean", "min", "max", "median", "sd")))]
  names(t) <- c("Kecamatan", "Mean", "Min", "Maks", "Median", "Std. Dev.")
  write.csv(t, paste0(out, "tabel_", n, ".csv"), row.names = FALSE)
}
