# ============================================================
# PENGAMBILAN RASTER POSTGIS DAN KONVERSI UNTUK LEAFLET
# Versi tanpa GDAL di database (untuk Neon / hosting online).
# Nilai piksel diambil lewat ST_DumpValues, raster dibangun di R.
# Raster dimuat saat dipilih, bukan sekaligus ketika app dibuka.
# ============================================================

# Menjaga paket base64enc tetap terdeteksi (dipakai pengecekan di app.R)
invisible(base64enc::base64encode)

# Daftar tabel raster PostGIS
raster_tables <- c(
  "Kekeringan" = "hazard_drought",
  "Gempa Bumi" = "hazard_earthquake",
  "Cuaca Ekstrem" = "hazard_extreme_weather",
  "Banjir Bandang" = "hazard_flash_flood",
  "Banjir" = "hazard_flood",
  "Tanah Longsor" = "hazard_landslide",
  "Tsunami" = "hazard_tsunami"
)

# Cache raster agar tidak perlu mengambil ulang dari database
.raster_cache <- new.env(parent = emptyenv())


# ============================================================
# FUNGSI PEMUATAN RASTER
# ============================================================

load_hazard_raster <- function(hazard_name) {
  
  # Validasi jenis bencana
  if (!hazard_name %in% names(raster_tables)) {
    stop("Jenis ancaman bencana tidak dikenal: ", hazard_name)
  }
  
  cache_key  <- unname(raster_tables[[hazard_name]])
  table_name <- unname(raster_tables[[hazard_name]])
  
  # Periksa cache
  if (exists(cache_key, envir = .raster_cache, inherits = FALSE)) {
    return(get(cache_key, envir = .raster_cache, inherits = FALSE))
  }
  
  # ==========================================================
  # 1. AMBIL METADATA DAN NILAI PIKSEL DARI POSTGIS
  # ==========================================================
  
  con <- connect_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  
  sql <- paste0(
    "WITH u AS (SELECT ST_Union(rast) AS r FROM public.",
    DBI::dbQuoteIdentifier(con, table_name),
    ") ",
    "SELECT ST_Width(u.r) AS w, ST_Height(u.r) AS h, ",
    "ST_UpperLeftX(u.r) AS ulx, ST_UpperLeftY(u.r) AS uly, ",
    "ST_ScaleX(u.r) AS sx, ST_ScaleY(u.r) AS sy, ",
    "array_to_string(ST_DumpValues(u.r, 1), ',', 'NA') AS nilai ",
    "FROM u"
  )
  
  hasil <- DBI::dbGetQuery(con, sql)
  
  if (nrow(hasil) == 0 || is.na(hasil$nilai[1]) || !nzchar(hasil$nilai[1])) {
    stop("Raster ", hazard_name, " tidak menghasilkan data.")
  }
  
  # ==========================================================
  # 2. BANGUN RASTER DI R (terra)
  # ==========================================================
  
  w   <- as.integer(hasil$w[1])
  h   <- as.integer(hasil$h[1])
  ulx <- as.numeric(hasil$ulx[1])
  uly <- as.numeric(hasil$uly[1])
  sx  <- abs(as.numeric(hasil$sx[1]))
  sy  <- abs(as.numeric(hasil$sy[1]))
  
  nilai <- suppressWarnings(as.numeric(strsplit(hasil$nilai[1], ",", fixed = TRUE)[[1]]))
  
  if (length(nilai) != w * h) {
    stop("Jumlah piksel tidak cocok: ", length(nilai), " vs ", w * h)
  }
  
  # SRID raster pada PostGIS telah diverifikasi menggunakan 3395.
  r <- terra::rast(
    nrows = h, ncols = w,
    xmin = ulx, xmax = ulx + w * sx,
    ymax = uly, ymin = uly - h * sy,
    crs = "EPSG:3395"
  )
  terra::values(r) <- nilai
  
  # Nilai tanpa data (-9999) dijadikan NA
  r[r <= -9999] <- NA
  
  # ==========================================================
  # 3. TRANSFORMASI CRS KE EPSG:4326
  # ==========================================================
  
  r_4326 <- terra::project(r, "EPSG:4326", method = "bilinear")
  
  # ==========================================================
  # 4. KONVERSI KE RASTER LAYER UNTUK LEAFLET
  # ==========================================================
  
  r_leaflet <- raster::raster(r_4326)
  
  # ==========================================================
  # 5. SIMPAN KE CACHE
  # ==========================================================
  
  assign(cache_key, r_leaflet, envir = .raster_cache)
  
  return(r_leaflet)
}