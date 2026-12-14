# ============================================================
# PENGAMBILAN DATA GEO SPASIAL
# ============================================================

# Membersihkan geometri dan menyesuaikan CRS untuk peta
clean_geometry <- function(x) {
  x <- sf::st_zm(x, drop = TRUE, what = "ZM")
  x <- sf::st_make_valid(x)
  x <- x[!sf::st_is_empty(x), ]
  sf::st_transform(x, 4326)
}

# Mengambil data dari database
load_geo_data <- function() {
  con <- connect_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  
  # Data batas administrasi
  kabupaten <- sf::st_read(
    con,
    query = 'SELECT * FROM public."KabupatenPacitan"',
    quiet = TRUE
  )
  
  kecamatan <- sf::st_read(
    con,
    query = 'SELECT * FROM public."Batas_Kecamatan_Pacitan"',
    quiet = TRUE
  )
  
  # Data permukiman
  permukiman <- sf::st_read(
    con,
    query = 'SELECT * FROM public."Pemukiman"',
    quiet = TRUE
  )
  
  # Data fasilitas kesehatan
  faskes <- sf::st_read(
    con,
    query = '
      SELECT DISTINCT ON (f.id)
             f.id, f.namobj, f.remark, f.rsalamat, f.tiprst,
             k.wadmkc AS kecamatan, f.geom
      FROM public.fasilitas_kesehatan f
      LEFT JOIN public."Batas_Kecamatan_Pacitan" k
             ON ST_Intersects(k.geom, f.geom)
      ORDER BY f.id
    ',
    quiet = TRUE
  )
  
  # Data hasil analisis multibencana
  analisis <- DBI::dbGetQuery(
    con,
    'SELECT
       wadmkc,
       drought_mean,
       earthquake_mean,
       weather_mean,
       flashflood_mean,
       flood_mean,
       landslide_mean,
       tsunami_mean,
       multi_mean
     FROM public."analisis_multibencana"'
  )
  
  # Penyesuaian geometri
  kabupaten <- clean_geometry(kabupaten)
  kecamatan <- clean_geometry(kecamatan)
  permukiman <- clean_geometry(permukiman)
  faskes <- clean_geometry(faskes)
  
  # Menghapus data kecamatan tanpa nama
  if ("wadmkc" %in% names(kecamatan)) {
    kecamatan <- kecamatan[
      !is.na(kecamatan$wadmkc) & trimws(kecamatan$wadmkc) != "",
    ]
  }
  
  # Mengembalikan seluruh data
  list(
    kabupaten = kabupaten,
    kecamatan = kecamatan,
    permukiman = permukiman,
    faskes = faskes,
    analisis = analisis
  )
}