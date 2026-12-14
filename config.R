# ============================================================
# CONFIGURASI DATABASE POSTGRESQL / POSTGIS
# Lokal : baca dari file .env (satu folder dengan app.R)
# Online: baca dari environment variable server (Variables / Secrets)
# ============================================================

required_packages <- c("DBI", "RPostgres")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0) {
  stop("Package belum terpasang: ", paste(missing_packages, collapse = ", "))
}

# Hanya baca .env bila ada (di server online biasanya tidak ada).
if (file.exists(".env") && requireNamespace("dotenv", quietly = TRUE)) {
  Sys.unsetenv(c("PGHOST", "PGPORT", "PGDATABASE", "PGUSER", "PGPASSWORD", "PGSSLMODE"))
  dotenv::load_dot_env(file = ".env")
}

pg_host <- Sys.getenv("PGHOST")
pg_port <- Sys.getenv("PGPORT")
pg_db   <- Sys.getenv("PGDATABASE")
pg_user <- Sys.getenv("PGUSER")
pg_pass <- Sys.getenv("PGPASSWORD")
# Lokal: "prefer". Database online (Supabase/Neon): isi PGSSLMODE=require
pg_ssl  <- Sys.getenv("PGSSLMODE", unset = "prefer")

if (any(c(pg_host, pg_port, pg_db, pg_user, pg_pass) == "")) {
  stop("Konfigurasi database belum lengkap. Periksa PGHOST, PGPORT, PGDATABASE, PGUSER, PGPASSWORD.")
}
if (is.na(suppressWarnings(as.integer(pg_port)))) {
  stop("PGPORT harus berupa angka, misalnya 5432.")
}

connect_db <- function() {
  DBI::dbConnect(
    RPostgres::Postgres(),
    dbname = pg_db,
    host = pg_host,
    port = as.integer(pg_port),
    user = pg_user,
    password = pg_pass,
    sslmode = pg_ssl
  )
}