# Reads the country V3 workbooks and writes one adaptation each, plus the
# answer workbooks. Run from the package root.
#
# Costa Rica's file is the adapted V3 workbook next to this package.
# Bolivia's file is the adapted V3 workbook in the dashboard test data.
# The filled Bolivia application (v2.BOL sr) is not an input: its scores
# belong to that visit. Neither file supplies the country's territory list,
# so the generated workbooks use the template sheets until a list is passed
# to leer_adaptacion_v3().

devtools::load_all()

fecha <- "2026-12-04"
def <- leer_definiciones("definiciones")
mapeo <- file.path("definiciones", "mapeos", "v3_v4.csv")
hm <- normalizePath("..")
ops <- normalizePath(file.path("..", ".."))
base <- list.files(hm, pattern = "^VERSI.*03 HMD.*\\.xlsx$", full.names = TRUE)
base <- base[!grepl("^~\\$", basename(base))]
if (length(base) != 1) stop("Se esperaba un único archivo de la V3 original.")

cr <- list.files(hm, pattern = "Adaptaci.*CR.*\\.xlsx$", full.names = TRUE)
cr <- cr[!grepl("^~\\$", basename(cr))]
if (length(cr) != 1) stop("Se esperaba un único archivo adaptado de Costa Rica.")

bol_dir <- file.path(ops, "dashboards", "EPI_monitor_dashboard", "test_data")
bol <- list.files(bol_dir, pattern = "adaptada BOLIVIA.*\\.xlsx$", full.names = TRUE)
bol <- bol[!grepl("^~\\$", basename(bol))]
bol <- bol[!duplicated(tools::md5sum(bol))]
if (length(bol) != 1) stop("Se esperaba un único archivo adaptado de Bolivia.")

paises <- list(
  list(archivo = cr, pais = "CRI", nombre = "Costa Rica"),
  list(archivo = bol, pais = "BOL", nombre = "Bolivia")
)

dir.create("adaptaciones", showWarnings = FALSE)
dir.create("salidas", showWarnings = FALSE)
adaptaciones <- lapply(paises, function(p) {
  id <- paste0(p$pais, "-v4-", substr(digest::digest(p$archivo, file = TRUE), 1, 6))
  a <- leer_adaptacion_v3(p$archivo, base, def, mapeo, id = id, pais = p$pais, nombre_pais = p$nombre)
  ruta <- file.path("adaptaciones", paste0(p$pais, ".yaml"))
  # con_glosario writes the companion file. The id in the file is computed from the content.
  escribir_adaptacion(a, ruta, con_glosario = nrow(a$glosario) > 0)
  a <- leer_adaptacion(ruta)
  informe <- attr(a, "informe")
  for (parte in names(informe)) {
    escribir_csv(informe[[parte]], file.path("salidas", paste0("informe-adaptacion-", p$pais, "-", parte, ".csv")))
  }
  a
})

rutas <- generar_libros_respuestas(def, "salidas", adaptaciones, fecha = as.Date(fecha))
message("Libros escritos:\n", paste(rutas, collapse = "\n"))
