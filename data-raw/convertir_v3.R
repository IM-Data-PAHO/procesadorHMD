# Converts the V3 workbook into the first V4 files. Run from the package root.
# Writes:
# - definiciones/: YAML definitions (the official source) and
#   definiciones/mapeos/v3_v4.csv
# - salidas/: the catalog and the conversion report

devtools::load_all()

fecha <- "2026-12-03"
sufijo <- gsub("-", "", fecha)
dir_hm <- normalizePath("..")
v3 <- list.files(dir_hm, pattern = "^VERSI.*03 HMD.*\\.xlsx$", full.names = TRUE)
v3 <- v3[!grepl("^~\\$", basename(v3))]
if (length(v3) != 1) stop("Se esperaba un único archivo de la V3 en ", dir_hm)

conv <- convertir_v3(v3, version = list(fecha = fecha))
def <- conv$definicion
print(def)
resumen_validacion(validar_definiciones(def))

escribir_definiciones(def, "definiciones")
escribir_csv(conv$mapeo, file.path("definiciones", "mapeos", "v3_v4.csv"))

catalogo <- file.path("salidas", paste0("HMD-PAI V4 - Catálogo ", sufijo, ".xlsx"))
generar_catalogo(def, catalogo)
escribir_reporte_conversion(conv, file.path("salidas", paste0("HMD-PAI V4 - Reporte de conversión V3 ", sufijo, ".xlsx")))

stopifnot(
  identical(leer_definiciones("definiciones"), def),
  identical(leer_catalogo(catalogo), def)
)
message("Listo: definiciones/ y salidas/ (", nrow(conv$incidencias), " incidencias en el reporte).")
