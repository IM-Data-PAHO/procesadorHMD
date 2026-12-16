# Writes the generic answer workbook (vanilla template, no country
# adaptation) from definiciones/. Run from the package root.

devtools::load_all()

fecha <- as.Date("2026-12-03")
def <- leer_definiciones("definiciones")
archivo <- file.path("salidas", paste0("HMD-PAI V4 - Libro de respuestas (plantilla) ", format(fecha, "%Y%m%d"), ".xlsx"))
generar_libro_respuestas(def, archivo, fecha = fecha)

l <- leer_libro_respuestas(archivo, def)
stopifnot(
  identical(l$metadatos$version, def$version$id),
  setequal(l$respuestas$id_pregunta, def$preguntas$id[def$preguntas$nivel != "local"])
)
message("Plantilla generada: ", normalizePath(archivo))
