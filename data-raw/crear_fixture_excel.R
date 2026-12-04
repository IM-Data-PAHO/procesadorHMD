# Prepares the fixtures for the tests that read files saved by Excel. Excel
# stores text as shared strings instead of the inline strings openxlsx2
# writes, so the readers need files saved by Excel itself.
#
# Steps, from the package root:
# 1. Run this script. It writes, in tests/testthat/fixtures/:
#    - catalogo_generado.xlsx (a catalog)
#    - libro_generado.xlsx (an answer workbook with made-up territories,
#      already filled with test answers)
# 2. Open each file in Excel, change nothing, and use "Guardar como" with the
#    name ending in _excel.xlsx in the same folder (catalogo_generado_excel.xlsx,
#    libro_generado_excel.xlsx), as an Excel workbook (.xlsx).
# 3. Run the tests.
#
# Repeat whenever def_ejemplo(), the catalog format or the workbook layout
# changes.

devtools::load_all()
source("tests/testthat/helper-ejemplo.R")
source("tests/testthat/helper-libro.R")

carpeta <- "tests/testthat/fixtures"
dir.create(carpeta, recursive = TRUE, showWarnings = FALSE)
generado <- file.path(carpeta, "catalogo_generado.xlsx")
generar_catalogo(def_ejemplo(), generado)
message("Catálogo generado: ", normalizePath(generado))

vacio <- tempfile(fileext = ".xlsx")
generar_libro_respuestas(def_ejemplo(), vacio, adaptacion = adaptacion_ejemplo(), fecha = as.Date("2026-12-03"))
libro <- file.path(carpeta, "libro_generado.xlsx")
llenar_libro_prueba(vacio, libro)
message("Libro de respuestas generado: ", normalizePath(libro))
