test_that("catalog round trip returns the same definition", {
  def <- def_ejemplo()
  f <- withr::local_tempfile(fileext = ".xlsx")
  generar_catalogo(def, f)
  expect_identical(leer_catalogo(f), def)
})

test_that("the catalog has the expected sheets", {
  f <- withr::local_tempfile(fileext = ".xlsx")
  generar_catalogo(def_ejemplo(), f)
  expect_equal(
    openxlsx2::wb_get_sheet_names(openxlsx2::wb_load(f)),
    c("Léame", "Versión", "Componentes", "Subcomponentes", "Preguntas", "Glosario ES",
      "Traducción EN", "Glosario EN", "Traducción PT", "Glosario PT", "Registro de IDs",
      "Notas de versión"),
    ignore_attr = TRUE
  )
})

test_that("a translation whose source changed is read back as outdated", {
  def <- def_ejemplo()
  def$preguntas$pregunta[def$preguntas$id == "N-0001"] <- "Existe un marco legal **actual** para el PAI."
  f <- withr::local_tempfile(fileext = ".xlsx")
  generar_catalogo(def, f)
  tr <- leer_catalogo(f)$traducciones$en$textos
  fila <- tr[tr$objeto == "N-0001" & tr$campo == "pregunta", ]
  expect_equal(fila$estado, "desactualizada")
  expect_equal(fila$huella, def$traducciones$en$textos$huella[2])
})

test_that("a reviewed translation takes the current fingerprint", {
  def <- def_ejemplo()
  f <- withr::local_tempfile(fileext = ".xlsx")
  generar_catalogo(def, f)
  wb <- openxlsx2::wb_load(f)
  celdas <- leer_celdas(wb, "Traducción EN")
  m <- matriz_celdas(celdas)
  fila <- which(m[, 1] == "N-0001" & m[, 2] == "nivel_1")
  wb$add_data("Traducción EN", "revisada", dims = paste0("E", fila), col_names = FALSE)
  wb$save(f)
  tr <- leer_catalogo(f)$traducciones$en$textos
  leida <- tr[tr$objeto == "N-0001" & tr$campo == "nivel_1", ]
  expect_equal(leida$estado, "revisada")
  expect_equal(leida$huella, huella(def$preguntas$nivel_1[def$preguntas$id == "N-0001"]))
})

test_that("a missing column stops reading with a clear message", {
  f <- withr::local_tempfile(fileext = ".xlsx")
  generar_catalogo(def_ejemplo(), f)
  wb <- openxlsx2::wb_load(f)
  wb$remove_tables("Componentes", "componentes", remove_data = FALSE)
  wb$add_data("Componentes", "Otra cosa", dims = "B1", col_names = FALSE)
  wb$save(f)
  expect_error(leer_catalogo(f), "En la hoja «Componentes» falta la columna «Nombre»")
})

test_that("a catalog saved in Excel reads back the same", {
  fixture <- test_path("fixtures", "catalogo_generado_excel.xlsx")
  skip_if_not(file.exists(fixture), "Falta la copia guardada en Excel; ver data-raw/crear_fixture_excel.R")
  cc <- openxlsx2::wb_load(fixture)$worksheets[[5]]$sheet_data$cc
  expect_true(any(cc$c_t == "s"))
  expect_identical(leer_catalogo(fixture), def_ejemplo())
})
