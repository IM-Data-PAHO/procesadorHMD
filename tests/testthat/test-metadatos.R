libro_solo_metadatos <- function(version = "HMD-PAI-prueba", id = "TST-v4-prueba",
                                 editor = "Ana Pérez", etiqueta_version = NULL,
                                 sin_metadatos = FALSE, basura = FALSE, territorio = FALSE) {
  lay <- procesadorHMD:::layout_libro()
  hoja <- lay$hojas_fijas$metadatos
  campos <- procesadorHMD:::tabla_layout(lay$metadatos$campos)
  wb <- openxlsx2::wb_workbook()
  if (!sin_metadatos) {
    wb$add_worksheet(hoja)
    valores <- list(version = version, id_adaptacion = id, editor = editor)
    for (i in seq_len(nrow(campos))) {
      etiqueta <- campos$etiqueta[i]
      if (campos$campo[i] == "version" && !is.null(etiqueta_version)) etiqueta <- etiqueta_version
      wb$add_data(hoja, etiqueta, dims = openxlsx2::wb_dims(campos$fila[i], lay$metadatos$col_etiqueta),
                  col_names = FALSE)
      valor <- valores[[campos$campo[i]]]
      if (!is.null(valor) && nzchar(valor)) {
        wb$add_data(hoja, valor, dims = openxlsx2::wb_dims(campos$fila[i], lay$metadatos$col_valor),
                    col_names = FALSE)
      }
    }
    if (territorio) {
      fila <- lay$metadatos$territorios$fila_encabezado + 1L
      wb$add_data(hoja, "TERRITORIO-SECRETO", dims = openxlsx2::wb_dims(fila, 2), col_names = FALSE)
    }
  }
  if (basura || sin_metadatos) {
    wb$add_worksheet("Nacional")
    wb$add_data("Nacional", "Texto que no es la definición", dims = "A1", col_names = FALSE)
  }
  ruta <- withr::local_tempfile(fileext = ".xlsx", .local_envir = parent.frame())
  wb$save(ruta)
  ruta
}

test_that("motivo_exclusion es la exclusión y motivo sigue en las preguntas nuevas", {
  lay <- procesadorHMD:::layout_libro()
  cols <- procesadorHMD:::tabla_layout(lay$territorio$columnas)
  expect_true("motivo_exclusion" %in% cols$campo)
  expect_false("motivo" %in% cols$campo)
  expect_equal(cols$etiqueta[cols$campo == "motivo_exclusion"], "Motivo de exclusión")
  nuevas <- procesadorHMD:::tabla_layout(lay$preguntas_nuevas$columnas)
  expect_true("motivo" %in% nuevas$campo)
  expect_false("motivo" %in% unlist(lay$respuestas$columnas))
  expect_true("motivo_exclusion" %in% unlist(lay$respuestas$columnas))
})

test_that("leer_libro_respuestas_metadata lee cada campo etiquetado y omite la lista de territorios", {
  lay <- procesadorHMD:::layout_libro()
  campos <- procesadorHMD:::tabla_layout(lay$metadatos$campos)
  meta <- leer_libro_respuestas_metadata(libro_solo_metadatos(territorio = TRUE))
  expect_equal(names(meta), campos$campo)
  expect_false(any(c("nivel", "codigo", "nombre", "tipo", "codigo_superior") %in% names(meta)))
  expect_equal(meta$version, "HMD-PAI-prueba")
  expect_equal(meta$id_adaptacion, "TST-v4-prueba")
  expect_equal(meta$editor, "Ana Pérez")
  expect_equal(meta$pais, "")
  expect_false(grepl("TERRITORIO-SECRETO", paste(unlist(meta), collapse = " "), fixed = TRUE))

  vacio <- leer_libro_respuestas_metadata(libro_solo_metadatos(editor = ""))
  expect_equal(vacio$editor, "")

  alterada <- leer_libro_respuestas_metadata(libro_solo_metadatos(basura = TRUE))
  expect_equal(alterada$version, "HMD-PAI-prueba")
  expect_false(grepl("no es la definición", paste(unlist(alterada), collapse = " "), fixed = TRUE))
})

test_that("leer_libro_respuestas_metadata rechaza una etiqueta movida, una hoja ausente o un archivo ausente", {
  expect_error(
    leer_libro_respuestas_metadata(libro_solo_metadatos(etiqueta_version = "Version")),
    "Versión de la herramienta"
  )
  expect_error(
    leer_libro_respuestas_metadata(libro_solo_metadatos(sin_metadatos = TRUE)),
    "Metadatos"
  )
  expect_error(leer_libro_respuestas_metadata(tempfile(fileext = ".xlsx")), "No se encuentra")
})

test_that("la lectura completa sigue devolviendo las respuestas y los mismos metadatos", {
  f <- withr::local_tempfile(fileext = ".xlsx")
  generar_libro_respuestas(def_ejemplo(), f, fecha = as.Date("2026-12-03"))
  lay <- procesadorHMD:::layout_libro()
  campos <- procesadorHMD:::tabla_layout(lay$metadatos$campos)
  fila <- campos$fila[campos$campo == "editor"]
  wb <- openxlsx2::wb_load(f)
  wb$add_data("Metadatos", "Ana Pérez", dims = paste0("B", fila), col_names = FALSE)
  wb$save(f)
  meta <- leer_libro_respuestas_metadata(f)
  completo <- leer_libro_respuestas(f, def_ejemplo())
  expect_equal(meta, completo$metadatos)
  expect_gt(nrow(completo$respuestas), 0)
})
