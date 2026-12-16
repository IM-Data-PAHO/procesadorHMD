adaptacion_con_pregunta <- function(estado = "aprobada", pregunta = "Marco del país.") {
  base <- adaptacion_ejemplo()
  nueva_adaptacion(
    id = base$id, pais = base$pais, nombre_pais = base$nombre_pais, version_base = base$version_base,
    territorios = base$territorios,
    preguntas = data.frame(id_pregunta = "N-0001", pregunta = pregunta, motivo = "País.", estado = estado),
    glosario = data.frame(id = "T-001", termino = "Vacunación rutinaria",
                          definicion = "Definición del país.", fuente = "País", estado = "aprobada")
  )
}

test_that("una entrada rechazada impide generar el libro", {
  a <- adaptacion_con_pregunta("rechazada", "Otra redacción.")
  f <- withr::local_tempfile(fileext = ".xlsx")
  expect_error(generar_libro_respuestas(def_ejemplo(), f, adaptacion = a), "N-0001")
  expect_false(file.exists(f))
})

test_that("la consolidación marca Propuesta y la extracción arma el archivo", {
  def <- def_ejemplo()
  a <- adaptacion_con_pregunta()
  base <- withr::local_tempfile(fileext = ".xlsx")
  generar_libro_respuestas(def, base, adaptacion = a, fecha = as.Date("2026-12-03"))
  carga <- withr::local_tempfile(fileext = ".xlsx")
  file.copy(base, carga, overwrite = TRUE)

  lay <- procesadorHMD:::layout_libro()
  cols <- procesadorHMD:::tabla_layout(lay$territorio$columnas)
  wb <- openxlsx2::wb_load(carga)
  wb$add_data("Metadatos", "Ana Pérez", dims = "B13", col_names = FALSE)
  m <- celdas_hoja(wb, "Nacional")
  filas <- which(m[, match("id_pregunta", cols$campo)] == "N-0001")
  letra <- function(campo) openxlsx2::int2col(match(campo, cols$campo))
  wb$add_data("Nacional", "Marco revisado.", dims = paste0(letra("pregunta"), filas[1]), col_names = FALSE)
  wb$add_data("Nacional", "1 - Sobrescribir", dims = paste0(letra("operacion"), filas[1]), col_names = FALSE)
  wb$save(carga)

  out <- withr::local_tempfile(fileext = ".xlsx")
  consolidar_respuestas(base, carga, out, fecha = as.POSIXct("2026-12-06 15:00:00"), def = def)
  leido <- leer_libro_respuestas(out, def, a, con_bitacora = TRUE)
  n1 <- leido$respuestas[leido$respuestas$hoja == "Nacional" & leido$respuestas$id_pregunta == "N-0001", ]
  expect_equal(n1$pregunta_adaptada, "Marco revisado.")
  expect_equal(n1$estado_adaptacion, "Propuesta")
  expect_equal(nrow(leido$bitacora), 1)

  extraida <- extraer_adaptacion(out, def, a)
  expect_true(isTRUE(attr(extraida, "sin_glosario")))
  expect_equal(extraida$preguntas$estado, "propuesta")
  expect_equal(extraida$preguntas$pregunta, "Marco revisado.")
  y <- withr::local_tempfile(fileext = ".yaml")
  expect_error(escribir_adaptacion(extraida, y, con_glosario = TRUE), "no trae glosario")
  escribir_adaptacion(extraida, y)
  guardada <- leer_adaptacion(y)
  expect_equal(nrow(guardada$glosario), 0)
  expect_match(guardada$id, "^TST-v4-adap-")

  y_glosario <- withr::local_tempfile(fileext = ".yaml")
  escribir_adaptacion(a, y_glosario, con_glosario = TRUE)
  completa <- leer_adaptacion(y_glosario)
  expect_equal(completa$glosario$termino, "Vacunación rutinaria")
  cat <- withr::local_tempfile(fileext = ".xlsx")
  generar_catalogo(def, cat, list(completa))
  expect_error(generar_catalogo(def, cat, list(extraida)), "no trae glosario")
  de_catalogo <- leer_adaptaciones_catalogo(cat)
  expect_length(de_catalogo, 1)
  expect_equal(de_catalogo[[1]]$glosario$estado, "aprobada")
  expect_equal(de_catalogo[[1]]$preguntas$pregunta, "Marco del país.")
  expect_equal(de_catalogo[[1]]$id, procesadorHMD:::id_adaptacion(de_catalogo[[1]]))
})

test_that("prellenar copia las respuestas y conserva la redacción de la adaptación", {
  def <- def_ejemplo()
  a <- adaptacion_con_pregunta()
  origen <- withr::local_tempfile(fileext = ".xlsx")
  generar_libro_respuestas(def, origen, adaptacion = a, fecha = as.Date("2026-12-03"))
  lay <- procesadorHMD:::layout_libro()
  cols <- procesadorHMD:::tabla_layout(lay$territorio$columnas)
  wb <- openxlsx2::wb_load(origen)
  m <- celdas_hoja(wb, "Nacional")
  fila <- which(m[, match("id_pregunta", cols$campo)] == "N-0001" &
                  m[, match("tipo_fila", cols$campo)] == lay$tipos_fila$pregunta)[1]
  wb$add_data("Nacional", "3 - Definido",
              dims = paste0(openxlsx2::int2col(match("puntaje", cols$campo)), fila), col_names = FALSE)
  wb$add_data("Metadatos", "C-20261206-150000", dims = "B11", col_names = FALSE)
  wb$add_data("Registro de cargas", data.frame(
    "2026-12-06 15:00:00", "Ana Pérez", "TST", "1", "0", "0", "0", "C-20261206-150000",
    stringsAsFactors = FALSE
  ), dims = "A2", col_names = FALSE)
  wb$save(origen)

  a$preguntas$pregunta <- "Marco nuevo."
  a$preguntas$estado <- "propuesta"
  nuevo <- withr::local_tempfile(fileext = ".xlsx")
  generar_libro_respuestas(def, nuevo, adaptacion = a, respuestas = origen, fecha = as.Date("2026-12-07"))
  l <- leer_libro_respuestas(nuevo, def, a, con_bitacora = TRUE)
  n1 <- l$respuestas[l$respuestas$hoja == "Nacional" & l$respuestas$id_pregunta == "N-0001", ]
  expect_equal(n1$puntaje_texto, "3 - Definido")
  expect_equal(n1$pregunta_adaptada, "Marco nuevo.")
  expect_equal(n1$estado_adaptacion, "Propuesta")
  expect_match(l$metadatos$id_monitoreo, "^TST-2026-[0-9a-f]{4}$")
  expect_equal(l$metadatos$id_consolidacion_origen, "C-20261206-150000")
  expect_equal(l$metadatos$id_consolidacion, "")
  expect_equal(l$bitacora$editor, "Ana Pérez")

  sin_bitacora <- leer_libro_respuestas(origen, def, a)
  expect_error(generar_libro_respuestas(def, nuevo, adaptacion = a, respuestas = sin_bitacora), "bitácora")
})

test_that("limpiar una adaptación devuelve el texto original y quita el motivo", {
  def <- def_ejemplo()
  a <- adaptacion_con_pregunta()
  base <- withr::local_tempfile(fileext = ".xlsx")
  generar_libro_respuestas(def, base, adaptacion = a, fecha = as.Date("2026-12-03"))
  carga <- withr::local_tempfile(fileext = ".xlsx")
  file.copy(base, carga, overwrite = TRUE)
  lay <- procesadorHMD:::layout_libro()
  cols <- procesadorHMD:::tabla_layout(lay$territorio$columnas)
  wb <- openxlsx2::wb_load(carga)
  wb$add_data("Metadatos", "Ana Pérez", dims = "B13", col_names = FALSE)
  m <- celdas_hoja(wb, "Nacional")
  fila <- which(m[, match("id_pregunta", cols$campo)] == "N-0001")
  wb$add_data("Nacional", "2 - Limpiar fila",
              dims = paste0(openxlsx2::int2col(match("operacion", cols$campo)), fila), col_names = FALSE)
  wb$save(carga)
  out <- withr::local_tempfile(fileext = ".xlsx")
  consolidar_respuestas(base, carga, out, fecha = as.POSIXct("2026-12-06 15:00:00"), def = def, adaptacion = a)
  l <- leer_libro_respuestas(out, def, a)
  n1 <- l$respuestas[l$respuestas$hoja == "Nacional" & l$respuestas$id_pregunta == "N-0001", ]
  expect_equal(n1$pregunta_adaptada, "")
  expect_equal(n1$motivo_adaptacion, "")
  expect_equal(n1$estado_adaptacion, "")
  celda_p <- celdas_hoja(openxlsx2::wb_load(out), "Nacional")
  texto <- celda_p[which(celda_p[, match("id_pregunta", cols$campo)] == "N-0001"), match("pregunta", cols$campo)]
  expect_match(procesadorHMD::quitar_marcas(texto), "marco legal", ignore.case = TRUE)
})
