test_that("una sustitución cambia el texto base y no la redacción propia", {
  def <- def_ejemplo()
  base <- adaptacion_ejemplo()
  a <- nueva_adaptacion(
    pais = base$pais, nombre_pais = base$nombre_pais, version_base = base$version_base,
    territorios = base$territorios,
    sustituciones = data.frame(
      termino = c("PAI", "Segundo"), reemplazo = c("programa", "Otro"),
      nacional = c("programa nacional", ""), subnacional = c("", ""), local = c("", ""),
      stringsAsFactors = FALSE
    ),
    preguntas = data.frame(
      id_pregunta = "N-0001", pregunta = "Texto PAI del país.", motivo = "País.", estado = "aprobada",
      stringsAsFactors = FALSE
    )
  )
  f <- withr::local_tempfile(fileext = ".xlsx")
  generar_libro_respuestas(def, f, adaptacion = a, fecha = as.Date("2026-12-03"))
  expect_silent(validar_carga(f, def, a))
  m <- celdas_hoja(openxlsx2::wb_load(f), "Nacional")
  lay <- procesadorHMD:::layout_libro()
  cols <- procesadorHMD:::tabla_layout(lay$territorio$columnas)
  filas <- which(m[, match("id_pregunta", cols$campo)] == "N-0001")
  expect_length(filas, 1)
  pregunta <- m[filas[1], match("pregunta", cols$campo)]
  expect_equal(procesadorHMD::quitar_marcas(pregunta), "Texto PAI del país.")
  l <- leer_libro_respuestas(f, def, a)
  n1 <- l$respuestas[l$respuestas$hoja == "Nacional" & l$respuestas$id_pregunta == "N-0001", ]
  expect_equal(n1$pregunta_adaptada, "Texto PAI del país.")
  expect_equal(n1$nivel_1_adaptado, "")
  n2 <- l$respuestas[l$respuestas$hoja == "Nacional" & l$respuestas$id_pregunta == "N-0002", ]
  expect_equal(n2$pregunta_adaptada, "")
  sin_sust <- leer_libro_respuestas(f, def)
  n2_sin <- sin_sust$respuestas[sin_sust$respuestas$hoja == "Nacional" & sin_sust$respuestas$id_pregunta == "N-0002", ]
  expect_match(n2_sin$pregunta_adaptada, "Otro")
  ref <- celdas_hoja(openxlsx2::wb_load(f), "Referencia nacional")
  fila_ref <- which(ref[, match("id_pregunta", cols$campo)] == "N-0001")
  expect_match(procesadorHMD::quitar_marcas(ref[fila_ref, match("pregunta", cols$campo)]), "para el PAI")
})

test_that("un id retirado se nombra y un texto que ya existe avisa", {
  def <- def_ejemplo()
  retirada <- nueva_adaptacion(
    pais = "TST", version_base = def$version$id,
    preguntas = data.frame(id_pregunta = "N-0003", pregunta = "Otra.", motivo = "Ya no.", estado = "propuesta")
  )
  expect_error(validar_adaptacion(retirada, def), "está retirada")

  igual <- nueva_adaptacion(
    pais = "TST", version_base = def$version$id,
    preguntas = data.frame(
      id_pregunta = "N-0001",
      pregunta = "Existe un marco legal **vigente** para el PAI.",
      motivo = "Igual.", estado = "aprobada"
    )
  )
  visto <- validar_adaptacion(igual, def)
  expect_match(attr(visto, "avisos"), "coincide con el de la pregunta N-0001")
})

test_that("cien territorios subnacionales se generan y se leen", {
  codigos <- sprintf("T-%03d", 1:100)
  a <- nueva_adaptacion(
    pais = "TST", nombre_pais = "Tierra de Prueba", version_base = "HMD-PAI-prueba",
    territorios = data.frame(
      nivel = "subnacional", codigo = codigos, nombre = codigos,
      tipo = "Región", codigo_superior = "", stringsAsFactors = FALSE
    )
  )
  f <- withr::local_tempfile(fileext = ".xlsx")
  generar_libro_respuestas(def_ejemplo(), f, adaptacion = a, fecha = as.Date("2026-12-03"))
  l <- leer_libro_respuestas(f, def_ejemplo(), a)
  hojas <- openxlsx2::wb_get_sheet_names(openxlsx2::wb_load(f))
  expect_equal(sum(startsWith(hojas, "Subnacional")), 100)
  expect_equal(l$metadatos$pais, "TST")
})

test_that("una versión en blanco rechaza la carga y el libro sin adaptación no admite una", {
  def <- def_ejemplo()
  f <- withr::local_tempfile(fileext = ".xlsx")
  generar_libro_respuestas(def, f, fecha = as.Date("2026-12-03"))
  expect_error(validar_carga(f, def, adaptacion = adaptacion_ejemplo()), "adaptacion = NULL")
  wb <- openxlsx2::wb_load(f)
  wb$add_data("Metadatos", "", dims = "B6", col_names = FALSE)
  wb$save(f)
  expect_error(validar_carga(f, def), "no tiene versión")
})

test_that("un cambio de texto sin motivo se rechaza y uno con motivo se lee como adaptación", {
  def <- def_ejemplo()
  f <- withr::local_tempfile(fileext = ".xlsx")
  generar_libro_respuestas(def, f, adaptacion = adaptacion_ejemplo(), fecha = as.Date("2026-12-03"))
  lay <- procesadorHMD:::layout_libro()
  cols <- procesadorHMD:::tabla_layout(lay$territorio$columnas)
  letra <- function(campo) openxlsx2::int2col(match(campo, cols$campo))
  wb <- openxlsx2::wb_load(f)
  m <- celdas_hoja(wb, "Nacional")
  fila <- which(m[, match("id_pregunta", cols$campo)] == "N-0001")
  wb$add_data("Nacional", "Solo el descriptor.", dims = paste0(letra("nivel_2"), fila), col_names = FALSE)
  wb$save(f)
  expect_error(validar_carga(f, def, adaptacion_ejemplo()), "motivo de la adaptación")

  wb <- openxlsx2::wb_load(f)
  wb$add_data("Nacional", "El país lo pide.", dims = paste0(letra("motivo_adaptacion"), fila), col_names = FALSE)
  wb$save(f)
  expect_silent(validar_carga(f, def, adaptacion_ejemplo()))
  l <- leer_libro_respuestas(f, def, adaptacion_ejemplo())
  n1 <- l$respuestas[l$respuestas$hoja == "Nacional" & l$respuestas$id_pregunta == "N-0001", ]
  expect_equal(n1$nivel_2_adaptado, "Solo el descriptor.")
  expect_equal(n1$pregunta_adaptada, "")
  expect_equal(n1$nivel_1_adaptado, "")
})

test_that("una hoja de referencia alterada no cambia la lectura y una segunda fila se rechaza", {
  def <- def_ejemplo()
  f <- withr::local_tempfile(fileext = ".xlsx")
  generar_libro_respuestas(def, f, fecha = as.Date("2026-12-03"))
  wb <- openxlsx2::wb_load(f)
  lay <- procesadorHMD:::layout_libro()
  cols <- procesadorHMD:::tabla_layout(lay$territorio$columnas)
  m <- celdas_hoja(wb, "Referencia nacional")
  fila <- which(m[, match("id_pregunta", cols$campo)] == "N-0001")
  letra <- openxlsx2::int2col(match("pregunta", cols$campo))
  wb$add_data("Referencia nacional", "Texto que no debería contar.", dims = paste0(letra, fila), col_names = FALSE)
  wb$save(f)
  l <- leer_libro_respuestas(f, def)
  n1 <- l$respuestas[l$respuestas$id_pregunta == "N-0001", ]
  expect_equal(n1$pregunta_adaptada, "")
  expect_silent(validar_carga(f, def))
  instrucciones <- paste(celdas_hoja(wb, "Instrucciones")[, 1], collapse = "\n")
  expect_match(instrucciones, "solo de consulta", ignore.case = TRUE)
  expect_false(grepl("ocultar las filas", instrucciones))

  m <- celdas_hoja(openxlsx2::wb_load(f), "Nacional")
  fila_p <- which(m[, match("id_pregunta", cols$campo)] == "N-0001")
  wb <- openxlsx2::wb_load(f)
  wb$add_data("Nacional", "N-0001", dims = paste0("A", fila_p + 1L), col_names = FALSE)
  wb$save(f)
  expect_error(leer_libro_respuestas(f, def), "fila de adaptación")
  expect_error(validar_carga(f, def), "fila de adaptación")
})
