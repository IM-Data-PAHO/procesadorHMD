test_that("una sustitución cambia el texto base y no la redacción propia", {
  def <- def_ejemplo()
  base <- adaptacion_ejemplo()
  a <- nueva_adaptacion(
    pais = base$pais, nombre_pais = base$nombre_pais, version_base = base$version_base,
    territorios = base$territorios,
    sustituciones = data.frame(
      termino = "PAI", reemplazo = "programa", nacional = "programa nacional",
      subnacional = "", local = "", stringsAsFactors = FALSE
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
  pregunta <- m[filas[1], match("pregunta", cols$campo)]
  adaptada <- m[filas[2], match("pregunta", cols$campo)]
  expect_match(procesadorHMD::quitar_marcas(pregunta), "programa nacional")
  expect_equal(adaptada, "Texto PAI del país.")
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
  l <- leer_libro_respuestas(f)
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
