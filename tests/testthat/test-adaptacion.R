test_that("una adaptación sin versión base se rechaza y una incoherente enumera sus problemas", {
  def <- def_ejemplo()
  expect_error(validar_adaptacion(nueva_adaptacion(), def), "versión base")
  f <- withr::local_tempfile(fileext = ".xlsx")
  expect_error(generar_libro_respuestas(def, f, adaptacion = nueva_adaptacion()), "versión base")
  mala <- nueva_adaptacion(
    version_base = "otra",
    preguntas = data.frame(id_pregunta = c("N-9999", "N-0001"), pregunta = c("Texto", ""), motivo = c("", "")),
    preguntas_nuevas = data.frame(id = "N-0001", nivel = "nacional", pregunta = "Nueva", nivel_1 = "a"),
    glosario = data.frame(id = c("T-001", "T-009"), termino = c("", "Inmunización de rutina"), definicion = c("", "Otra"))
  )
  expect_error(validar_adaptacion(mala, def), "N-9999")
  expect_error(validar_adaptacion(mala, def), "no tiene motivo")
  expect_error(validar_adaptacion(mala, def), "no tiene nivel_2")
  expect_error(validar_adaptacion(mala, def), "ya está en el registro")
  expect_error(validar_adaptacion(mala, def), "ya existe en el glosario")
})

test_that("el libro se genera con la adaptación ya escrita y se lee igual", {
  def <- def_ejemplo()
  a <- nueva_adaptacion(
    id = "TST-v4-prueba", pais = "TST", nombre_pais = "Tierra de Prueba", version_base = def$version$id,
    territorios = adaptacion_ejemplo()$territorios,
    preguntas = data.frame(id_pregunta = "N-0001", pregunta = "Marco legal del país.",
                           nivel_2 = "Marco parcial.", motivo = "Terminología del país.", estado = "aprobada"),
    preguntas_nuevas = data.frame(id = "TST-N-0001", nivel = "nacional", componente = "C01",
                                  pregunta = "Pregunta propia del país.",
                                  nivel_1 = "a", nivel_2 = "b", nivel_3 = "c", nivel_4 = "d", nivel_5 = "e",
                                  motivo = "No está en la versión base.", estado = "aprobada"),
    glosario = data.frame(id = "T-001", termino = "Vacunación rutinaria",
                          definicion = "Definición del país.", fuente = "País", estado = "aprobada")
  )
  f <- withr::local_tempfile(fileext = ".xlsx")
  generar_libro_respuestas(def, f, adaptacion = a, fecha = as.Date("2026-12-04"))
  l <- leer_libro_respuestas(f, def, a)
  n1 <- l$respuestas[l$respuestas$id_pregunta == "N-0001", ]
  expect_equal(n1$pregunta_adaptada, "Marco legal del país.")
  expect_equal(n1$nivel_2_adaptado, "Marco parcial.")
  expect_equal(n1$motivo_adaptacion, "Terminología del país.")
  expect_equal(n1$puntaje_texto, "")
  nueva <- l$preguntas_nuevas[nzchar(l$preguntas_nuevas$id_temporal), ]
  expect_equal(nueva$id_temporal, "TST-N-0001")
  expect_equal(nueva$pregunta, "Pregunta propia del país.")
  wb <- openxlsx2::wb_load(f)
  g <- openxlsx2::wb_to_df(wb, sheet = "Glosario")
  expect_true("Vacunación rutinaria" %in% g$Término)

  y <- withr::local_tempfile(fileext = ".yaml")
  escribir_adaptacion(a, y, con_glosario = TRUE)
  leido <- leer_adaptacion(y)
  expect_match(leido$id, "^TST-v4-adap-[0-9a-f]{6}$")
  a$id <- leido$id
  expect_equal(leido, a)
  expect_true(file.exists(sub("\\.yaml$", "-glosario.yaml", y)))
})

test_that("la comparación V3 se queda solo con lo que cambió el país", {
  base <- data.frame(
    hoja = "Nivel nacional", fila = 5:6, texto = c("Texto base", "Texto corregido en V4"),
    nivel_1 = c("d1", "d1"), nivel_2 = c("d2", "d2"), nivel_3 = c("d3", "d3"),
    nivel_4 = c("d4", "d4"), nivel_5 = c("d5", "d5")
  )
  pais <- base
  pais$texto <- c("Texto del país", "Texto corregido en V4")
  pais$nivel_1[2] <- ""
  v4 <- data.frame(
    id = c("N-0001", "N-0002"), pregunta = c("Texto base", "Texto de la V4"),
    nivel_1 = c("d1", "d1"), nivel_2 = c("d2", "d2"), nivel_3 = c("d3", "d3"),
    nivel_4 = c("d4", "d4"), nivel_5 = c("d5", "d5")
  )
  mapeo <- data.frame(id_v4 = c("N-0001", "N-0002", "N-0003"), hoja_v3 = "Nivel nacional",
                      fila_v3 = c(5L, 6L, 99L))
  r <- procesadorHMD:::cambios_preguntas_v3(pais, base, v4, mapeo)
  expect_equal(r$preguntas$id_pregunta, "N-0001")
  expect_equal(r$preguntas$pregunta, "Texto del país")
  expect_equal(r$preguntas$nivel_1, "")
  expect_equal(r$no_encontradas$id_v4, "N-0003")
})

test_that("el lote escribe la plantilla y un libro por país", {
  dir <- withr::local_tempdir()
  a <- nueva_adaptacion(pais = "TST", nombre_pais = "Tierra de Prueba", version_base = "HMD-PAI-prueba")
  rutas <- generar_libros_respuestas(def_ejemplo(), dir, list(a), fecha = as.Date("2026-12-04"))
  expect_length(rutas, 2)
  expect_true(all(file.exists(rutas)))
})
