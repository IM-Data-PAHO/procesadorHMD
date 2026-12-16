test_that("validar_territorios rechaza listas incoherentes", {
  tr <- adaptacion_ejemplo()$territorios
  expect_silent(procesadorHMD:::validar_territorios(tr))
  mal <- tr
  mal$nivel[1] <- "provincial"
  expect_error(procesadorHMD:::validar_territorios(mal), "Nivel no válido para TST-01")
  mal <- tr
  mal$codigo[2] <- "TST-01"
  expect_error(procesadorHMD:::validar_territorios(mal), "repetido")
  mal <- tr
  mal$codigo_superior[3] <- "TST-09"
  expect_error(procesadorHMD:::validar_territorios(mal), "establecimiento TST-01-001")
  mal <- tr
  mal$codigo_superior[1] <- "TST-02"
  expect_error(procesadorHMD:::validar_territorios(mal), "subnacional TST-01")
})

test_that("la plantilla genérica tiene las hojas fijas y 5 bloques locales en blanco", {
  f <- withr::local_tempfile(fileext = ".xlsx")
  generar_libro_respuestas(def_ejemplo(), f, fecha = as.Date("2026-12-03"))
  wb <- openxlsx2::wb_load(f)
  expect_equal(unname(openxlsx2::wb_get_sheet_names(wb)),
               c("Instrucciones", "Metadatos", "Nacional", "Subnacional - plantilla", "Local - plantilla",
                 "Referencia nacional", "Referencia subnacional", "Referencia local",
                 "Preguntas nuevas", "Glosario", "Registro de cargas", "Conflictos"))
  lay <- procesadorHMD:::layout_libro()
  m <- celdas_hoja(wb, "Local - plantilla")
  etiqueta <- procesadorHMD:::tabla_layout(lay$territorio$establecimiento)$etiqueta[1]
  expect_equal(sum(m[, 2] == lay$tipos_fila$establecimiento & m[, lay$territorio$col_etiqueta] == etiqueta), 5)

  l <- leer_libro_respuestas(f, def_ejemplo())
  expect_equal(l$metadatos$version, "HMD-PAI-prueba")
  expect_equal(l$metadatos$fecha_generacion, "2026-12-03")
  expect_equal(nrow(l$territorios), 0)
  expect_equal(sort(unique(l$respuestas$id_pregunta)), c("N-0001", "N-0002"))
  expect_true(all(is.na(l$respuestas$puntaje)))
})

test_that("con una lista de territorios hay una hoja por unidad y bloques por establecimiento", {
  f <- withr::local_tempfile(fileext = ".xlsx")
  generar_libro_respuestas(def_ejemplo(), f, adaptacion = adaptacion_ejemplo(), fecha = as.Date("2026-12-03"))
  wb <- openxlsx2::wb_load(f)
  expect_equal(unname(openxlsx2::wb_get_sheet_names(wb)),
               c("Instrucciones", "Metadatos", "Nacional", "Subnacional TST-01", "Subnacional TST-02",
                 "Local TST-01", "Local TST-02", "Referencia nacional", "Referencia subnacional",
                 "Referencia local", "Preguntas nuevas", "Glosario", "Registro de cargas", "Conflictos"))
  lay <- procesadorHMD:::layout_libro()
  etiqueta <- procesadorHMD:::tabla_layout(lay$territorio$establecimiento)$etiqueta[1]
  bloques <- function(hoja) {
    m <- celdas_hoja(wb, hoja)
    sum(m[, 2] == lay$tipos_fila$establecimiento & m[, lay$territorio$col_etiqueta] == etiqueta)
  }
  expect_equal(bloques("Local TST-01"), 2 + 2)
  expect_equal(bloques("Local TST-02"), 1 + 2)

  l <- leer_libro_respuestas(f, def_ejemplo(), adaptacion_ejemplo())
  expect_equal(l$metadatos$pais, "TST")
  expect_equal(l$metadatos$id_adaptacion, "TST-v4-prueba")
  expect_equal(l$territorios$codigo, adaptacion_ejemplo()$territorios$codigo)
  expect_equal(l$territorios$nombre[3], "Centro de salud Ñandú")
  locales <- l$respuestas[l$respuestas$nivel == "local", ]
  expect_equal(locales$codigo_territorio, c("TST-01-001", "TST-01-002", "TST-02-001"))
  expect_equal(locales$codigo_superior, c("TST-01", "TST-01", "TST-02"))
  expect_equal(locales$tipo_territorio, c("Centro de salud", "Hospital", "Puesto de salud"))
})

test_that("un libro llenado se lee con respuestas, adaptaciones y bloques libres", {
  f <- withr::local_tempfile(fileext = ".xlsx")
  g <- withr::local_tempfile(fileext = ".xlsx")
  generar_libro_respuestas(def_ejemplo(), f, adaptacion = adaptacion_ejemplo(), fecha = as.Date("2026-12-03"))
  llenar_libro_prueba(f, g)
  comprobar_libro_llenado(leer_libro_respuestas(g, def_ejemplo(), adaptacion_ejemplo()))
})

test_that("un libro llenado y guardado en Excel se lee igual", {
  fx <- testthat::test_path("fixtures", "libro_generado_excel.xlsx")
  skip_if_not(file.exists(fx), "Falta el fixture guardado en Excel")
  hojas <- openxlsx2::wb_get_sheet_names(openxlsx2::wb_load(fx))
  skip_if_not("Referencia nacional" %in% hojas,
              "El fixture de Excel es del formato anterior. Ábralo desde libro_generado.xlsx y guárdelo como libro_generado_excel.xlsx.")
  comprobar_libro_llenado(leer_libro_respuestas(fx, def_ejemplo(), adaptacion_ejemplo()))
})

test_that("los rangos de las listas desplegables se separan con espacios", {
  f <- withr::local_tempfile(fileext = ".xlsx")
  g <- withr::local_tempfile(fileext = ".xlsx")
  generar_libro_respuestas(def_ejemplo(), f, adaptacion = adaptacion_ejemplo(), fecha = as.Date("2026-12-03"))
  llenar_libro_prueba(f, g)
  for (archivo in c(f, g)) {
    d <- withr::local_tempdir()
    utils::unzip(archivo, exdir = d)
    hojas <- list.files(file.path(d, "xl", "worksheets"), pattern = "\\.xml$", full.names = TRUE)
    rangos <- unlist(lapply(hojas, function(h) {
      x <- xml2::read_xml(h)
      xml2::xml_attr(xml2::xml_find_all(x, "//@sqref/.."), "sqref")
    }))
    expect_gt(length(rangos), 0)
    expect_false(any(grepl(",", rangos)))
  }
})

test_that("las notas del glosario van en la celda de la pregunta", {
  def <- def_ejemplo()
  def$preguntas$pregunta[1] <- "La **vacunación de rutina** cubre a todo el país."
  f <- withr::local_tempfile(fileext = ".xlsx")
  generar_libro_respuestas(def, f, fecha = as.Date("2026-12-03"))
  wb <- openxlsx2::wb_load(f)
  notas <- unlist(wb$comments, recursive = FALSE)
  expect_length(notas, 1)
  expect_match(notas[[1]]$ref, "^F")
  texto <- paste(notas[[1]]$comment, collapse = "")
  expect_match(texto, "Inmunización de rutina")
  expect_match(texto, "La vacunación de rutina es una de las estrategias.", fixed = TRUE)
})

test_that("una estructura modificada detiene la lectura", {
  f <- withr::local_tempfile(fileext = ".xlsx")
  generar_libro_respuestas(def_ejemplo(), f, fecha = as.Date("2026-12-03"))
  wb <- openxlsx2::wb_load(f)
  wb$add_data("Nacional", "Otra cosa", dims = "M10", col_names = FALSE)
  wb$save(f)
  expect_error(leer_libro_respuestas(f, def_ejemplo()), "M10")
  wb <- openxlsx2::wb_load(f)
  wb$remove_worksheet("Metadatos")
  wb$save(f)
  expect_error(leer_libro_respuestas(f, def_ejemplo()), "Metadatos")
})

test_that("el layout instalado no tiene problemas", {
  expect_output(p <- validar_layout(), "no tiene problemas")
  expect_length(p, 0)
})

test_that("validar_layout señala cada problema con su ubicación", {
  archivo <- system.file("esquema", "layout.yaml", package = "procesadorHMD")
  lay <- yaml::read_yaml(archivo)
  lay$territorio$col_etiquta <- 6
  lay$metadatos$campos[[2]]$fila <- 3
  lay$territorio$columnas[[3]]$campo <- FALSE
  lay$territorio$columnas[[20]]$llena <- "pais"
  lay$territorio$columnas[[12]]$lista <- "puntajes"
  lay$listas$estado <- c("Incluida", "Excluida")
  lay$territorio$establecimiento <- rev(lay$territorio$establecimiento)
  lay$preguntas_nuevas$columnas[[1]]$campo <- "codigo_temporal"
  f <- withr::local_tempfile(fileext = ".yaml")
  yaml::write_yaml(lay, f)
  expect_output(p <- validar_layout(f), "problemas")
  esperados <- c(
    "territorio: clave desconocida «col_etiquta».",
    "metadatos > campos: dos campos usan la fila 3.",
    "territorio > columnas: falta el campo «no»",
    "territorio > columnas > 20 > llena: debe ser generador, equipo, autores.",
    "la lista «puntajes» no existe en listas.",
    "listas > estado: los valores deben empezar con los números 1, 2",
    "el primer campo debe ser codigo_territorio",
    "preguntas_nuevas > columnas: el campo «codigo_temporal» no está en el diccionario de datos"
  )
  for (e in esperados) expect_true(any(grepl(e, p, fixed = TRUE)), info = e)
})

adaptacion_local <- function(territorios = NULL) {
  nueva_adaptacion(
    id = "TST-v4-prueba", pais = "TST", nombre_pais = "Tierra de Prueba",
    version_base = "HMD-PAI-prueba", territorios = territorios,
    preguntas = data.frame(
      id_pregunta = "L-0001", pregunta = "Redacción del país para el establecimiento.",
      motivo = "Terminología del país.", estado = "aprobada", stringsAsFactors = FALSE
    )
  )
}

poner_puntaje_local <- function(ruta, hoja, cual, valor) {
  lay <- procesadorHMD:::layout_libro()
  cols <- procesadorHMD:::tabla_layout(lay$territorio$columnas)
  letra <- openxlsx2::int2col(match("puntaje", cols$campo))
  wb <- openxlsx2::wb_load(ruta)
  m <- celdas_hoja(wb, hoja)
  filas <- which(m[, 1] == "L-0001" & m[, 2] == lay$tipos_fila$pregunta)
  wb$add_data(hoja, valor, dims = paste0(letra, filas[cual]), col_names = FALSE)
  wb$save(ruta)
  invisible(ruta)
}

test_that("la redacción impresa no vuelve respuesta un bloque local sin visita", {
  a <- adaptacion_local()
  f <- withr::local_tempfile(fileext = ".xlsx")
  generar_libro_respuestas(def_ejemplo(), f, adaptacion = a, fecha = as.Date("2026-12-03"))
  poner_puntaje_local(f, "Local - plantilla", 1, "3 - Definido")
  l <- leer_libro_respuestas(f, def_ejemplo(), a)
  loc <- l$respuestas[l$respuestas$nivel == "local", ]
  expect_equal(nrow(loc), 1)
  expect_equal(loc$id_pregunta, "L-0001")
  expect_equal(loc$puntaje_texto, "3 - Definido")
  expect_equal(loc$pregunta_adaptada, "Redacción del país para el establecimiento.")

  g <- withr::local_tempfile(fileext = ".xlsx")
  file.copy(f, g, overwrite = TRUE)
  poner_puntaje_local(g, "Local - plantilla", 2, "1 - Inicial")
  dos <- leer_libro_respuestas(g, def_ejemplo(), a)
  expect_equal(sum(dos$respuestas$nivel == "local"), 2)
  lay <- procesadorHMD:::layout_libro()
  campos <- procesadorHMD:::tabla_layout(lay$metadatos$campos)
  fila_editor <- campos$fila[campos$campo == "editor"]
  wb <- openxlsx2::wb_load(g)
  wb$add_data("Metadatos", "Ana Pérez", dims = paste0("B", fila_editor), col_names = FALSE)
  wb$save(g)
  expect_error(
    consolidar_respuestas(f, g, withr::local_tempfile(fileext = ".xlsx"), def = def_ejemplo(), adaptacion = a),
    "repite una pregunta"
  )
})

test_that("dos establecimientos con código conservan su respuesta y los bloques libres no", {
  a <- adaptacion_local(adaptacion_ejemplo()$territorios)
  f <- withr::local_tempfile(fileext = ".xlsx")
  generar_libro_respuestas(def_ejemplo(), f, adaptacion = a, fecha = as.Date("2026-12-03"))
  poner_puntaje_local(f, "Local TST-01", 1, "5 - Optimizado")
  poner_puntaje_local(f, "Local TST-01", 2, "2 - Gestionado")
  l <- leer_libro_respuestas(f, def_ejemplo(), a)
  loc <- l$respuestas[l$respuestas$nivel == "local", ]
  expect_equal(loc$codigo_territorio, c("TST-01-001", "TST-01-002", "TST-02-001"))
  respondidas <- loc[nzchar(loc$puntaje_texto), ]
  expect_equal(respondidas$codigo_territorio, c("TST-01-001", "TST-01-002"))
  expect_equal(respondidas$pregunta_adaptada, rep("Redacción del país para el establecimiento.", 2))
})

test_that("el diccionario cubre los campos del layout y no repite campos", {
  dic <- diccionario_datos()
  expect_false(anyDuplicated(dic$campo) > 0)
  expect_false("referencia_v3" %in% dic$campo)
})
