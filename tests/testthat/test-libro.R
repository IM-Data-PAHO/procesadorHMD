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
                 "Preguntas nuevas", "Glosario", "Registro de cargas", "Conflictos"))
  lay <- procesadorHMD:::layout_libro()
  m <- celdas_hoja(wb, "Local - plantilla")
  etiqueta <- procesadorHMD:::tabla_layout(lay$territorio$establecimiento)$etiqueta[1]
  expect_equal(sum(m[, 2] == lay$tipos_fila$establecimiento & m[, lay$territorio$col_etiqueta] == etiqueta), 5)

  l <- leer_libro_respuestas(f)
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
                 "Local TST-01", "Local TST-02", "Preguntas nuevas", "Glosario", "Registro de cargas", "Conflictos"))
  lay <- procesadorHMD:::layout_libro()
  etiqueta <- procesadorHMD:::tabla_layout(lay$territorio$establecimiento)$etiqueta[1]
  bloques <- function(hoja) {
    m <- celdas_hoja(wb, hoja)
    sum(m[, 2] == lay$tipos_fila$establecimiento & m[, lay$territorio$col_etiqueta] == etiqueta)
  }
  expect_equal(bloques("Local TST-01"), 2 + 2)
  expect_equal(bloques("Local TST-02"), 1 + 2)

  l <- leer_libro_respuestas(f)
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
  comprobar_libro_llenado(leer_libro_respuestas(g))
})

test_that("un libro llenado y guardado en Excel se lee igual", {
  fx <- testthat::test_path("fixtures", "libro_generado_excel.xlsx")
  skip_if_not(file.exists(fx), "Falta el fixture guardado en Excel")
  # The saved fixture predates the Conflictos sheet and the renamed status
  # column. Patch a temporary copy so the reader can open it.
  wb <- openxlsx2::wb_load(fx)
  if (!"Conflictos" %in% openxlsx2::wb_get_sheet_names(wb)) wb$add_worksheet("Conflictos")
  for (hoja in openxlsx2::wb_get_sheet_names(wb)) {
    datos <- as.matrix(openxlsx2::wb_to_df(wb, sheet = hoja, col_names = FALSE))
    pos <- which(datos == "Estado de revisión", arr.ind = TRUE)
    for (i in seq_len(nrow(pos))) {
      wb$add_data(hoja, "Estado de adaptación", dims = openxlsx2::wb_dims(pos[i, "row"], pos[i, "col"]),
                  col_names = FALSE)
    }
  }
  if ("Preguntas nuevas" %in% openxlsx2::wb_get_sheet_names(wb)) {
    datos <- as.matrix(openxlsx2::wb_to_df(wb, sheet = "Preguntas nuevas", col_names = FALSE))
    if (!any(datos[3, ] == "Estado de adaptación", na.rm = TRUE)) {
      j <- max(which(nzchar(datos[3, ]))) + 1L
      wb$add_data("Preguntas nuevas", "Estado de adaptación", dims = openxlsx2::wb_dims(3, j), col_names = FALSE)
    }
  }
  fx <- withr::local_tempfile(fileext = ".xlsx")
  wb$save(fx)
  comprobar_libro_llenado(leer_libro_respuestas(fx))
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
  expect_error(leer_libro_respuestas(f), "M10")
  wb <- openxlsx2::wb_load(f)
  wb$remove_worksheet("Metadatos")
  wb$save(f)
  expect_error(leer_libro_respuestas(f), "Metadatos")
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

test_that("el diccionario cubre los campos del layout y no repite campos", {
  dic <- diccionario_datos()
  expect_false(anyDuplicated(dic$campo) > 0)
  expect_false("referencia_v3" %in% dic$campo)
})
