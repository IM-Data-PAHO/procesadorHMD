adaptacion_ejemplo <- function() {
  procesadorHMD::nueva_adaptacion(
    id = "TST-v4-prueba", pais = "TST", nombre_pais = "Tierra de Prueba", version_base = "HMD-PAI-prueba",
    territorios = data.frame(
      nivel = c("subnacional", "subnacional", "local", "local", "local"),
      codigo = c("TST-01", "TST-02", "TST-01-001", "TST-01-002", "TST-02-001"),
      nombre = c("Región Norte", "Región Sur", "Centro de salud Ñandú", "Hospital Central", "Puesto Río Claro"),
      tipo = c("Región", "Región", "Centro de salud", "Hospital", "Puesto de salud"),
      codigo_superior = c("", "", "TST-01", "TST-01", "TST-02")
    )
  )
}

comprobar_libro_llenado <- function(l) {
  testthat::expect_equal(l$metadatos$editor, "Ana Pérez")
  testthat::expect_equal(l$metadatos$unidades_visitadas, "3")
  r <- as.data.frame(l$respuestas)
  n1 <- r[r$id_pregunta == "N-0001", ]
  testthat::expect_equal(nrow(n1), 1)
  testthat::expect_equal(n1$puntaje, 3L)
  testthat::expect_equal(n1$puntaje_texto, "3 - Definido")
  testthat::expect_equal(n1$estado, "incluida")
  testthat::expect_equal(n1$recomendaciones, "Actualizar la **ley**; revisar <anexos> & \"actas\".")
  testthat::expect_equal(n1$pregunta_adaptada, "Existe un marco legal adaptado.")
  testthat::expect_equal(n1$nivel_2_adaptado, "Marco legal parcial.")
  testthat::expect_equal(n1$nivel_1_adaptado, "")
  testthat::expect_equal(n1$motivo_adaptacion, "Terminología del país.")
  testthat::expect_equal(n1$fecha_aplicacion, "2026-11-20")
  testthat::expect_equal(n1$equipo, "Equipo nacional")
  testthat::expect_equal(n1$codigo_territorio, "TST")
  n2 <- r[r$id_pregunta == "N-0002", ]
  testthat::expect_equal(n2$estado, "excluida")
  testthat::expect_equal(n2$motivo_exclusion, "No aplica.")
  testthat::expect_false("motivo" %in% names(r))
  testthat::expect_true(is.na(n2$puntaje))
  testthat::expect_equal(n2$pregunta_adaptada, "")

  loc <- r[r$nivel == "local", ]
  testthat::expect_equal(loc$codigo_territorio, c("TST-01-001", "TST-01-002", "TST-01-003", "TST-02-001"))
  testthat::expect_equal(loc$codigo_superior, c("TST-01", "TST-01", "TST-01", "TST-02"))
  testthat::expect_equal(loc$nombre_territorio[3], "Vacunatorio móvil")
  testthat::expect_equal(loc$tipo_territorio[3], "Vacunatorio")
  testthat::expect_equal(loc$puntaje, c(2L, NA, 5L, NA))

  testthat::expect_equal(nrow(l$preguntas_nuevas), 1)
  testthat::expect_equal(l$preguntas_nuevas$id_temporal, "NP-01")
  testthat::expect_equal(l$preguntas_nuevas$pregunta, "¿Existe un **registro** de temperatura?")
}

celdas_hoja <- function(wb, hoja) {
  procesadorHMD:::matriz_celdas(procesadorHMD:::leer_celdas(wb, hoja))
}

# Fills the workbook generated from def_ejemplo() and adaptacion_ejemplo() as
# a team would: metadata, headers, answers, one adapted question and the third
# (spare) facility block of "Local TST-01".
llenar_libro_prueba <- function(entrada, salida) {
  lay <- procesadorHMD:::layout_libro()
  lt <- lay$territorio
  cols <- procesadorHMD:::tabla_layout(lt$columnas)
  letra <- function(campo) openxlsx2::int2col(match(campo, cols$campo))
  wb <- openxlsx2::wb_load(entrada)
  poner <- function(hoja, dims, x) wb$add_data(hoja, x, dims = dims, col_names = FALSE)

  campos_m <- procesadorHMD:::tabla_layout(lay$metadatos$campos)
  fila_m <- function(campo) campos_m$fila[campos_m$campo == campo]
  poner("Metadatos", paste0("B", fila_m("editor")), "Ana Pérez")
  poner("Metadatos", paste0("B", fila_m("unidades_visitadas")), "3")

  cab <- procesadorHMD:::tabla_layout(lt$encabezado)
  valor <- function(campo) paste0(openxlsx2::int2col(lt$col_valor), cab$fila[cab$campo == campo])
  poner("Nacional", valor("fecha_aplicacion"), "2026-11-20")
  poner("Nacional", valor("equipo"), "Equipo nacional")
  poner("Subnacional TST-01", valor("riesgo"), "1 - Alto")

  filas_id <- function(hoja, id) {
    m <- celdas_hoja(wb, hoja)
    which(m[, 1] == id)
  }
  r <- filas_id("Nacional", "N-0001")
  poner("Nacional", paste0(letra("puntaje"), r[1]), "3 - Definido")
  poner("Nacional", paste0(letra("estado"), r[1]), "1 - Incluida")
  poner("Nacional", paste0(letra("recomendaciones"), r[1]), "Actualizar la **ley**; revisar <anexos> & \"actas\".")
  poner("Nacional", paste0(letra("pregunta"), r[1]), "Existe un marco legal adaptado.")
  poner("Nacional", paste0(letra("nivel_2"), r[1]), "Marco legal parcial.")
  poner("Nacional", paste0(letra("motivo_adaptacion"), r[1]), "Terminología del país.")
  r <- filas_id("Nacional", "N-0002")
  poner("Nacional", paste0(letra("estado"), r[1]), "2 - Excluida")
  poner("Nacional", paste0(letra("motivo_exclusion"), r[1]), "No aplica.")

  hoja_l <- "Local TST-01"
  m <- celdas_hoja(wb, hoja_l)
  etiqueta_codigo <- procesadorHMD:::tabla_layout(lt$establecimiento)$etiqueta[1]
  inicio <- which(m[, 2] == lay$tipos_fila$establecimiento & m[, lt$col_etiqueta] == etiqueta_codigo)[3]
  col_v <- openxlsx2::int2col(lt$col_valor)
  poner(hoja_l, paste0(col_v, inicio), "TST-01-003")
  poner(hoja_l, paste0(col_v, inicio + 1), "Vacunatorio móvil")
  poner(hoja_l, paste0(col_v, inicio + 2), "Vacunatorio")
  r <- which(m[, 1] == "L-0001")
  r <- r[r > inicio][1]
  poner(hoja_l, paste0(letra("puntaje"), r), "5 - Optimizado")
  poner(hoja_l, paste0(letra("estado"), r), "1 - Incluida")

  r <- which(m[, 1] == "L-0001")[1]
  poner(hoja_l, paste0(letra("puntaje"), r), "2 - Gestionado")

  poner("Preguntas nuevas", "A4", "NP-01")
  poner("Preguntas nuevas", "B4", "local")
  poner("Preguntas nuevas", "C4", "TST-01")
  poner("Preguntas nuevas", "F4", "¿Existe un **registro** de temperatura?")
  wb$save(salida)
  invisible(salida)
}
