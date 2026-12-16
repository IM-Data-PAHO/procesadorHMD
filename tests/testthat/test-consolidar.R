libro_base <- function(env = parent.frame()) {
  f <- withr::local_tempfile(fileext = ".xlsx", .local_envir = env)
  generar_libro_respuestas(def_ejemplo(), f, adaptacion = adaptacion_ejemplo(), fecha = as.Date("2026-12-03"))
  f
}

copia_libro <- function(entrada, env = parent.frame()) {
  salida <- withr::local_tempfile(fileext = ".xlsx", .local_envir = env)
  if (!file.copy(entrada, salida, overwrite = TRUE)) stop("No se pudo copiar el libro.")
  salida
}

fila_meta <- function(campo) {
  lay <- procesadorHMD:::layout_libro()
  campos <- procesadorHMD:::tabla_layout(lay$metadatos$campos)
  campos$fila[campos$campo == campo]
}

poner_meta <- function(ruta, campo, valor) {
  wb <- openxlsx2::wb_load(ruta)
  wb$add_data("Metadatos", valor, dims = paste0("B", fila_meta(campo)), col_names = FALSE)
  wb$save(ruta)
  invisible(ruta)
}

poner_nacional <- function(ruta, id, campo, valor) {
  lay <- procesadorHMD:::layout_libro()
  cols <- procesadorHMD:::tabla_layout(lay$territorio$columnas)
  letra <- openxlsx2::int2col(match(campo, cols$campo))
  wb <- openxlsx2::wb_load(ruta)
  m <- celdas_hoja(wb, "Nacional")
  fila <- which(m[, 1] == id & m[, 2] == lay$tipos_fila$pregunta)[1]
  wb$add_data("Nacional", valor, dims = paste0(letra, fila), col_names = FALSE)
  wb$save(ruta)
  invisible(ruta)
}

con_editor <- function(ruta, editor) poner_meta(ruta, "editor", editor)

test_that("dos cargas que completan celdas distintas se aceptan una vez", {
  base <- libro_base()
  ana <- copia_libro(base)
  luis <- copia_libro(base)
  con_editor(ana, "Ana Pérez")
  con_editor(luis, "Luis Mora")
  poner_nacional(ana, "N-0001", "puntaje", "3 - Definido")
  poner_nacional(luis, "N-0002", "estado", "2 - Excluida")
  poner_nacional(luis, "N-0002", "motivo_exclusion", "No aplica.")
  # The same score from both uploads is one new answer, not two.
  poner_nacional(luis, "N-0001", "puntaje", "3 - Definido")

  out <- withr::local_tempfile(fileext = ".xlsx")
  fecha <- as.POSIXct("2026-12-06 15:00:00")
  r <- consolidar_respuestas(base, c(ana, luis), out, fecha = fecha, def = def_ejemplo())

  expect_equal(r$nuevas, 2L)
  expect_equal(r$sobrescritas, 0L)
  expect_equal(r$borradas, 0L)
  expect_equal(r$en_conflicto, 0L)
  expect_equal(r$id_consolidacion, "C-20261206-150000")
  expect_equal(r$id_consolidacion_origen, "")

  l <- leer_libro_respuestas(out, def_ejemplo())
  n1 <- l$respuestas[l$respuestas$id_pregunta == "N-0001", ]
  n2 <- l$respuestas[l$respuestas$id_pregunta == "N-0002", ]
  expect_equal(n1$puntaje_texto, "3 - Definido")
  expect_equal(n1$editor_fila, "Ana Pérez; Luis Mora")
  expect_equal(n1$ultima_modificacion, "2026-12-06 15:00:00")
  expect_equal(n1$operacion, "")
  expect_equal(n2$estado, "excluida")
  expect_equal(n2$motivo_exclusion, "No aplica.")
  expect_equal(l$metadatos$editor, "")
  expect_equal(l$metadatos$fecha_base, "2026-12-06 15:00:00")
  expect_equal(l$metadatos$id_consolidacion, r$id_consolidacion)
  expect_equal(l$metadatos$id_consolidacion_origen, "")

  reg <- celdas_hoja(openxlsx2::wb_load(out), "Registro de cargas")
  expect_equal(reg[2, 4], "2")
  expect_equal(reg[2, 8], r$id_consolidacion)
})

test_that("valores distintos conservan la base y quedan en Conflictos", {
  base <- libro_base()
  ana <- copia_libro(base)
  luis <- copia_libro(base)
  con_editor(ana, "Ana Pérez")
  con_editor(luis, "Luis Mora")
  poner_nacional(ana, "N-0001", "puntaje", "3 - Definido")
  poner_nacional(luis, "N-0001", "puntaje", "4 - Gestionado cuantitativamente")
  out <- withr::local_tempfile(fileext = ".xlsx")
  r <- consolidar_respuestas(base, c(ana, luis), out, fecha = as.POSIXct("2026-12-06 16:00:00"), def = def_ejemplo())
  l <- leer_libro_respuestas(out, def_ejemplo())
  expect_true(is.na(l$respuestas$puntaje[l$respuestas$id_pregunta == "N-0001"]))
  expect_equal(r$nuevas, 0L)
  expect_equal(r$en_conflicto, 1L)
  conf <- celdas_hoja(openxlsx2::wb_load(out), "Conflictos")
  expect_equal(conf[2:3, 4], c("puntaje", "puntaje"))
  expect_equal(sort(conf[2:3, 6]), sort(c("3 - Definido", "4 - Gestionado cuantitativamente")))
  expect_equal(conf[2, 5], "")
})

test_that("sobrescribir reemplaza, y dos sobrescrituras distintas conservan la base", {
  base <- libro_base()
  ana <- copia_libro(base)
  con_editor(ana, "Ana Pérez")
  poner_nacional(ana, "N-0001", "puntaje", "3 - Definido")
  medio <- withr::local_tempfile(fileext = ".xlsx")
  consolidar_respuestas(base, ana, medio, fecha = as.POSIXct("2026-12-06 15:00:00"), def = def_ejemplo())

  uno <- copia_libro(medio)
  dos <- copia_libro(medio)
  con_editor(uno, "Ana Pérez")
  con_editor(dos, "Luis Mora")
  poner_nacional(uno, "N-0001", "puntaje", "5 - Optimizado")
  poner_nacional(uno, "N-0001", "operacion", "1 - Sobrescribir")
  out <- withr::local_tempfile(fileext = ".xlsx")
  r <- consolidar_respuestas(medio, uno, out, fecha = as.POSIXct("2026-12-06 17:00:00"), def = def_ejemplo())
  l <- leer_libro_respuestas(out, def_ejemplo())
  expect_equal(l$respuestas$puntaje_texto[l$respuestas$id_pregunta == "N-0001"], "5 - Optimizado")
  expect_equal(l$respuestas$operacion[l$respuestas$id_pregunta == "N-0001"], "")
  expect_equal(r$sobrescritas, 1L)
  expect_equal(l$metadatos$id_consolidacion_origen, "C-20261206-150000")

  poner_nacional(dos, "N-0001", "puntaje", "1 - Inicial")
  poner_nacional(dos, "N-0001", "operacion", "1 - Sobrescribir")
  conflicto <- withr::local_tempfile(fileext = ".xlsx")
  r <- consolidar_respuestas(medio, c(uno, dos), conflicto, fecha = as.POSIXct("2026-12-06 18:00:00"), def = def_ejemplo())
  l <- leer_libro_respuestas(conflicto, def_ejemplo())
  expect_equal(l$respuestas$puntaje_texto[l$respuestas$id_pregunta == "N-0001"], "3 - Definido")
  expect_equal(r$en_conflicto, 1L)
  expect_equal(r$sobrescritas, 0L)
})

test_that("editar sin sobrescribir una celda con valor es un conflicto, y borrar la vacía", {
  base <- libro_base()
  ana <- copia_libro(base)
  con_editor(ana, "Ana Pérez")
  poner_nacional(ana, "N-0001", "puntaje", "3 - Definido")
  medio <- withr::local_tempfile(fileext = ".xlsx")
  consolidar_respuestas(base, ana, medio, fecha = as.POSIXct("2026-12-06 15:00:00"), def = def_ejemplo())

  normal <- copia_libro(medio)
  con_editor(normal, "Luis Mora")
  poner_nacional(normal, "N-0001", "puntaje", "4 - Gestionado cuantitativamente")
  out <- withr::local_tempfile(fileext = ".xlsx")
  r <- consolidar_respuestas(medio, normal, out, fecha = as.POSIXct("2026-12-06 17:00:00"), def = def_ejemplo())
  l <- leer_libro_respuestas(out, def_ejemplo())
  expect_equal(l$respuestas$puntaje_texto[l$respuestas$id_pregunta == "N-0001"], "3 - Definido")
  expect_equal(r$en_conflicto, 1L)

  borra <- copia_libro(medio)
  con_editor(borra, "Ana Pérez")
  poner_nacional(borra, "N-0001", "operacion", "2 - Limpiar fila")
  vacio <- withr::local_tempfile(fileext = ".xlsx")
  r <- consolidar_respuestas(medio, borra, vacio, fecha = as.POSIXct("2026-12-06 19:00:00"), def = def_ejemplo())
  l <- leer_libro_respuestas(vacio, def_ejemplo())
  expect_true(is.na(l$respuestas$puntaje[l$respuestas$id_pregunta == "N-0001"]))
  expect_equal(r$borradas, 1L)

  otro <- copia_libro(medio)
  con_editor(otro, "Luis Mora")
  poner_nacional(otro, "N-0001", "puntaje", "5 - Optimizado")
  poner_nacional(otro, "N-0001", "operacion", "1 - Sobrescribir")
  choque <- withr::local_tempfile(fileext = ".xlsx")
  r <- consolidar_respuestas(medio, c(borra, otro), choque, fecha = as.POSIXct("2026-12-06 20:00:00"), def = def_ejemplo())
  l <- leer_libro_respuestas(choque, def_ejemplo())
  expect_equal(l$respuestas$puntaje_texto[l$respuestas$id_pregunta == "N-0001"], "3 - Definido")
  expect_equal(r$en_conflicto, 1L)
})

test_that("un Monitoreo distinto o un libro sin EDITOR rechazan el lote", {
  base <- libro_base()
  ana <- copia_libro(base)
  con_editor(ana, "Ana Pérez")
  poner_nacional(ana, "N-0001", "puntaje", "3 - Definido")
  otro <- copia_libro(ana)
  poner_meta(otro, "id_monitoreo", "OTRO-2026-01")
  out <- withr::local_tempfile(fileext = ".xlsx")
  expect_error(consolidar_respuestas(base, c(ana, otro), out, def = def_ejemplo()), "id_monitoreo")
  expect_false(file.exists(out))

  sin_editor <- copia_libro(base)
  poner_nacional(sin_editor, "N-0001", "puntaje", "3 - Definido")
  expect_error(consolidar_respuestas(base, sin_editor, out, def = def_ejemplo()), "EDITOR")
  expect_false(file.exists(out))
})

test_that("un establecimiento nuevo y una hoja nueva entran cuando hay acuerdo", {
  base <- libro_base()
  ana <- copia_libro(base)
  con_editor(ana, "Ana Pérez")
  lay <- procesadorHMD:::layout_libro()
  lt <- lay$territorio
  wb <- openxlsx2::wb_load(ana)
  m <- celdas_hoja(wb, "Local TST-01")
  etiqueta <- procesadorHMD:::tabla_layout(lt$establecimiento)$etiqueta[1]
  inicio <- which(m[, 2] == lay$tipos_fila$establecimiento & m[, lt$col_etiqueta] == etiqueta)[3]
  col_v <- openxlsx2::int2col(lt$col_valor)
  wb$add_data("Local TST-01", "TST-01-003", dims = paste0(col_v, inicio), col_names = FALSE)
  wb$add_data("Local TST-01", "Vacunatorio móvil", dims = paste0(col_v, inicio + 1), col_names = FALSE)
  wb$add_data("Local TST-01", "Vacunatorio", dims = paste0(col_v, inicio + 2), col_names = FALSE)
  cols <- procesadorHMD:::tabla_layout(lt$columnas)
  letra <- openxlsx2::int2col(match("puntaje", cols$campo))
  r <- which(m[, 1] == "L-0001" & m[, 2] == lay$tipos_fila$pregunta)
  r <- r[r > inicio][1]
  wb$add_data("Local TST-01", "5 - Optimizado", dims = paste0(letra, r), col_names = FALSE)
  wb$clone_worksheet(old = "Subnacional TST-02", new = "Subnacional TST-09")
  cab <- procesadorHMD:::tabla_layout(lt$encabezado)
  wb$add_data("Subnacional TST-09", "TST-09", dims = paste0(col_v, cab$fila[cab$campo == "codigo_territorio"]), col_names = FALSE)
  wb$add_data("Subnacional TST-09", "Región Este", dims = paste0(col_v, cab$fila[cab$campo == "nombre_territorio"]), col_names = FALSE)
  wb$add_data("Subnacional TST-09", "2026-11-02", dims = paste0(col_v, cab$fila[cab$campo == "fecha_aplicacion"]), col_names = FALSE)
  wb$save(ana)

  out <- withr::local_tempfile(fileext = ".xlsx")
  consolidar_respuestas(base, ana, out, fecha = as.POSIXct("2026-12-06 15:00:00"), def = def_ejemplo())
  l <- leer_libro_respuestas(out, def_ejemplo())
  nuevo <- l$respuestas[l$respuestas$codigo_territorio == "TST-01-003", ]
  expect_equal(nuevo$nombre_territorio, "Vacunatorio móvil")
  expect_equal(nuevo$puntaje_texto, "5 - Optimizado")
  expect_true("Subnacional TST-09" %in% openxlsx2::wb_get_sheet_names(openxlsx2::wb_load(out)))
  expect_equal(l$territorios$codigo[l$territorios$nivel == "subnacional"], c("TST-01", "TST-02", "TST-09"))
  nombres <- openxlsx2::wb_get_sheet_names(openxlsx2::wb_load(out))
  expect_lt(match("Subnacional TST-09", nombres), match("Preguntas nuevas", nombres))
})

test_that("una pregunta nueva acordada se agrega y una en desacuerdo queda en Conflictos", {
  base <- libro_base()
  ana <- copia_libro(base)
  luis <- copia_libro(base)
  con_editor(ana, "Ana Pérez")
  con_editor(luis, "Luis Mora")
  escribir_pregunta <- function(ruta, fila, valores) {
    wb <- openxlsx2::wb_load(ruta)
    for (i in seq_along(valores)) {
      wb$add_data("Preguntas nuevas", valores[i], dims = paste0(openxlsx2::int2col(i), fila), col_names = FALSE)
    }
    wb$save(ruta)
  }
  escribir_pregunta(ana, 4, c("NP-01", "local", "TST-01", "", "", "¿Hay registro?"))
  escribir_pregunta(luis, 4, c("NP-01", "local", "TST-01", "", "", "¿Hay otro registro?"))
  escribir_pregunta(luis, 5, c("NP-02", "nacional", "todos", "", "", "¿Hay actas?"))

  out <- withr::local_tempfile(fileext = ".xlsx")
  r <- consolidar_respuestas(base, c(ana, luis), out, fecha = as.POSIXct("2026-12-06 15:00:00"), def = def_ejemplo())
  l <- leer_libro_respuestas(out, def_ejemplo())
  expect_equal(sort(l$preguntas_nuevas$id_temporal), c("NP-01", "NP-02"))
  np1 <- l$preguntas_nuevas[l$preguntas_nuevas$id_temporal == "NP-01", ]
  expect_equal(np1$pregunta, "")
  expect_equal(l$preguntas_nuevas$pregunta[l$preguntas_nuevas$id_temporal == "NP-02"], "¿Hay actas?")
  expect_gte(r$en_conflicto, 1L)
  conf <- celdas_hoja(openxlsx2::wb_load(out), "Conflictos")
  expect_true(any(conf[, 3] == "NP-01" & conf[, 4] == "pregunta"))
})

test_that("un texto, un puntaje o una exclusión sin motivo rechazan la carga", {
  def <- def_ejemplo()
  base <- libro_base()
  texto <- copia_libro(base)
  poner_nacional(texto, "N-0001", "pregunta", "Texto que no es la definición.")
  expect_error(validar_carga(texto, def), "motivo de la adaptación")
  evidencia <- copia_libro(base)
  poner_nacional(evidencia, "N-0002", "evidencia_sugerida", "Otra evidencia")
  expect_error(validar_carga(evidencia, def), "no coincide")

  puntaje <- copia_libro(base)
  poner_nacional(puntaje, "N-0001", "puntaje", "7")
  expect_error(validar_carga(puntaje, def), "no es un puntaje")

  excluida <- copia_libro(base)
  poner_nacional(excluida, "N-0001", "estado", "2 - Excluida")
  expect_error(consolidar_respuestas(base, con_editor(excluida, "Ana Pérez"),
                                    withr::local_tempfile(fileext = ".xlsx"),
                                    def = def), "excluida")
})

test_that("una segunda hoja nacional y un país distinto rechazan la carga", {
  def <- def_ejemplo()
  base <- libro_base()
  wb <- openxlsx2::wb_load(base)
  lay <- procesadorHMD:::layout_libro()
  cab <- procesadorHMD:::tabla_layout(lay$territorio$encabezado)
  fila <- cab$fila[cab$campo == "nivel"]
  col <- openxlsx2::int2col(lay$territorio$col_valor)
  wb$add_data("Subnacional TST-01", "nacional", dims = paste0(col, fila), col_names = FALSE)
  dos <- withr::local_tempfile(fileext = ".xlsx")
  wb$save(dos)
  expect_error(validar_carga(dos, def), "una sola hoja nacional")

  otro <- copia_libro(base)
  wb <- openxlsx2::wb_load(otro)
  fila_c <- cab$fila[cab$campo == "codigo_territorio"]
  wb$add_data("Nacional", "OTRO", dims = paste0(col, fila_c), col_names = FALSE)
  wb$save(otro)
  expect_error(validar_carga(otro, def), "Metadatos")
})

test_that("simular no escribe y una operación vieja queda en conflicto", {
  def <- def_ejemplo()
  base <- libro_base()
  ana <- copia_libro(base)
  con_editor(ana, "Ana Pérez")
  poner_nacional(ana, "N-0001", "puntaje", "3 - Definido")
  medio <- withr::local_tempfile(fileext = ".xlsx")
  consolidar_respuestas(base, ana, medio, fecha = as.POSIXct("2026-12-06 15:00:00"), def = def)

  viejo <- copia_libro(medio)
  con_editor(viejo, "Luis Mora")
  poner_meta(viejo, "fecha_base", "2026-12-05 08:00:00")
  poner_nacional(viejo, "N-0001", "puntaje", "5 - Optimizado")
  poner_nacional(viejo, "N-0001", "operacion", "1 - Sobrescribir")
  out <- withr::local_tempfile(fileext = ".xlsx")
  sim <- consolidar_respuestas(medio, viejo, out, fecha = as.POSIXct("2026-12-06 18:00:00"),
                               def = def, simular = TRUE)
  expect_false(file.exists(out))
  expect_equal(sim$en_conflicto, 1L)
  expect_equal(sim$conflictos$campo, "operacion")

  r <- consolidar_respuestas(medio, viejo, out, fecha = as.POSIXct("2026-12-06 18:00:00"), def = def)
  l <- leer_libro_respuestas(out, def_ejemplo())
  expect_equal(l$respuestas$puntaje_texto[l$respuestas$id_pregunta == "N-0001"], "3 - Definido")
  expect_equal(r$en_conflicto, 1L)
  conf <- celdas_hoja(openxlsx2::wb_load(out), "Conflictos")
  expect_equal(conf[2, 8], "2026-12-06 18:00:00")
})

test_that("una versión en blanco detiene la consolidación", {
  base <- libro_base()
  poner_meta(base, "version", "")
  carga <- copia_libro(base)
  con_editor(carga, "Ana Ruiz")
  out <- withr::local_tempfile(fileext = ".xlsx")
  expect_error(consolidar_respuestas(base, carga, out, def = def_ejemplo()), "no tiene versión")
})
