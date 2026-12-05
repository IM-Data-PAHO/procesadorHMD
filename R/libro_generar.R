COLORES_LIBRO <- c(
  editable = "FFFFF2CC", calculada = "FFE7E6E6", encabezado_tabla = "FFD0E0E3",
  componente = "FFB4C6E7", subcomponente = "FFD9D2E9", establecimiento = "FFC9DFE3",
  alerta = "FFFFC7CE"
)

#' Generate an answer workbook
#'
#' Builds the workbook that Monitoreo teams fill in, following the layout in
#' `inst/esquema/layout.yaml`: instructions, metadata, one sheet per territory,
#' new questions, glossary and upload log.
#'
#' Territory sheets come from the adaptation's territory list: one
#' subnational sheet per listed unit, and one local sheet per unit with a
#' block for each of its listed facilities plus `bloques_libres` blank blocks.
#' Without a list (the golden copy template), each level gets one template
#' sheet and the local template gets `bloques_plantilla` blank blocks.
#'
#' Each question row has an adaptation row below it. Questions and
#' descriptors keep their bold; the question cell carries a note with the
#' definitions of the glossary terms found in the question or its descriptors.
#' Sheets are protected without a password; yellow cells are editable and
#' AutoFilter stays available.
#'
#' @param def An `hmd_definicion` object.
#' @param archivo Destination `.xlsx` path.
#' Changed questions are written on the adaptation row under the question.
#' The score stays on the question row. New questions are written at the top
#' of the "Preguntas nuevas" sheet, and glossary substitutions replace the
#' term in the "Glosario" sheet. The base definition is not modified.
#'
#' @param adaptacion An `hmd_adaptacion` object, or `NULL` for the golden copy.
#' @param bloques_plantilla Blank facility blocks in the local template.
#' @param bloques_libres Blank facility blocks added after the listed ones.
#' @param fecha Generation date written in the metadata.
#' @return `archivo`, invisibly.
#' @export
generar_libro_respuestas <- function(def, archivo, adaptacion = NULL, bloques_plantilla = 5L,
                                     bloques_libres = 2L, fecha = Sys.Date()) {
  stopifnot(inherits(def, "hmd_definicion"))
  if (is.null(adaptacion)) adaptacion <- nueva_adaptacion()
  stopifnot(inherits(adaptacion, "hmd_adaptacion"))
  validar_adaptacion(adaptacion, def)
  tr <- adaptacion$territorios
  lay <- layout_libro()

  wb <- openxlsx2::wb_workbook(creator = "procesadorHMD")
  wb$set_base_font(font_size = TAMANO_BASE, font_name = FUENTE_BASE)
  wb$add_dxfs_style(name = "alerta", bg_fill = openxlsx2::wb_color(COLORES_LIBRO[["alerta"]]))

  libro_instrucciones(wb, lay)
  libro_metadatos(wb, lay, def, adaptacion, fecha)

  notas <- notas_glosario(def)
  nombres <- character()
  nombre_hoja <- function(x) {
    x <- substr(gsub("[\\[\\]:*?/\\\\]", "-", x, perl = TRUE), 1, 31)
    base <- x
    k <- 1L
    while (x %in% nombres) {
      k <- k + 1L
      x <- paste0(substr(base, 1, 27), " (", k, ")")
    }
    nombres <<- c(nombres, x)
    x
  }
  pais <- adaptacion$pais
  libro_hoja_territorio(wb, lay, def, "nacional", nombre_hoja("Nacional"), notas, adaptacion,
                        list(codigo_territorio = pais, nombre_territorio = adaptacion$nombre_pais))
  sub <- tr[tr$nivel == "subnacional", , drop = FALSE]
  if (!nrow(sub)) {
    libro_hoja_territorio(wb, lay, def, "subnacional", nombre_hoja("Subnacional - plantilla"), notas, adaptacion, list())
    libro_hoja_territorio(wb, lay, def, "local", nombre_hoja("Local - plantilla"), notas, adaptacion, list(),
                          establecimientos = normalizar_tabla(NULL, "territorios"), bloques_libres = bloques_plantilla)
  } else {
    for (i in seq_len(nrow(sub))) {
      libro_hoja_territorio(wb, lay, def, "subnacional", nombre_hoja(paste("Subnacional", sub$codigo[i])), notas, adaptacion,
                            list(codigo_territorio = sub$codigo[i], nombre_territorio = sub$nombre[i]))
    }
    for (i in seq_len(nrow(sub))) {
      est <- tr[tr$nivel == "local" & tr$codigo_superior == sub$codigo[i], , drop = FALSE]
      libro_hoja_territorio(wb, lay, def, "local", nombre_hoja(paste("Local", sub$codigo[i])), notas, adaptacion,
                            list(codigo_territorio = sub$codigo[i], nombre_territorio = sub$nombre[i]),
                            establecimientos = est, bloques_libres = bloques_libres)
    }
  }

  libro_preguntas_nuevas(wb, lay, def, adaptacion$preguntas_nuevas)
  libro_glosario(wb, lay, def, adaptacion$glosario)
  libro_registro_cargas(wb, lay)

  dir.create(dirname(archivo), recursive = TRUE, showWarnings = FALSE)
  wb$save(archivo)
  invisible(archivo)
}

#' Generate the vanilla workbook and one workbook per adaptation
#'
#' Calls [generar_libro_respuestas()] once without an adaptation and once for
#' each element of `adaptaciones`. Each adaptation produces its own file.
#'
#' @param def An `hmd_definicion` object.
#' @param directorio Folder for the workbooks. Created if needed.
#' @param adaptaciones List of `hmd_adaptacion` objects.
#' @param fecha Generation date, also used in the file names.
#' @param bloques_plantilla,bloques_libres Passed to [generar_libro_respuestas()].
#' @return The paths of the written files, invisibly. The vanilla workbook is first.
#' @export
generar_libros_respuestas <- function(def, directorio, adaptaciones = list(), fecha = Sys.Date(),
                                      bloques_plantilla = 5L, bloques_libres = 2L) {
  dir.create(directorio, recursive = TRUE, showWarnings = FALSE)
  sufijo <- format(as.Date(fecha), "%Y%m%d")
  ruta <- function(nombre) file.path(directorio, paste0(nombre, " ", sufijo, ".xlsx"))
  archivos <- generar_libro_respuestas(def, ruta("HMD-PAI V4 - Libro de respuestas (plantilla)"),
                                       fecha = fecha, bloques_plantilla = bloques_plantilla)
  for (a in adaptaciones) {
    stopifnot(inherits(a, "hmd_adaptacion"))
    archivos <- c(archivos, generar_libro_respuestas(
      def, ruta(paste("HMD-PAI V4 - Libro de respuestas", a$pais)), adaptacion = a,
      fecha = fecha, bloques_libres = bloques_libres, bloques_plantilla = bloques_plantilla))
  }
  invisible(archivos)
}

#' Rows of one level's question table
#'
#' Walks the level's questions in order and inserts a title row whenever the
#' component or the subcomponent changes, and an adaptation row after each
#' question. Values are plain fields of the layout's table columns.
#'
#' @param def An `hmd_definicion` object.
#' @param nivel Level.
#' @param lay Workbook layout.
#' @param adaptadas Changed-question table of the adaptation. Matching rows
#'   are written on the adaptation row; other adaptation rows stay empty.
#' @return Data frame with one column per layout column plus `clase`
#'   (`"componente"`, `"subcomponente"`, `"pregunta"` or `"adaptacion"`).
#' @keywords internal
#' @noRd
filas_tabla_nivel <- function(def, nivel, lay, adaptadas) {
  campos <- tabla_layout(lay$territorio$columnas)$campo
  p <- def$preguntas[def$preguntas$nivel == nivel, , drop = FALSE]
  p$no <- numeracion_visible(p)
  nombre_comp <- stats::setNames(def$componentes$nombre, def$componentes$codigo)
  nombre_sc <- stats::setNames(def$subcomponentes$nombre, def$subcomponentes$codigo)
  tipos <- lay$tipos_fila
  filas <- list()
  fila <- function(clase, ...) {
    v <- stats::setNames(as.list(rep("", length(campos))), campos)
    extra <- list(...)
    v[names(extra)] <- extra
    filas[[length(filas) + 1]] <<- c(v, clase = clase)
  }
  comp <- NA_character_
  sc <- NA_character_
  for (i in seq_len(nrow(p))) {
    if (!identical(p$componente[i], comp)) {
      comp <- p$componente[i]
      sc <- NA_character_
      if (nzchar(comp)) {
        fila("componente", tipo_fila = tipos$encabezado, componente = comp,
             pregunta = paste0(comp, " — ", nombre_comp[[comp]] %||% ""))
      }
    }
    if (!identical(p$subcomponente[i], sc)) {
      sc <- p$subcomponente[i]
      if (nzchar(sc)) {
        nombre <- nombre_sc[[sc]] %||% ""
        fila("subcomponente", tipo_fila = tipos$encabezado, componente = comp, subcomponente = sc,
             pregunta = if (nzchar(nombre)) nombre else sc)
      }
    }
    fila("pregunta", id_pregunta = p$id[i], tipo_fila = tipos$pregunta, no = as.character(p$no[i]),
         componente = p$componente[i], subcomponente = p$subcomponente[i], pregunta = p$pregunta[i],
         nivel_1 = p$nivel_1[i], nivel_2 = p$nivel_2[i], nivel_3 = p$nivel_3[i], nivel_4 = p$nivel_4[i],
         nivel_5 = p$nivel_5[i], evidencia_sugerida = p$evidencia_sugerida[i],
         documentos_referencia = p$documentos_referencia[i])
    k <- match(p$id[i], adaptadas$id_pregunta)
    ad <- if (is.na(k)) list() else as.list(adaptadas[k, CAMPOS_TEXTO_PREGUNTA])
    fila("adaptacion", id_pregunta = p$id[i], tipo_fila = tipos$adaptacion_vacia,
         pregunta = ad$pregunta %||% "", nivel_1 = ad$nivel_1 %||% "", nivel_2 = ad$nivel_2 %||% "",
         nivel_3 = ad$nivel_3 %||% "", nivel_4 = ad$nivel_4 %||% "", nivel_5 = ad$nivel_5 %||% "",
         motivo = if (is.na(k)) "" else adaptadas$motivo[k])
  }
  if (!length(filas)) {
    return(as.data.frame(stats::setNames(rep(list(character()), length(campos) + 1), c(campos, "clase"))))
  }
  texto <- function(x) if (is.null(x) || !length(x) || all(is.na(x))) "" else paste(as.character(unlist(x)), collapse = "\n")
  columnas <- lapply(c(campos, "clase"), function(campo) vapply(filas, function(x) texto(x[[campo]]), character(1)))
  as.data.frame(stats::setNames(columnas, c(campos, "clase")), stringsAsFactors = FALSE)
}

#' Glossary notes for each question
#'
#' Finds the glossary terms and variants that appear in each question's text
#' or descriptors (whole words, ignoring case and bold markers) and builds a
#' note with their definitions, one paragraph per term.
#'
#' @param def An `hmd_definicion` object.
#' @return Named character vector: question ID to note text, only questions
#'   with at least one term.
#' @keywords internal
#' @noRd
notas_glosario <- function(def) {
  g <- def$glosario
  if (!nrow(g) || !nrow(def$preguntas)) return(character())
  escapar <- function(x) gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", x)
  patrones <- vapply(seq_len(nrow(g)), function(i) {
    formas <- c(g$termino[i], g$variantes[[i]])
    formas <- formas[nzchar(formas)]
    paste0("(*UCP)(?i)(?<!\\w)(", paste(escapar(formas), collapse = "|"), ")(?!\\w)")
  }, character(1))
  p <- def$preguntas
  texto <- quitar_marcas(do.call(paste, c(unname(as.list(p[CAMPOS_TEXTO_PREGUNTA])), sep = "\n")))
  notas <- vapply(texto, function(t) {
    hay <- vapply(patrones, grepl, logical(1), x = t, perl = TRUE)
    if (!any(hay)) return("")
    paste0(g$termino[hay], ": ", g$definicion[hay], collapse = "\n\n")
  }, character(1), USE.NAMES = FALSE)
  stats::setNames(notas, p$id)[nzchar(notas)]
}

#' Write one territory sheet
#'
#' Writes the header block, the warning line, the table header and the
#' level's rows. On local sheets the rows are repeated once per facility block,
#' each block starting with the facility header rows. Then applies colors,
#' editable cells, dropdowns, the adaptation-row formula, glossary notes,
#' row heights, AutoFilter and protection.
#'
#' @param wb Workbook being built.
#' @param lay Workbook layout.
#' @param def An `hmd_definicion` object.
#' @param nivel Level of the sheet.
#' @param hoja Sheet name.
#' @param notas Result of `notas_glosario()`.
#' @param encabezado Named list of header values (`codigo_territorio`,
#'   `nombre_territorio`).
#' @param establecimientos Listed facilities for a local sheet.
#' @param bloques_libres Blank facility blocks after the listed ones.
#' @keywords internal
#' @noRd
libro_hoja_territorio <- function(wb, lay, def, nivel, hoja, notas, adaptacion, encabezado,
                                  establecimientos = NULL, bloques_libres = 0L) {
  lt <- lay$territorio
  cols <- tabla_layout(lt$columnas)
  campos <- cols$campo
  n_cols <- length(campos)
  col <- function(campo) match(campo, campos)
  tipos <- lay$tipos_fila
  base <- filas_tabla_nivel(def, nivel, lay, adaptacion$preguntas)

  if (nivel == "local") {
    est <- establecimientos
    n_bloques <- nrow(est) + bloques_libres
    campos_est <- tabla_layout(lt$establecimiento)
    de_lista <- c(codigo_territorio = "codigo", nombre_territorio = "nombre", tipo_territorio = "tipo")
    bloques <- lapply(seq_len(n_bloques), function(b) {
      valores <- vapply(campos_est$campo, function(campo) {
        if (b > nrow(est) || !campo %in% names(de_lista)) return("")
        est[[de_lista[[campo]]]][b]
      }, character(1))
      cab <- as.data.frame(stats::setNames(rep(list(rep("", nrow(campos_est))), n_cols), campos))
      cab$tipo_fila <- tipos$establecimiento
      cab[[campos[lt$col_etiqueta]]] <- campos_est$etiqueta
      cab[[campos[lt$col_valor]]] <- unname(valores)
      cab$clase <- "establecimiento"
      cab$campo_establecimiento <- campos_est$campo
      base$campo_establecimiento <- rep("", nrow(base))
      rbind(cab, base)
    })
    tabla <- do.call(rbind, bloques)
  } else {
    tabla <- base
  }
  fila0 <- lt$fila_encabezado_tabla
  filas <- fila0 + seq_len(nrow(tabla))
  clase <- tabla$clase
  datos <- tabla[campos]
  plano <- lapply(datos, quitar_marcas)
  for (campo in c("pregunta", CAMPOS_DESCRIPTORES)) datos[[campo]] <- marcado_a_texto_rico(datos[[campo]])
  names(datos) <- cols$etiqueta

  wb$add_worksheet(hoja)
  titulo <- paste0("HMD-PAI V4 — Nivel ", nivel)
  wb$add_data(hoja, titulo, dims = openxlsx2::wb_dims(lt$fila_titulo, 1), col_names = FALSE)
  wb$add_font(hoja, dims = openxlsx2::wb_dims(lt$fila_titulo, 1), bold = TRUE, size = 14, name = FUENTE_BASE)
  cab <- tabla_layout(lt$encabezado)
  cab <- cab[vapply(cab$niveles, function(n) !length(n) || nivel %in% n, logical(1)), ]
  valores <- vapply(cab$campo, function(campo) {
    if (campo == "nivel") nivel else as.character(encabezado[[campo]] %||% "")
  }, character(1))
  for (i in seq_len(nrow(cab))) {
    wb$add_data(hoja, cab$etiqueta[i], dims = openxlsx2::wb_dims(cab$fila[i], lt$col_etiqueta), col_names = FALSE)
    wb$add_data(hoja, valores[i], dims = openxlsx2::wb_dims(cab$fila[i], lt$col_valor), col_names = FALSE)
  }
  wb$add_font(hoja, dims = openxlsx2::wb_dims(rows = cab$fila, cols = lt$col_etiqueta), bold = TRUE,
              size = TAMANO_BASE, name = FUENTE_BASE)
  ed <- cab$fila[cab$editable]
  wb$add_fill(hoja, dims = openxlsx2::wb_dims(rows = ed, cols = lt$col_valor), color = openxlsx2::wb_color(COLORES_LIBRO[["editable"]]))
  wb$add_cell_style(hoja, dims = openxlsx2::wb_dims(rows = ed, cols = lt$col_valor), locked = FALSE)
  if ("riesgo" %in% cab$campo) {
    agregar_lista(wb, hoja, cab$fila[cab$campo == "riesgo"], lt$col_valor, lay$listas$riesgo)
  }
  aviso <- paste("Esta hoja está configurada para funcionar con la estructura dada, y el procesamiento",
                 "de resultados depende de ella. No inserte, agrupe ni elimine filas o columnas.",
                 "Para proponer preguntas nuevas use la hoja «Preguntas nuevas».")
  wb$add_data(hoja, aviso, dims = openxlsx2::wb_dims(lt$fila_aviso, 1), col_names = FALSE)
  wb$add_font(hoja, dims = openxlsx2::wb_dims(lt$fila_aviso, 1), italic = TRUE, size = TAMANO_BASE, name = FUENTE_BASE)

  if (!nrow(datos)) datos[1, ] <- ""
  wb$add_data(hoja, datos, start_row = fila0, na.strings = "")
  wb$set_col_widths(hoja, cols = seq_len(n_cols), widths = cols$ancho)
  todo <- openxlsx2::wb_dims(rows = c(fila0, filas), cols = seq_len(n_cols))
  wb$add_cell_style(hoja, dims = todo, wrap_text = TRUE, vertical = "top")
  wb$add_fill(hoja, dims = openxlsx2::wb_dims(rows = fila0, cols = seq_len(n_cols)),
              color = openxlsx2::wb_color(COLORES_LIBRO[["encabezado_tabla"]]))
  wb$add_font(hoja, dims = openxlsx2::wb_dims(rows = fila0, cols = seq_len(n_cols)), bold = TRUE,
              size = TAMANO_BASE, name = FUENTE_BASE)

  pintar <- function(sel, columnas, color, editable = FALSE) {
    if (!any(sel) || !length(columnas)) return(invisible())
    d <- openxlsx2::wb_dims(rows = filas[sel], cols = columnas)
    wb$add_fill(hoja, dims = d, color = openxlsx2::wb_color(COLORES_LIBRO[[color]]))
    if (editable) wb$add_cell_style(hoja, dims = d, locked = FALSE)
  }
  es_p <- clase == "pregunta"
  es_a <- clase == "adaptacion"
  pintar(clase == "componente", seq_len(n_cols), "componente")
  pintar(clase == "subcomponente", seq_len(n_cols), "subcomponente")
  pintar(clase == "establecimiento", seq_len(n_cols), "establecimiento")
  pintar(clase == "establecimiento", lt$col_valor, "editable", editable = TRUE)
  pintar(es_p | es_a, which(cols$llena == "generador" & !cols$campo %in% c("pregunta", CAMPOS_DESCRIPTORES)), "calculada")
  pintar(es_p, which(cols$llena == "equipo"), "editable", editable = TRUE)
  pintar(es_a, which(cols$adaptable), "editable", editable = TRUE)
  if (any(clase %in% c("componente", "establecimiento"))) {
    wb$add_font(hoja, dims = openxlsx2::wb_dims(rows = filas[clase %in% c("componente", "establecimiento")],
                                                cols = seq_len(n_cols)),
                bold = TRUE, size = TAMANO_BASE, name = FUENTE_BASE)
  }

  if (any(es_p)) {
    for (campo in cols$campo[nzchar(cols$lista)]) {
      lista <- lay$listas[[cols$lista[cols$campo == campo]]]
      agregar_lista(wb, hoja, filas[es_p], col(campo), lista)
    }
  }
  if (any(clase == "establecimiento")) {
    filas_riesgo <- filas[clase == "establecimiento" & tabla$campo_establecimiento == "riesgo"]
    agregar_lista(wb, hoja, filas_riesgo, lt$col_valor, lay$listas$riesgo)
  }

  letra <- function(campo) openxlsx2::int2col(col(campo))
  adaptables <- cols$campo[cols$adaptable]
  for (r in filas[es_a]) {
    rangos <- paste0(letra(adaptables), r, collapse = ",")
    formula <- sprintf('IF(COUNTA(%s)>0,"%s","%s")', rangos, tipos$adaptacion_con_contenido, tipos$adaptacion_vacia)
    wb$add_formula(hoja, x = formula, dims = paste0(letra("tipo_fila"), r))
  }

  con_nota <- es_p & tabla$id_pregunta %in% names(notas)
  for (j in which(con_nota)) {
    wb$add_comment(hoja, dims = paste0(letra("pregunta"), filas[j]),
                   comment = openxlsx2::wb_comment(notas[[tabla$id_pregunta[j]]], author = "Glosario",
                                                   width = 5, height = 10))
  }

  wb$set_row_heights(hoja, rows = filas, heights = altos_fila(plano, cols$ancho))
  wb$freeze_pane(hoja, first_active_row = fila0 + 1L)
  wb$add_filter(hoja, rows = fila0, cols = seq_len(n_cols))
  proteger_hoja(wb, hoja)
  invisible(wb)
}

#' Formula value of a list validation
#'
#' @param valores Character vector of list items.
#' @return The items joined with commas and wrapped in quotes, as Excel
#'   expects for an inline list.
#' @keywords internal
#' @noRd
lista_validacion <- function(valores) paste0('"', paste(unlist(valores), collapse = ","), '"')

#' Add a dropdown list to some rows of one column
#'
#' Consecutive rows are merged into one range. The ranges of a data
#' validation go in one `sqref` attribute separated by spaces: Excel rejects
#' the whole sheet when they are separated by commas.
#'
#' @param wb Workbook being built.
#' @param hoja Sheet name.
#' @param filas Row numbers.
#' @param col Column number.
#' @param valores List items.
#' @keywords internal
#' @noRd
agregar_lista <- function(wb, hoja, filas, col, valores) {
  filas <- sort(unique(filas))
  if (!length(filas)) return(invisible(wb))
  tramo <- cumsum(c(TRUE, diff(filas) != 1))
  letra <- openxlsx2::int2col(col)
  rangos <- vapply(split(filas, tramo), function(f) {
    if (length(f) == 1) paste0(letra, f) else paste0(letra, min(f), ":", letra, max(f))
  }, character(1))
  wb$add_data_validation(hoja, dims = paste(rangos, collapse = " "), type = "list",
                         value = lista_validacion(valores))
  invisible(wb)
}

#' Protect a sheet without a password
#'
#' Locked cells cannot be edited; AutoFilter, row heights and column widths
#' stay available.
#'
#' @param wb Workbook being built.
#' @param hoja Sheet name.
#' @keywords internal
#' @noRd
proteger_hoja <- function(wb, hoja) {
  wb$protect_worksheet(hoja, properties = c(autoFilter = FALSE, formatRows = FALSE, formatColumns = FALSE))
}

#' Write the "Instrucciones" sheet
#'
#' @param wb Workbook being built.
#' @param lay Workbook layout.
#' @keywords internal
#' @noRd
libro_instrucciones <- function(wb, lay) {
  h <- lay$hojas_fijas
  lineas <- c(
    "Libro de respuestas de la Herramienta de Monitoreo (HMD-PAI V4)",
    "",
    paste0("«", h$metadatos, "»: datos del libro. Escriba su nombre o correo en EDITOR antes de cargar el libro; sin EDITOR la carga se rechaza. Agregue a la lista de territorios cualquier territorio o establecimiento que se incorpore durante el Monitoreo."),
    "Hojas de territorio (Nacional, Subnacional, Local): cada hoja describe su territorio en el encabezado. Complete el código, el nombre, la fecha de aplicación y el equipo.",
    "Para agregar un territorio subnacional, copie una hoja subnacional y edite su encabezado. En las hojas locales, use un bloque de establecimiento libre y complete su código, nombre y tipo.",
    "Las celdas amarillas son editables; las grises las llena el sistema. No inserte, agrupe ni elimine filas o columnas.",
    "Puntaje: elija un valor de la lista. 0 = No aplicable; dejar vacío = sin respuesta. Si marca la pregunta como «2 - Excluida», escriba el motivo.",
    "Fila de adaptación (debajo de cada pregunta): escriba ahí la pregunta o los descriptores adaptados y el motivo. El texto original no se modifica. Las adaptaciones quedan pendientes de aprobación.",
    "Use el Autofiltro de la columna «Tipo de fila» para ocultar las filas de adaptación vacías.",
    "Operación de carga: déjela vacía para cargar normalmente. «1 - Sobrescribir» reemplaza la respuesta guardada; «2 - Borrar» la elimina (la fila debe estar vacía).",
    paste0("«", h$preguntas_nuevas, "»: proponga preguntas nuevas o que reemplacen a otras. Quedan pendientes de aprobación."),
    paste0("«", h$glosario, "»: definiciones de términos. Las preguntas con términos del glosario tienen una nota con sus definiciones."),
    paste0("«", h$registro_cargas, "»: lo completa el sistema en cada consolidación.")
  )
  hoja <- h$instrucciones
  wb$add_worksheet(hoja)
  wb$add_data(hoja, data.frame(x = lineas), col_names = FALSE)
  wb$set_col_widths(hoja, cols = 1, widths = 130)
  wb$add_cell_style(hoja, dims = openxlsx2::wb_dims(rows = seq_along(lineas), cols = 1), wrap_text = TRUE, vertical = "top")
  wb$add_font(hoja, dims = "A1", bold = TRUE, size = 14, name = FUENTE_BASE)
  wb$set_row_heights(hoja, rows = seq_along(lineas), heights = altos_fila(list(lineas), 130))
  proteger_hoja(wb, hoja)
  invisible(wb)
}

#' Write the "Metadatos" sheet
#'
#' Field labels and values at the layout rows, editable fields in yellow,
#' EDITOR in red while empty, and the territory list with blank rows for
#' additions.
#'
#' @param wb Workbook being built.
#' @param lay Workbook layout.
#' @param def An `hmd_definicion` object.
#' @param adaptacion An `hmd_adaptacion` object.
#' @param fecha Generation date.
#' @keywords internal
#' @noRd
libro_metadatos <- function(wb, lay, def, adaptacion, fecha) {
  lm <- lay$metadatos
  hoja <- lay$hojas_fijas$metadatos
  campos <- tabla_layout(lm$campos)
  pais <- adaptacion$pais
  valores <- c(
    pais = pais, nombre_pais = adaptacion$nombre_pais,
    id_monitoreo = if (nzchar(pais)) paste0(pais, "-", format(as.Date(fecha), "%Y"), "-01") else "",
    version = def$version$id, id_adaptacion = adaptacion$id, idioma = idioma_fuente(def),
    fecha_generacion = format(as.Date(fecha))
  )
  wb$add_worksheet(hoja)
  titulo <- openxlsx2::wb_dims(lm$fila_titulo, 1)
  wb$add_data(hoja, "HMD-PAI V4 — Metadatos del libro", dims = titulo, col_names = FALSE)
  wb$add_font(hoja, dims = titulo, bold = TRUE, size = 14, name = FUENTE_BASE)
  for (i in seq_len(nrow(campos))) {
    valor <- if (campos$campo[i] %in% names(valores)) valores[[campos$campo[i]]] else ""
    wb$add_data(hoja, campos$etiqueta[i], dims = openxlsx2::wb_dims(campos$fila[i], lm$col_etiqueta), col_names = FALSE)
    wb$add_data(hoja, valor, dims = openxlsx2::wb_dims(campos$fila[i], lm$col_valor), col_names = FALSE)
  }
  wb$add_font(hoja, dims = openxlsx2::wb_dims(rows = campos$fila, cols = lm$col_etiqueta), bold = TRUE,
              size = TAMANO_BASE, name = FUENTE_BASE)
  fijos <- campos$fila[!campos$editable]
  wb$add_fill(hoja, dims = openxlsx2::wb_dims(rows = fijos, cols = lm$col_valor), color = openxlsx2::wb_color(COLORES_LIBRO[["calculada"]]))
  ed <- campos$fila[campos$editable]
  wb$add_fill(hoja, dims = openxlsx2::wb_dims(rows = ed, cols = lm$col_valor), color = openxlsx2::wb_color(COLORES_LIBRO[["editable"]]))
  wb$add_cell_style(hoja, dims = openxlsx2::wb_dims(rows = ed, cols = lm$col_valor), locked = FALSE)
  for (f in campos$fila[campos$obligatorio]) {
    celda <- openxlsx2::wb_dims(f, lm$col_valor)
    wb$add_conditional_formatting(hoja, dims = celda, rule = sprintf("LEN(TRIM(%s))=0", celda), style = "alerta")
    wb$add_data(hoja, "Obligatorio para cargar el libro.", dims = openxlsx2::wb_dims(f, lm$col_valor + 1L), col_names = FALSE)
  }

  lt <- lm$territorios
  ct <- tabla_layout(lt$columnas)
  tr <- adaptacion$territorios
  wb$add_data(hoja, "Territorios del Monitoreo", dims = openxlsx2::wb_dims(lt$fila_titulo, 1), col_names = FALSE)
  wb$add_font(hoja, dims = openxlsx2::wb_dims(lt$fila_titulo, 1), bold = TRUE, size = 12, name = FUENTE_BASE)
  datos <- as.data.frame(lapply(ct$campo, function(campo) c(tr[[campo]], rep("", lt$filas_libres))))
  names(datos) <- ct$etiqueta
  wb$add_data(hoja, datos, start_row = lt$fila_encabezado, na.strings = "")
  n <- nrow(datos)
  enc <- openxlsx2::wb_dims(rows = lt$fila_encabezado, cols = seq_len(nrow(ct)))
  wb$add_font(hoja, dims = enc, bold = TRUE, size = TAMANO_BASE, name = FUENTE_BASE)
  wb$add_fill(hoja, dims = enc, color = openxlsx2::wb_color(COLORES_LIBRO[["encabezado_tabla"]]))
  cuerpo <- openxlsx2::wb_dims(rows = lt$fila_encabezado + seq_len(n), cols = seq_len(nrow(ct)))
  wb$add_fill(hoja, dims = cuerpo, color = openxlsx2::wb_color(COLORES_LIBRO[["editable"]]))
  wb$add_cell_style(hoja, dims = cuerpo, locked = FALSE)
  agregar_lista(wb, hoja, lt$fila_encabezado + seq_len(n), match("nivel", ct$campo), lay$listas$nivel_territorio)
  anchos_campos <- c(32, 40, rep(0, nrow(ct)))[seq_len(nrow(ct))]
  wb$set_col_widths(hoja, cols = seq_len(nrow(ct)), widths = pmax(anchos_campos, ct$ancho))
  proteger_hoja(wb, hoja)
  invisible(wb)
}

#' Write the "Preguntas nuevas" sheet
#'
#' A table with the adaptation's new questions first, then blank editable
#' rows, and dropdowns for level, component and score.
#'
#' @param wb Workbook being built.
#' @param lay Workbook layout.
#' @param def An `hmd_definicion` object.
#' @param nuevas New-question table of the adaptation.
#' @keywords internal
#' @noRd
libro_preguntas_nuevas <- function(wb, lay, def, nuevas) {
  lp <- lay$preguntas_nuevas
  hoja <- lay$hojas_fijas$preguntas_nuevas
  cols <- tabla_layout(lp$columnas)
  wb$add_worksheet(hoja)
  wb$add_data(hoja, "Preguntas nuevas propuestas durante el Monitoreo", dims = "A1", col_names = FALSE)
  wb$add_font(hoja, dims = "A1", bold = TRUE, size = 14, name = FUENTE_BASE)
  n_filas <- max(lp$filas_libres, nrow(nuevas))
  datos <- as.data.frame(stats::setNames(rep(list(rep("", n_filas)), nrow(cols)), cols$etiqueta), check.names = FALSE)
  if (nrow(nuevas)) {
    for (campo in cols$campo) {
      origen <- if (campo == "id_temporal") "id" else campo
      if (!origen %in% names(nuevas)) next
      datos[[cols$etiqueta[cols$campo == campo]]][seq_len(nrow(nuevas))] <- nuevas[[origen]]
    }
  }
  wb$add_data(hoja, datos, start_row = lp$fila_encabezado, na.strings = "")
  filas <- lp$fila_encabezado + seq_len(n_filas)
  enc <- openxlsx2::wb_dims(rows = lp$fila_encabezado, cols = seq_len(nrow(cols)))
  wb$add_font(hoja, dims = enc, bold = TRUE, size = TAMANO_BASE, name = FUENTE_BASE)
  wb$add_fill(hoja, dims = enc, color = openxlsx2::wb_color(COLORES_LIBRO[["encabezado_tabla"]]))
  cuerpo <- openxlsx2::wb_dims(rows = filas, cols = seq_len(nrow(cols)))
  wb$add_fill(hoja, dims = cuerpo, color = openxlsx2::wb_color(COLORES_LIBRO[["editable"]]))
  wb$add_cell_style(hoja, dims = cuerpo, locked = FALSE, wrap_text = TRUE, vertical = "top")
  listas <- list(nivel = NIVELES, componente = def$componentes$codigo, puntaje = lay$listas$puntaje)
  for (campo in names(listas)) {
    if (!length(listas[[campo]]) || !campo %in% cols$campo) next
    agregar_lista(wb, hoja, filas, match(campo, cols$campo), listas[[campo]])
  }
  wb$set_col_widths(hoja, cols = seq_len(nrow(cols)), widths = cols$ancho)
  wb$freeze_pane(hoja, first_active_row = lp$fila_encabezado + 1L)
  proteger_hoja(wb, hoja)
  invisible(wb)
}

#' Write the "Glosario" sheet
#'
#' One row per term, sorted alphabetically ignoring case and accents.
#'
#' @param wb Workbook being built.
#' @param lay Workbook layout.
#' @param def An `hmd_definicion` object.
#' @keywords internal
#' @noRd
libro_glosario <- function(wb, lay, def, sustituciones) {
  lg <- lay$glosario
  hoja <- lay$hojas_fijas$glosario
  cols <- tabla_layout(lg$columnas)
  g <- glosario_adaptado(def, sustituciones)
  clave <- tolower(chartr("áéíóúüñÁÉÍÓÚÜÑ", "aeiouunAEIOUUN", g$termino))
  g <- g[order(clave, method = "radix"), , drop = FALSE]
  datos <- as.data.frame(lapply(cols$campo, function(campo) {
    if (campo == "variantes") unir_lista(g$variantes) else g[[campo]]
  }), stringsAsFactors = FALSE)
  names(datos) <- cols$etiqueta
  if (!nrow(datos)) datos[1, ] <- ""
  wb$add_worksheet(hoja)
  wb$add_data(hoja, datos, start_row = lg$fila_encabezado, na.strings = "")
  enc <- openxlsx2::wb_dims(rows = lg$fila_encabezado, cols = seq_len(nrow(cols)))
  wb$add_font(hoja, dims = enc, bold = TRUE, size = TAMANO_BASE, name = FUENTE_BASE)
  wb$add_fill(hoja, dims = enc, color = openxlsx2::wb_color(COLORES_LIBRO[["encabezado_tabla"]]))
  filas <- lg$fila_encabezado + seq_len(nrow(datos))
  wb$add_cell_style(hoja, dims = openxlsx2::wb_dims(rows = filas, cols = seq_len(nrow(cols))), wrap_text = TRUE, vertical = "top")
  wb$set_col_widths(hoja, cols = seq_len(nrow(cols)), widths = cols$ancho)
  wb$set_row_heights(hoja, rows = filas, heights = altos_fila(lapply(datos, as.character), cols$ancho))
  wb$freeze_pane(hoja, first_active_row = lg$fila_encabezado + 1L)
  wb$add_filter(hoja, rows = lg$fila_encabezado, cols = seq_len(nrow(cols)))
  proteger_hoja(wb, hoja)
  invisible(wb)
}

#' Write the "Registro de cargas" sheet
#'
#' Only the header row; the dashboard adds one row per consolidation.
#'
#' @param wb Workbook being built.
#' @param lay Workbook layout.
#' @keywords internal
#' @noRd
libro_registro_cargas <- function(wb, lay) {
  lr <- lay$registro_cargas
  hoja <- lay$hojas_fijas$registro_cargas
  cols <- tabla_layout(lr$columnas)
  wb$add_worksheet(hoja)
  wb$add_data(hoja, as.data.frame(t(cols$etiqueta)), start_row = lr$fila_encabezado, col_names = FALSE)
  enc <- openxlsx2::wb_dims(rows = lr$fila_encabezado, cols = seq_len(nrow(cols)))
  wb$add_font(hoja, dims = enc, bold = TRUE, size = TAMANO_BASE, name = FUENTE_BASE)
  wb$add_fill(hoja, dims = enc, color = openxlsx2::wb_color(COLORES_LIBRO[["encabezado_tabla"]]))
  wb$set_col_widths(hoja, cols = seq_len(nrow(cols)), widths = cols$ancho)
  proteger_hoja(wb, hoja)
  invisible(wb)
}
