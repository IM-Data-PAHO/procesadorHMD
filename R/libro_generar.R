COLORES_LIBRO <- c(
  editable = "FFFFF2CC", calculada = "FFE7E6E6", encabezado_tabla = "FFD0E0E3",
  componente = "FFB4C6E7", subcomponente = "FFD9D2E9", establecimiento = "FFC9DFE3",
  alerta = "FFFFC7CE"
)
COLORES_REFERENCIA <- c(
  titulo = "FFD9D9D9", aviso = "FFE6E6E6", encabezado_tabla = "FFBFBFBF",
  componente = "FFB0B0B0", subcomponente = "FFC8C8C8", pregunta = "FFF2F2F2"
)

#' Generate an answer workbook
#'
#' Builds the workbook that Monitoreo teams fill in, following the layout in
#' `inst/esquema/layout.yaml`: instructions, metadata, one sheet per territory,
#' new questions, glossary, the upload log and the conflict sheet.
#'
#' Territory sheets come from the adaptation's territory list: one
#' subnational sheet per listed unit, and one local sheet per unit with a
#' block for each of its listed facilities plus `bloques_libres` blank blocks.
#' Without a list (the golden copy template), each level gets one template
#' sheet and the local template gets `bloques_plantilla` blank blocks.
#' `adaptacion = NULL` is the only way to write that vanilla workbook. An
#' adaptation object has to name `version_base`.
#'
#' Each question is one row. The cell shows the country's wording where that
#' field has an adaptation, and the original wording after substitutions
#' where it does not. Question text, the five descriptors and "Motivo de la
#' adaptación" are unlocked. "Motivo de exclusión" is the reason for leaving
#' a question out. Questions and descriptors keep their bold; the question
#' cell carries a note with the definitions of the glossary terms found in
#' the question or its descriptors. Three reference sheets repeat the
#' original texts, locked and in gray. The package does not read them.
#' Sheets are protected without a password; yellow cells are editable and
#' AutoFilter stays available.
#'
#' `aprobada` and `propuesta` wording is printed on the question row, with
#' its status in "Estado de adaptación". One `rechazada` entry stops the
#' workbook: the authors and the country team resolve it, and the authors
#' leave every entry `aprobada` or `propuesta`, before a workbook can be
#' generated. The score stays on the question row. New questions are written
#' at the top of the
#' "Preguntas nuevas" sheet, and glossary substitutions replace the term in
#' the "Glosario" sheet. The base definition is not modified.
#'
#' `respuestas` pre-fills the visit answers from a consolidated workbook.
#' Pass its path, or the list from `leer_libro_respuestas(archivo,
#' con_bitacora = TRUE)`. A list without `bitacora` stops. The Monitoreo id,
#' the base date, the number of visited units and the upload log are copied,
#' and `id_consolidacion_origen` becomes the consolidated workbook's
#' consolidation id. Adaptation wording and status come from `adaptacion`,
#' not from the consolidated workbook. A question or a territory that the
#' consolidated workbook has and the new workbook does not stops generation,
#' naming each one.
#'
#' @param def An `hmd_definicion` object.
#' @param archivo Destination `.xlsx` path.
#' @param adaptacion An `hmd_adaptacion` object, or `NULL` for the golden copy.
#' @param respuestas Optional consolidated workbook: a path, or the list
#'   returned by [leer_libro_respuestas()] with `con_bitacora = TRUE`.
#' @param bloques_plantilla Blank facility blocks in the local template.
#' @param bloques_libres Blank facility blocks added after the listed ones.
#' @param fecha Generation date written in the metadata.
#' @return `archivo`, invisibly.
#' @export
generar_libro_respuestas <- function(def, archivo, adaptacion = NULL, respuestas = NULL,
                                     bloques_plantilla = 5L, bloques_libres = 2L, fecha = Sys.Date()) {
  stopifnot(inherits(def, "hmd_definicion"))
  if (is.null(adaptacion)) {
    adaptacion <- nueva_adaptacion()
  } else {
    stopifnot(inherits(adaptacion, "hmd_adaptacion"))
    validar_adaptacion(adaptacion, def)
    exigir_sin_rechazadas(adaptacion)
  }
  tr <- adaptacion$territorios
  lay <- layout_libro()

  wb <- openxlsx2::wb_workbook(creator = "procesadorHMD")
  wb$set_base_font(font_size = TAMANO_BASE, font_name = FUENTE_BASE)
  wb$add_dxfs_style(name = "alerta", bg_fill = openxlsx2::wb_color(COLORES_LIBRO[["alerta"]]))

  libro_instrucciones(wb, lay)
  libro_metadatos(wb, lay, def, adaptacion, fecha)

  notas <- notas_glosario(def, glosario_adaptado(def, adaptacion$glosario),
                          preguntas_para_notas(def, adaptacion))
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
  adaptacion$preguntas <- adaptacion$preguntas[adaptacion$preguntas$estado %in% c("aprobada", "propuesta"), , drop = FALSE]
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
  libro_hojas_referencia(wb, lay, def)

  visibles <- function(df) df[df$estado %in% c("aprobada", "propuesta"), , drop = FALSE]
  libro_preguntas_nuevas(wb, lay, def, visibles(adaptacion$preguntas_nuevas))
  libro_glosario(wb, lay, def, adaptacion$glosario)
  libro_registro_cargas(wb, lay)
  libro_conflictos(wb, lay)
  if (!is.null(respuestas)) rellenar_libro(wb, lay, def, adaptacion, preparar_respuestas_base(respuestas, def, adaptacion))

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
#' component or the subcomponent changes. Each question is one row. Values are
#' plain fields of the layout's table columns.
#'
#' @param def An `hmd_definicion` object.
#' @param nivel Level.
#' @param lay Workbook layout.
#' @param adaptadas Changed-question table of the adaptation. A field the
#'   country rewrote replaces the original on that question's single row.
#' @return Data frame with one column per layout column plus `clase`
#'   (`"componente"`, `"subcomponente"` or `"pregunta"`).
#' @keywords internal
#' @noRd
filas_tabla_nivel <- function(def, nivel, lay, adaptadas, sustituciones = sustituciones_vacias()) {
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
        nombre <- aplicar_sustituciones(nombre_sc[[sc]] %||% "", nivel, sustituciones)
        fila("subcomponente", tipo_fila = tipos$encabezado, componente = comp, subcomponente = sc,
             pregunta = if (nzchar(nombre)) nombre else sc)
      }
    }
    k <- match(p$id[i], adaptadas$id_pregunta)
    ad <- if (is.na(k)) NULL else as.list(adaptadas[k, CAMPOS_TEXTO_PREGUNTA])
    visible <- function(campo) {
      propio <- if (is.null(ad)) "" else ad[[campo]] %||% ""
      if (nzchar(propio)) propio else aplicar_sustituciones(p[[campo]][i], nivel, sustituciones)
    }
    estado <- if (is.na(k)) "" else etiqueta_estado_adaptacion(adaptadas$estado[k])
    fila("pregunta", id_pregunta = p$id[i], tipo_fila = tipos$pregunta, no = as.character(p$no[i]),
         componente = p$componente[i], subcomponente = p$subcomponente[i],
         pregunta = visible("pregunta"),
         nivel_1 = visible("nivel_1"), nivel_2 = visible("nivel_2"), nivel_3 = visible("nivel_3"),
         nivel_4 = visible("nivel_4"), nivel_5 = visible("nivel_5"),
         evidencia_sugerida = p$evidencia_sugerida[i],
         documentos_referencia = p$documentos_referencia[i],
         motivo_adaptacion = if (is.na(k)) "" else adaptadas$motivo[k] %||% "",
         estado_adaptacion = if (is.na(estado)) "" else estado)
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
#' note with their definitions, one paragraph per term. `glosario` and
#' `preguntas` are the country's wording when an adaptation is in use.
#'
#' @param def An `hmd_definicion` object.
#' @param glosario Glossary table. Defaults to the base glossary.
#' @param preguntas Question table. Defaults to the base questions.
#' @return Named character vector: question ID to note text, only questions
#'   with at least one term.
#' @keywords internal
#' @noRd
notas_glosario <- function(def, glosario = NULL, preguntas = NULL) {
  g <- if (is.null(glosario)) def$glosario else glosario
  p <- if (is.null(preguntas)) def$preguntas else preguntas
  if (!nrow(g) || !nrow(p)) return(character())
  escapar <- function(x) gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", x)
  patrones <- vapply(seq_len(nrow(g)), function(i) {
    formas <- c(g$termino[i], g$variantes[[i]])
    formas <- formas[nzchar(formas)]
    if (!length(formas)) return("")
    paste0("(*UCP)(?i)(?<!\\w)(", paste(escapar(formas), collapse = "|"), ")(?!\\w)")
  }, character(1))
  texto <- quitar_marcas(do.call(paste, c(unname(as.list(p[CAMPOS_TEXTO_PREGUNTA])), sep = "\n")))
  notas <- vapply(texto, function(t) {
    hay <- nzchar(patrones) & vapply(patrones, function(patron) nzchar(patron) && grepl(patron, t, perl = TRUE), logical(1))
    if (!any(hay)) return("")
    paste0(g$termino[hay], ": ", g$definicion[hay], collapse = "\n\n")
  }, character(1), USE.NAMES = FALSE)
  stats::setNames(notas, p$id)[nzchar(notas)]
}

#' Question texts as printed, after the country's substitutions
#'
#' @param def An `hmd_definicion` object.
#' @param adaptacion An `hmd_adaptacion` object.
#' @return Question table.
#' @keywords internal
#' @noRd
preguntas_para_notas <- function(def, adaptacion) {
  p <- def$preguntas
  s <- adaptacion$sustituciones
  if (is.null(s) || !nrow(s)) return(p)
  for (campo in CAMPOS_TEXTO_PREGUNTA) {
    p[[campo]] <- vapply(seq_len(nrow(p)), function(i) {
      aplicar_sustituciones(p[[campo]][i], p$nivel[i], s)
    }, character(1))
  }
  p
}

#' Monitoreo id for a newly generated workbook
#'
#' A readable prefix plus a short hash. The hash includes the clock, so two
#' Monitoreos of the same country in the same year do not share an id.
#' Copying answers into a later workbook keeps the id it already has.
#'
#' @param pais Country code. Empty for the vanilla workbook.
#' @param fecha Generation date, used for the year.
#' @param version Tool version id.
#' @param adaptacion Adaptation id.
#' @return Character id, or `""` when there is no country.
#' @keywords internal
#' @noRd
id_monitoreo_nuevo <- function(pais, fecha, version, adaptacion) {
  if (!nzchar(pais %||% "")) return("")
  semilla <- paste(pais, version, adaptacion, format(Sys.time(), "%Y%m%d%H%M%OS6"), sep = "|")
  paste0(pais, "-", format(as.Date(fecha), "%Y"), "-", substr(digest::digest(semilla, serialize = FALSE), 1, 4))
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
  base <- filas_tabla_nivel(def, nivel, lay, adaptacion$preguntas, adaptacion$sustituciones)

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
  wb$add_fill(hoja, dims = openxlsx2::wb_dims(lt$fila_titulo, 1), color = openxlsx2::wb_color(COLORES_LIBRO[["calculada"]]))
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
  wb$add_fill(hoja, dims = openxlsx2::wb_dims(rows = cab$fila, cols = lt$col_etiqueta),
              color = openxlsx2::wb_color(COLORES_LIBRO[["calculada"]]))
  bloqueado <- cab$fila[!cab$editable]
  if (length(bloqueado)) {
    wb$add_fill(hoja, dims = openxlsx2::wb_dims(rows = bloqueado, cols = lt$col_valor),
                color = openxlsx2::wb_color(COLORES_LIBRO[["calculada"]]))
  }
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
  wb$add_fill(hoja, dims = openxlsx2::wb_dims(lt$fila_aviso, 1), color = openxlsx2::wb_color(COLORES_LIBRO[["calculada"]]))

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
  pintar(clase == "componente", seq_len(n_cols), "componente")
  pintar(clase == "subcomponente", seq_len(n_cols), "subcomponente")
  pintar(clase == "establecimiento", seq_len(n_cols), "establecimiento")
  pintar(clase == "establecimiento", lt$col_valor, "editable", editable = TRUE)
  pintar(es_p, seq_len(n_cols), "calculada")
  pintar(es_p, which(cols$llena == "equipo" | cols$adaptable), "editable", editable = TRUE)
  if (any(clase %in% c("componente", "establecimiento"))) {
    wb$add_font(hoja, dims = openxlsx2::wb_dims(rows = filas[clase %in% c("componente", "establecimiento")],
                                                cols = seq_len(n_cols)),
                bold = TRUE, size = TAMANO_BASE, name = FUENTE_BASE)
  }

  if (any(es_p)) {
    for (campo in cols$campo[nzchar(cols$lista) & cols$campo != "estado_adaptacion"]) {
      lista <- lay$listas[[cols$lista[cols$campo == campo]]]
      agregar_lista(wb, hoja, filas[es_p], col(campo), lista)
    }
  }
  if (any(es_p) && "estado_adaptacion" %in% cols$campo) {
    agregar_lista(wb, hoja, filas[es_p], col("estado_adaptacion"), lay$listas$estado_adaptacion)
  }
  if (any(clase == "establecimiento")) {
    filas_riesgo <- filas[clase == "establecimiento" & tabla$campo_establecimiento == "riesgo"]
    agregar_lista(wb, hoja, filas_riesgo, lt$col_valor, lay$listas$riesgo)
  }

  letra <- function(campo) openxlsx2::int2col(col(campo))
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

#' Write the three original-text sheets
#'
#' One sheet per level, with the same table as a working sheet and the
#' definition text before substitutions or country wording. Every cell is
#' locked and gray. Consolidation skips these sheets because they are fixed.
#'
#' @param wb Workbook being built.
#' @param lay Workbook layout.
#' @param def An `hmd_definicion` object.
#' @keywords internal
#' @noRd
libro_hojas_referencia <- function(wb, lay, def) {
  for (nivel in c("nacional", "subnacional", "local")) {
    libro_hoja_referencia(wb, lay, def, nivel, lay$hojas_fijas[[paste0("referencia_", nivel)]])
  }
  invisible(wb)
}

#' Write one original-text sheet
#'
#' @param wb Workbook being built.
#' @param lay Workbook layout.
#' @param def An `hmd_definicion` object.
#' @param nivel Level.
#' @param hoja Sheet name.
#' @keywords internal
#' @noRd
libro_hoja_referencia <- function(wb, lay, def, nivel, hoja) {
  lt <- lay$territorio
  cols <- tabla_layout(lt$columnas)
  campos <- cols$campo
  n_cols <- length(campos)
  tabla <- filas_tabla_nivel(def, nivel, lay, nueva_adaptacion()$preguntas, sustituciones_vacias())
  fila0 <- lt$fila_encabezado_tabla
  filas <- fila0 + seq_len(nrow(tabla))
  clase <- tabla$clase
  datos <- tabla[campos]
  plano <- lapply(datos, quitar_marcas)
  for (campo in c("pregunta", CAMPOS_DESCRIPTORES)) datos[[campo]] <- marcado_a_texto_rico(datos[[campo]])
  names(datos) <- cols$etiqueta
  gris <- function(rows, columnas, color) {
    if (!length(rows) || !length(columnas)) return(invisible())
    wb$add_fill(hoja, dims = openxlsx2::wb_dims(rows = rows, cols = columnas),
                color = openxlsx2::wb_color(COLORES_REFERENCIA[[color]]))
  }

  wb$add_worksheet(hoja)
  titulo <- paste0("HMD-PAI V4 — Textos originales, nivel ", nivel)
  wb$add_data(hoja, titulo, dims = openxlsx2::wb_dims(lt$fila_titulo, 1), col_names = FALSE)
  wb$add_font(hoja, dims = openxlsx2::wb_dims(lt$fila_titulo, 1), bold = TRUE, size = 14, name = FUENTE_BASE)
  gris(lt$fila_titulo, 1, "titulo")
  cab <- tabla_layout(lt$encabezado)
  cab <- cab[vapply(cab$niveles, function(n) !length(n) || nivel %in% n, logical(1)), ]
  for (i in seq_len(nrow(cab))) {
    wb$add_data(hoja, cab$etiqueta[i], dims = openxlsx2::wb_dims(cab$fila[i], lt$col_etiqueta), col_names = FALSE)
    valor <- if (cab$campo[i] == "nivel") nivel else ""
    wb$add_data(hoja, valor, dims = openxlsx2::wb_dims(cab$fila[i], lt$col_valor), col_names = FALSE)
  }
  wb$add_font(hoja, dims = openxlsx2::wb_dims(rows = cab$fila, cols = lt$col_etiqueta), bold = TRUE,
              size = TAMANO_BASE, name = FUENTE_BASE)
  gris(cab$fila, c(lt$col_etiqueta, lt$col_valor), "titulo")
  aviso <- paste("Solo consulta. Esta hoja muestra el texto original de las preguntas.",
                 "Está bloqueada, no se completa y no entra en la consolidación.")
  wb$add_data(hoja, aviso, dims = openxlsx2::wb_dims(lt$fila_aviso, 1), col_names = FALSE)
  wb$add_font(hoja, dims = openxlsx2::wb_dims(lt$fila_aviso, 1), italic = TRUE, size = TAMANO_BASE, name = FUENTE_BASE)
  gris(lt$fila_aviso, 1, "aviso")

  if (!nrow(datos)) datos[1, ] <- ""
  wb$add_data(hoja, datos, start_row = fila0, na.strings = "")
  wb$set_col_widths(hoja, cols = seq_len(n_cols), widths = cols$ancho)
  todo <- openxlsx2::wb_dims(rows = c(fila0, filas), cols = seq_len(n_cols))
  wb$add_cell_style(hoja, dims = todo, wrap_text = TRUE, vertical = "top")
  gris(fila0, seq_len(n_cols), "encabezado_tabla")
  wb$add_font(hoja, dims = openxlsx2::wb_dims(rows = fila0, cols = seq_len(n_cols)), bold = TRUE,
              size = TAMANO_BASE, name = FUENTE_BASE)
  gris(filas[clase == "componente"], seq_len(n_cols), "componente")
  gris(filas[clase == "subcomponente"], seq_len(n_cols), "subcomponente")
  gris(filas[clase == "pregunta"], seq_len(n_cols), "pregunta")
  if (any(clase == "componente")) {
    wb$add_font(hoja, dims = openxlsx2::wb_dims(rows = filas[clase == "componente"], cols = seq_len(n_cols)),
                bold = TRUE, size = TAMANO_BASE, name = FUENTE_BASE)
  }
  if (length(filas)) wb$set_row_heights(hoja, rows = filas, heights = altos_fila(plano, cols$ancho))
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
    "Puntaje: elija un valor de la lista. 0 = No aplicable; dejar vacío = sin respuesta. Si marca la pregunta como «2 - Excluida», escriba el motivo de exclusión.",
    "Cada pregunta ocupa una sola fila. La pregunta y los descriptores muestran la redacción del país cuando hay una adaptación, y el texto original en los demás casos. Esas celdas y «Motivo de la adaptación» están abiertas. Si cambia la redacción, escriba ahí el motivo. «Estado de adaptación» lo escribe el sistema.",
    "Las hojas «Referencia nacional», «Referencia subnacional» y «Referencia local» muestran el texto original, en gris y bloqueadas. Son solo de consulta: no se completan y no entran en la consolidación.",
    "Operación de carga: déjela vacía para cargar normalmente. «1 - Sobrescribir» reemplaza la respuesta guardada; «2 - Limpiar fila» la vacía, tenga o no contenido. Las dos valen solo si la fila guardada no cambió después de la fecha base de este libro.",
    paste0("«", h$preguntas_nuevas, "»: proponga preguntas nuevas o que reemplacen a otras. Quedan pendientes de aprobación."),
    paste0("«", h$glosario, "»: definiciones de términos. Las preguntas con términos del glosario tienen una nota con sus definiciones."),
    paste0("«", h$registro_cargas, "»: lo completa el sistema en cada consolidación."),
    paste0("«", h$conflictos, "»: respuestas en las que los libros cargados no coinciden. El sistema conserva un valor y anota aquí los demás.")
  )
  hoja <- h$instrucciones
  wb$add_worksheet(hoja)
  wb$add_data(hoja, data.frame(x = lineas), col_names = FALSE)
  wb$set_col_widths(hoja, cols = 1, widths = 130)
  wb$add_cell_style(hoja, dims = openxlsx2::wb_dims(rows = seq_along(lineas), cols = 1), wrap_text = TRUE, vertical = "top")
  wb$add_fill(hoja, dims = openxlsx2::wb_dims(rows = seq_along(lineas), cols = 1),
              color = openxlsx2::wb_color(COLORES_LIBRO[["calculada"]]))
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
    id_monitoreo = id_monitoreo_nuevo(pais, fecha, def$version$id, adaptacion$id),
    version = def$version$id, id_adaptacion = adaptacion$id, idioma = idioma_fuente(def),
    fecha_generacion = format(as.Date(fecha))
  )
  wb$add_worksheet(hoja)
  titulo <- openxlsx2::wb_dims(lm$fila_titulo, 1)
  wb$add_data(hoja, "HMD-PAI V4 — Metadatos del libro", dims = titulo, col_names = FALSE)
  wb$add_font(hoja, dims = titulo, bold = TRUE, size = 14, name = FUENTE_BASE)
  wb$add_fill(hoja, dims = titulo, color = openxlsx2::wb_color(COLORES_LIBRO[["calculada"]]))
  for (i in seq_len(nrow(campos))) {
    valor <- if (campos$campo[i] %in% names(valores)) valores[[campos$campo[i]]] else ""
    wb$add_data(hoja, campos$etiqueta[i], dims = openxlsx2::wb_dims(campos$fila[i], lm$col_etiqueta), col_names = FALSE)
    wb$add_data(hoja, valor, dims = openxlsx2::wb_dims(campos$fila[i], lm$col_valor), col_names = FALSE)
  }
  wb$add_font(hoja, dims = openxlsx2::wb_dims(rows = campos$fila, cols = lm$col_etiqueta), bold = TRUE,
              size = TAMANO_BASE, name = FUENTE_BASE)
  wb$add_fill(hoja, dims = openxlsx2::wb_dims(rows = campos$fila, cols = lm$col_etiqueta),
              color = openxlsx2::wb_color(COLORES_LIBRO[["calculada"]]))
  fijos <- campos$fila[!campos$editable]
  wb$add_fill(hoja, dims = openxlsx2::wb_dims(rows = fijos, cols = lm$col_valor), color = openxlsx2::wb_color(COLORES_LIBRO[["calculada"]]))
  ed <- campos$fila[campos$editable]
  wb$add_fill(hoja, dims = openxlsx2::wb_dims(rows = ed, cols = lm$col_valor), color = openxlsx2::wb_color(COLORES_LIBRO[["editable"]]))
  wb$add_cell_style(hoja, dims = openxlsx2::wb_dims(rows = ed, cols = lm$col_valor), locked = FALSE)
  for (f in campos$fila[campos$obligatorio]) {
    celda <- openxlsx2::wb_dims(f, lm$col_valor)
    wb$add_conditional_formatting(hoja, dims = celda, rule = sprintf("LEN(TRIM(%s))=0", celda), style = "alerta")
    wb$add_data(hoja, "Obligatorio para cargar el libro.", dims = openxlsx2::wb_dims(f, lm$col_valor + 1L), col_names = FALSE)
    wb$add_fill(hoja, dims = openxlsx2::wb_dims(f, lm$col_valor + 1L), color = openxlsx2::wb_color(COLORES_LIBRO[["calculada"]]))
  }

  lt <- lm$territorios
  ct <- tabla_layout(lt$columnas)
  tr <- adaptacion$territorios
  wb$add_data(hoja, "Territorios del Monitoreo", dims = openxlsx2::wb_dims(lt$fila_titulo, 1), col_names = FALSE)
  wb$add_font(hoja, dims = openxlsx2::wb_dims(lt$fila_titulo, 1), bold = TRUE, size = 12, name = FUENTE_BASE)
  wb$add_fill(hoja, dims = openxlsx2::wb_dims(lt$fila_titulo, 1), color = openxlsx2::wb_color(COLORES_LIBRO[["calculada"]]))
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
  wb$add_fill(hoja, dims = "A1", color = openxlsx2::wb_color(COLORES_LIBRO[["calculada"]]))
  n_filas <- max(lp$filas_libres, nrow(nuevas))
  datos <- as.data.frame(stats::setNames(rep(list(rep("", n_filas)), nrow(cols)), cols$etiqueta), check.names = FALSE)
  if (nrow(nuevas)) {
    for (campo in cols$campo) {
      origen <- if (campo == "id_temporal") "id" else if (campo == "estado_adaptacion") "estado" else campo
      if (!origen %in% names(nuevas)) next
      valor <- nuevas[[origen]]
      if (campo == "estado_adaptacion") {
        valor <- etiqueta_estado_adaptacion(valor)
        valor[is.na(valor)] <- ""
      }
      datos[[cols$etiqueta[cols$campo == campo]]][seq_len(nrow(nuevas))] <- valor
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
  j_estado <- match("estado_adaptacion", cols$campo)
  if (!is.na(j_estado)) {
    d_estado <- openxlsx2::wb_dims(rows = filas, cols = j_estado)
    wb$add_fill(hoja, dims = d_estado, color = openxlsx2::wb_color(COLORES_LIBRO[["calculada"]]))
    wb$add_cell_style(hoja, dims = d_estado, locked = TRUE, wrap_text = TRUE, vertical = "top")
    agregar_lista(wb, hoja, filas, j_estado, lay$listas$estado_adaptacion)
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
  wb$add_fill(hoja, dims = openxlsx2::wb_dims(rows = filas, cols = seq_len(nrow(cols))),
              color = openxlsx2::wb_color(COLORES_LIBRO[["calculada"]]))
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

#' Write the "Conflictos" sheet
#'
#' Only the header row. Consolidation writes one row per attempted value that
#' was not kept.
#'
#' @param wb Workbook being built.
#' @param lay Workbook layout.
#' @keywords internal
#' @noRd
libro_conflictos <- function(wb, lay) {
  lc <- lay$conflictos
  hoja <- lay$hojas_fijas$conflictos
  cols <- tabla_layout(lc$columnas)
  wb$add_worksheet(hoja)
  wb$add_data(hoja, as.data.frame(t(cols$etiqueta)), start_row = lc$fila_encabezado, col_names = FALSE)
  enc <- openxlsx2::wb_dims(rows = lc$fila_encabezado, cols = seq_len(nrow(cols)))
  wb$add_font(hoja, dims = enc, bold = TRUE, size = TAMANO_BASE, name = FUENTE_BASE)
  wb$add_fill(hoja, dims = enc, color = openxlsx2::wb_color(COLORES_LIBRO[["encabezado_tabla"]]))
  wb$set_col_widths(hoja, cols = seq_len(nrow(cols)), widths = cols$ancho)
  proteger_hoja(wb, hoja)
  invisible(wb)
}

#' Stop when an adaptation still has a rejected entry
#'
#' @param adaptacion An `hmd_adaptacion` object.
#' @keywords internal
#' @noRd
exigir_sin_rechazadas <- function(adaptacion) {
  mencionar <- function(df, id, etiqueta) {
    if (!nrow(df)) return(character())
    ids <- df[[id]][df$estado == "rechazada"]
    if (!length(ids)) return(character())
    paste0(etiqueta, ids)
  }
  lineas <- c(
    mencionar(adaptacion$preguntas, "id_pregunta", "Pregunta "),
    mencionar(adaptacion$preguntas_nuevas, "id", "Pregunta nueva "),
    mencionar(adaptacion$glosario, "id", "Término ")
  )
  if (!length(lineas)) return(invisible(adaptacion))
  detener("No se puede generar el libro: la adaptación tiene entradas rechazadas.\n",
          paste("-", lineas, collapse = "\n"),
          "\nLos autores tienen que dejarlas en aprobada o propuesta antes de generar el libro.")
}

#' Accept a path or a reader list as the source of pre-filled answers
#'
#' @param respuestas Path, or the list from [leer_libro_respuestas()].
#' @return The reader list, including `bitacora`.
#' @keywords internal
#' @noRd
preparar_respuestas_base <- function(respuestas, def, adaptacion = NULL) {
  if (is.character(respuestas) && length(respuestas) == 1) {
    if (!file.exists(respuestas)) detener("No se encuentra el libro de respuestas: ", respuestas)
    return(leer_libro_respuestas(respuestas, def, adaptacion, con_bitacora = TRUE))
  }
  if (!is.list(respuestas) || is.null(respuestas$metadatos) || is.null(respuestas$respuestas) ||
      is.null(respuestas$preguntas_nuevas)) {
    detener("respuestas tiene que ser la ruta de un libro o la lista que devuelve leer_libro_respuestas().")
  }
  if (is.null(respuestas$bitacora)) {
    detener("Para prellenar un libro hace falta la bitácora. Lea el libro con leer_libro_respuestas(archivo, def, con_bitacora = TRUE).")
  }
  respuestas
}

#' Copy visit answers and the upload log into a generated workbook
#'
#' Adaptation wording and its status are left as the generator wrote them.
#'
#' @param wb Workbook being built.
#' @param lay Workbook layout.
#' @param def An `hmd_definicion` object.
#' @param adaptacion Adaptation the workbook was generated from.
#' @param origen Reader list, including `bitacora`.
#' @keywords internal
#' @noRd
rellenar_libro <- function(wb, lay, def, adaptacion, origen) {
  if (nzchar(origen$metadatos$pais %||% "") && nzchar(adaptacion$pais) && origen$metadatos$pais != adaptacion$pais) {
    detener("El libro de origen es de ", origen$metadatos$pais, " y la adaptación es de ", adaptacion$pais, ".")
  }
  if (nzchar(origen$metadatos$version %||% "") && origen$metadatos$version != def$version$id) {
    detener("El libro de origen es de la versión «", origen$metadatos$version, "» y la definición es «", def$version$id, "».")
  }
  hojas <- setdiff(openxlsx2::wb_get_sheet_names(wb), unlist(lay$hojas_fijas))
  info <- stats::setNames(lapply(hojas, function(h) leer_bloques(wb, h, lay)), hojas)
  lt <- lay$territorio
  problemas <- character()
  ids_nuevas <- adaptacion$preguntas_nuevas$id
  extra <- origen$preguntas_nuevas$id_temporal[nzchar(origen$preguntas_nuevas$id_temporal) &
                                                 !origen$preguntas_nuevas$id_temporal %in% ids_nuevas]
  if (length(extra)) {
    problemas <- c(problemas, paste0("Pregunta nueva del libro de origen que la adaptación no tiene: ", extra, "."))
  }

  ubicar <- function(fila) {
    hoja <- fila$hoja
    if (!nzchar(hoja) || !hoja %in% hojas) {
      return(list(problema = paste0("La hoja «", hoja, "» del libro de origen no está en el libro nuevo.")))
    }
    bloques <- info[[hoja]]$bloques
    if (identical(info[[hoja]]$nivel, "local")) {
      codigos <- vapply(bloques, function(b) {
        f <- b$campos[["codigo_territorio"]]
        if (is.null(f) || is.na(f)) "" else celda(info[[hoja]]$matriz, f, lt$col_valor)
      }, character(1))
      bi <- match(fila$codigo_territorio, codigos)
      if (is.na(bi)) {
        return(list(problema = paste0("El establecimiento «", fila$codigo_territorio, "» no está en la hoja «", hoja, "».")))
      }
    } else {
      bi <- 1L
    }
    if (!length(bloques)) return(list(problema = paste0("La hoja «", hoja, "» no tiene preguntas.")))
    preg <- bloques[[bi]]$preguntas
    k <- match(fila$id_pregunta, preg$id)
    if (is.na(k)) return(list(problema = paste0("La pregunta ", fila$id_pregunta, " no está en la hoja «", hoja, "».")))
    list(hoja = hoja, bloque = bloques[[bi]], fila = preg$fila[k])
  }
  r <- origen$respuestas
  sitios <- vector("list", nrow(r))
  for (i in seq_len(nrow(r))) {
    if (!nzchar(r$id_pregunta[i])) next
    sitios[[i]] <- ubicar(r[i, ])
    if (!is.null(sitios[[i]]$problema)) problemas <- c(problemas, sitios[[i]]$problema)
  }
  if (length(problemas)) {
    detener("No se puede prellenar el libro:\n", paste("-", unique(problemas), collapse = "\n"))
  }

  cols <- tabla_layout(lt$columnas)
  col <- function(campo) match(campo, cols$campo)
  campos_visita <- c("motivo_exclusion", "desafio_pai", "desafio_ms", "desafio_otros_sectores", "desafio_ops",
                     "recomendaciones", "comentarios", "evidencia_respaldo", "ultima_modificacion", "editor_fila")
  for (i in seq_len(nrow(r))) {
    sitio <- sitios[[i]]
    if (is.null(sitio)) next
    if (nzchar(r$puntaje_texto[i])) poner_celda(wb, sitio$hoja, sitio$fila, col("puntaje"), r$puntaje_texto[i])
    if (nzchar(r$estado[i])) poner_celda(wb, sitio$hoja, sitio$fila, col("estado"), presentar_respuesta("estado", r$estado[i], lay))
    for (campo in campos_visita) {
      if (nzchar(r[[campo]][i])) poner_celda(wb, sitio$hoja, sitio$fila, col(campo), r[[campo]][i])
    }
  }
  cab <- tabla_layout(lt$encabezado)
  for (hoja in unique(r$hoja[nzchar(r$hoja) & r$hoja %in% hojas])) {
    sub <- r[r$hoja == hoja, ]
    nivel <- info[[hoja]]$nivel
    aplica <- vapply(seq_len(nrow(cab)), function(k) {
      n <- cab$niveles[[k]]
      !length(n) || nivel %in% n
    }, logical(1))
    for (campo in c("fecha_aplicacion", "equipo", "riesgo")) {
      if (!campo %in% cab$campo[aplica]) next
      valor <- sub[[campo]][nzchar(sub[[campo]])]
      if (!length(valor)) next
      poner_celda(wb, hoja, cab$fila[cab$campo == campo], lt$col_valor, valor[1])
    }
    if (!identical(nivel, "local")) next
    codigos <- vapply(info[[hoja]]$bloques, function(b) {
      f <- b$campos[["codigo_territorio"]]
      if (is.null(f) || is.na(f)) "" else celda(info[[hoja]]$matriz, f, lt$col_valor)
    }, character(1))
    for (codigo in unique(sub$codigo_territorio[nzchar(sub$codigo_territorio)])) {
      una <- sub[sub$codigo_territorio == codigo, ][1, ]
      b <- info[[hoja]]$bloques[[match(codigo, codigos)]]
      for (campo in c("nombre_territorio", "tipo_territorio", "riesgo")) {
        if (nzchar(una[[campo]]) && !is.na(b$campos[[campo]])) {
          poner_celda(wb, hoja, b$campos[[campo]], lt$col_valor, una[[campo]])
        }
      }
    }
  }

  lp <- lay$preguntas_nuevas
  hoja_p <- lay$hojas_fijas$preguntas_nuevas
  cols_p <- tabla_layout(lp$columnas)
  if ("puntaje" %in% cols_p$campo && nrow(origen$preguntas_nuevas)) {
    m <- matriz_celdas(leer_celdas(wb, hoja_p))
    ids <- celda_col(m, lp$fila_encabezado, match("id_temporal", cols_p$campo))
    for (i in seq_len(nrow(origen$preguntas_nuevas))) {
      id <- origen$preguntas_nuevas$id_temporal[i]
      puntaje <- origen$preguntas_nuevas$puntaje[i]
      if (!nzchar(id) || !nzchar(puntaje %||% "")) next
      pos <- match(id, unname(ids))
      if (is.na(pos)) next
      poner_celda(wb, hoja_p, as.integer(names(ids)[pos]), match("puntaje", cols_p$campo), puntaje)
    }
  }

  bit <- origen$bitacora
  lr <- lay$registro_cargas
  hoja_r <- lay$hojas_fijas$registro_cargas
  cols_r <- tabla_layout(lr$columnas)
  for (i in seq_len(nrow(bit))) {
    for (j in seq_len(nrow(cols_r))) {
      campo <- cols_r$campo[j]
      if (!campo %in% names(bit)) next
      poner_celda(wb, hoja_r, lr$fila_encabezado + i, j, bit[[campo]][i])
    }
  }

  hoja_m <- lay$hojas_fijas$metadatos
  campos_m <- tabla_layout(lay$metadatos$campos)
  poner_meta <- function(campo, valor) {
    poner_celda(wb, hoja_m, campos_m$fila[campos_m$campo == campo], lay$metadatos$col_valor, valor %||% "")
  }
  poner_meta("id_monitoreo", origen$metadatos$id_monitoreo)
  poner_meta("fecha_base", origen$metadatos$fecha_base)
  poner_meta("unidades_visitadas", origen$metadatos$unidades_visitadas)
  poner_meta("id_consolidacion_origen", origen$metadatos$id_consolidacion)
  invisible(wb)
}
