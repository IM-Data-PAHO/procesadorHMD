COLOR_CALCULADA <- "FFE7E6E6"
FILAS_EXTRA_VALIDACION <- 500L

#' Generate the catalog workbook from a definition
#'
#' The catalog is the authors' view of a definition: one sheet per table,
#' each holding an Excel Table, plus a "Léame" sheet with instructions and a
#' "Versión" sheet with the version fields. Questions and descriptors keep
#' their bold as Excel rich text. Gray columns are computed when the catalog
#' is generated and ignored when it is read. Each translation language gets a
#' text sheet and a glossary sheet, with one row per source text or term.
#'
#' A stored translation whose fingerprint no longer matches the current source
#' text is shown with the state "desactualizada".
#'
#' Country adaptations are written on five shared sheets when `adaptaciones`
#' is not empty. "Adaptaciones registradas" has one row per country. The other
#' four hold the changed questions, the new questions, the glossary and the
#' territories, with a País column the authors filter on. The status dropdown
#' is Propuesta, Aprobada or Rechazada. The adaptation id is gray: it is
#' computed when the adaptation file is written, and it is ignored when the
#' catalog is read.
#'
#' An adaptation produced by [extraer_adaptacion()] is refused. Save it, read
#' it back with [leer_adaptacion()] so the country's glossary file is reunited,
#' and pass that object. Otherwise the catalog would be built without the
#' glossary the authors already have.
#'
#' @param def An `hmd_definicion` object.
#' @param archivo Destination `.xlsx` path.
#' @param adaptaciones List of `hmd_adaptacion` objects, one per country.
#'   Empty by default, which writes a catalog of the tool version only.
#' @return `archivo`, invisibly.
#' @export
generar_catalogo <- function(def, archivo, adaptaciones = list()) {
  stopifnot(inherits(def, "hmd_definicion"))
  fuente <- idioma_fuente(def)
  wb <- openxlsx2::wb_workbook(creator = "procesadorHMD")
  wb$set_base_font(font_size = TAMANO_BASE, font_name = FUENTE_BASE)
  hoja_leame(wb, def)
  hoja_version(wb, def$version)

  lista_niveles <- paste0('"', paste(NIVELES, collapse = ","), '"')
  rango <- function(hoja, n) sprintf("'%s'!$A$2:$A$%d", hoja, n + 1L + FILAS_EXTRA_VALIDACION)
  hoja_componentes <- FORMATO_CATALOGO$componentes$hoja
  hoja_subcomponentes <- FORMATO_CATALOGO$subcomponentes$hoja

  hoja_tabla(wb, formato_tabla("componentes"), def$componentes)
  hoja_tabla(wb, formato_tabla("subcomponentes"), def$subcomponentes,
             listas = list(nivel = lista_niveles,
                           componente = rango(hoja_componentes, nrow(def$componentes))))
  p <- def$preguntas
  p$no_visible <- numeracion_visible(p)
  hoja_tabla(wb, formato_tabla("preguntas"), p,
             listas = list(nivel = lista_niveles,
                           componente = rango(hoja_componentes, nrow(def$componentes)),
                           subcomponente = rango(hoja_subcomponentes, nrow(def$subcomponentes))))
  g <- def$glosario
  g$variantes <- unir_lista(g$variantes)
  hoja_tabla(wb, formato_tabla("glosario", fuente), g)

  lista_estados <- paste0('"', paste(ESTADOS_TRADUCCION, collapse = ","), '"')
  for (l in idiomas_catalogo(def)) {
    tr <- def$traducciones[[l]] %||% list(textos = NULL, glosario = NULL)
    hoja_tabla(wb, formato_tabla("traduccion_textos", fuente, l), filas_traduccion_textos(def, tr$textos),
               listas = list(estado = lista_estados))
    hoja_tabla(wb, formato_tabla("traduccion_glosario", fuente, l), filas_traduccion_glosario(def, tr$glosario),
               listas = list(estado = lista_estados))
  }

  hoja_tabla(wb, formato_tabla("registro_ids"), def$registro_ids,
             listas = list(estado = paste0('"', paste(ESTADOS_ID, collapse = ","), '"')))
  hoja_tabla(wb, formato_tabla("notas_version"), def$notas_version)
  if (length(adaptaciones)) hojas_adaptaciones(wb, adaptaciones)

  dir.create(dirname(archivo), recursive = TRUE, showWarnings = FALSE)
  wb$save(archivo)
  invisible(archivo)
}

#' Number questions as the answer workbooks show them
#'
#' V3 numbers questions from 1 within each component of a level; the local
#' level, which has no components, is numbered from 1 for the whole level.
#'
#' @param p Questions tibble in canonical order.
#' @return Integer vector.
#' @keywords internal
#' @noRd
numeracion_visible <- function(p) {
  if (!nrow(p)) return(integer())
  as.integer(stats::ave(seq_len(nrow(p)), p$nivel, p$componente, FUN = seq_along))
}

#' Rows of a text translation sheet
#'
#' One row per translatable source text, joined with its stored translation.
#' Texts without a stored translation are "pendiente" with the current
#' fingerprint. Stored translations whose source text changed are shown as
#' "desactualizada". Stored translations of texts that no longer exist are
#' appended at the end with an empty reference text, so they are not lost.
#'
#' @param def An `hmd_definicion` object.
#' @param tr Stored text translations for the language, or `NULL`.
#' @return Data frame with the fields of the `traduccion_textos` format.
#' @keywords internal
#' @noRd
filas_traduccion_textos <- function(def, tr) {
  tr <- normalizar_tabla(tr, "traduccion_textos")
  base <- textos_traducibles(def)
  clave_base <- paste(base$objeto, base$campo)
  clave_tr <- paste(tr$objeto, tr$campo)
  i <- match(clave_base, clave_tr)
  actual <- huella(base$texto)
  guardada <- !is.na(i)
  filas <- data.frame(
    objeto = base$objeto, campo = base$campo, texto_fuente = base$texto,
    texto = ifelse(guardada, tr$texto[i], ""),
    estado = ifelse(guardada, tr$estado[i], "pendiente"),
    huella = ifelse(guardada, tr$huella[i], actual)
  )
  cambio <- guardada & filas$huella != actual & filas$estado != "pendiente"
  filas$estado[cambio] <- "desactualizada"
  huerfanas <- !clave_tr %in% clave_base
  if (any(huerfanas)) {
    filas <- rbind(filas, data.frame(
      objeto = tr$objeto[huerfanas], campo = tr$campo[huerfanas], texto_fuente = "",
      texto = tr$texto[huerfanas], estado = tr$estado[huerfanas], huella = tr$huella[huerfanas]
    ))
  }
  filas
}

#' Rows of a glossary translation sheet
#'
#' Same rules as `filas_traduccion_textos()`, with one row per source term and
#' a fingerprint that covers the term and its definition.
#'
#' @param def An `hmd_definicion` object.
#' @param tr Stored glossary translations for the language, or `NULL`.
#' @return Data frame with the fields of the `traduccion_glosario` format.
#' @keywords internal
#' @noRd
filas_traduccion_glosario <- function(def, tr) {
  tr <- normalizar_tabla(tr, "traduccion_glosario")
  g <- def$glosario
  i <- match(g$id, tr$id)
  actual <- huella_glosario(g$termino, g$definicion)
  guardada <- !is.na(i)
  filas <- data.frame(
    id = g$id, termino_fuente = g$termino, definicion_fuente = g$definicion,
    termino = ifelse(guardada, tr$termino[i], ""),
    variantes = ifelse(guardada, unir_lista(tr$variantes)[i], ""),
    definicion = ifelse(guardada, tr$definicion[i], ""),
    estado = ifelse(guardada, tr$estado[i], "pendiente"),
    huella = ifelse(guardada, tr$huella[i], actual)
  )
  cambio <- guardada & filas$huella != actual & filas$estado != "pendiente"
  filas$estado[cambio] <- "desactualizada"
  huerfanas <- !tr$id %in% g$id
  if (any(huerfanas)) {
    filas <- rbind(filas, data.frame(
      id = tr$id[huerfanas], termino_fuente = "", definicion_fuente = "",
      termino = tr$termino[huerfanas], variantes = unir_lista(tr$variantes[huerfanas]),
      definicion = tr$definicion[huerfanas], estado = tr$estado[huerfanas], huella = tr$huella[huerfanas]
    ))
  }
  filas
}

#' Write one table sheet of the catalog
#'
#' Writes the fields of the format, in order, as an Excel Table with the
#' format's labels as headers. Rich columns are converted to Excel rich text;
#' computed columns get a gray fill; list validations cover the data rows plus
#' `FILAS_EXTRA_VALIDACION` rows for additions. An empty table gets one blank
#' row, since an Excel Table needs at least one. Row heights are estimated
#' from the text length, because Excel does not adjust them when opening a
#' file.
#'
#' @param wb Workbook being built.
#' @param formato Entry returned by `formato_tabla()`.
#' @param df Data frame with the format's fields.
#' @param listas Named list: field to list validation formula.
#' @keywords internal
#' @noRd
hoja_tabla <- function(wb, formato, df, listas = list()) {
  campos <- names(formato$columnas)
  datos <- as.data.frame(lapply(campos, function(campo) {
    v <- df[[campo]]
    if (is.null(v)) return(rep("", nrow(df)))
    if (is.numeric(v)) return(v)
    v <- as.character(v)
    v[is.na(v)] <- ""
    v
  }), stringsAsFactors = FALSE)
  names(datos) <- campos
  if (!nrow(datos)) datos[1, ] <- ""
  plano <- lapply(datos, function(x) quitar_marcas(as.character(x)))
  for (campo in intersect(formato$ricas, campos)) datos[[campo]] <- marcado_a_texto_rico(datos[[campo]])
  names(datos) <- unname(formato$columnas)

  hoja <- formato$hoja
  n <- nrow(datos)
  wb$add_worksheet(hoja)
  wb$add_data_table(hoja, datos, table_name = formato$tabla, table_style = "TableStyleLight1", na.strings = "")
  wb$set_col_widths(hoja, cols = seq_along(campos), widths = formato$anchos)
  wb$add_cell_style(hoja, dims = openxlsx2::wb_dims(rows = seq_len(n + 1), cols = seq_along(campos)),
                    wrap_text = TRUE, vertical = "top")
  for (campo in intersect(formato$calculadas, campos)) {
    wb$add_fill(hoja, dims = openxlsx2::wb_dims(rows = seq_len(n) + 1L, cols = match(campo, campos)),
                color = openxlsx2::wb_color(COLOR_CALCULADA))
  }
  for (campo in intersect(names(listas), campos)) {
    wb$add_data_validation(hoja, dims = openxlsx2::wb_dims(rows = 2:(n + 1L + FILAS_EXTRA_VALIDACION),
                                                          cols = match(campo, campos)),
                           type = "list", value = listas[[campo]])
  }
  wb$set_row_heights(hoja, rows = seq_len(n) + 1L, heights = altos_fila(plano, formato$anchos))
  wb$freeze_pane(hoja, first_row = TRUE)
  invisible(wb)
}

#' Estimate row heights for wrapped text
#'
#' Counts the lines each cell needs at its column width (about 0.9 characters
#' per width unit at the base font, plus explicit line breaks) and takes the
#' tallest cell of each row.
#'
#' @param columnas List of character vectors, one per column.
#' @param anchos Column widths.
#' @return Numeric vector of heights in points.
#' @keywords internal
#' @noRd
altos_fila <- function(columnas, anchos) {
  lineas <- mapply(function(x, ancho) {
    por_linea <- max(1, floor(ancho * 0.9))
    vapply(strsplit(x, "\n", fixed = TRUE), function(p) {
      if (!length(p)) return(1)
      sum(pmax(1, ceiling(nchar(p) / por_linea)))
    }, numeric(1))
  }, columnas, anchos, SIMPLIFY = FALSE)
  pmin(409, 13 * do.call(pmax, c(lineas, 1)) + 2)
}

#' Write the five shared adaptation sheets
#'
#' @param wb Workbook being built.
#' @param adaptaciones List of `hmd_adaptacion` objects.
#' @keywords internal
#' @noRd
hojas_adaptaciones <- function(wb, adaptaciones) {
  for (a in adaptaciones) {
    if (!inherits(a, "hmd_adaptacion")) detener("adaptaciones tiene que ser una lista de adaptaciones.")
    if (isTRUE(attr(a, "sin_glosario"))) {
      detener("La adaptación de ", a$pais, " salió de un libro de respuestas y no trae glosario. ",
              "Guárdela con escribir_adaptacion(), léala con leer_adaptacion() para reunir el glosario del país, ",
              "y pase esa adaptación a generar_catalogo().")
    }
  }
  paises <- vapply(adaptaciones, function(a) a$pais, character(1))
  repetidos <- unique(paises[duplicated(paises) & nzchar(paises)])
  if (length(repetidos)) detener("Hay dos adaptaciones del país ", repetidos[1], ".")
  etiqueta <- function(df) {
    df <- as.data.frame(df, stringsAsFactors = FALSE)
    if (!nrow(df) || !"estado" %in% names(df)) return(df)
    df$estado <- etiqueta_estado_adaptacion(df$estado)
    df$estado[is.na(df$estado)] <- ""
    df
  }
  unir <- function(campo, campos) {
    partes <- lapply(adaptaciones, function(a) {
      df <- etiqueta(a[[campo]])
      df$pais <- rep(a$pais, nrow(df))
      df[c("pais", campos)]
    })
    do.call(rbind, partes)
  }
  reg <- data.frame(
    pais = paises,
    nombre_pais = vapply(adaptaciones, function(a) a$nombre_pais, character(1)),
    version_base = vapply(adaptaciones, function(a) a$version_base, character(1)),
    id = vapply(adaptaciones, id_adaptacion, character(1)),
    stringsAsFactors = FALSE
  )
  lista_estado <- paste0('"', paste(unname(ETIQUETAS_ESTADO_ADAPTACION), collapse = ","), '"')
  lista_nivel <- paste0('"', paste(c("subnacional", "local"), collapse = ","), '"')
  hoja_tabla(wb, formato_tabla("adaptaciones"), reg)
  hoja_tabla(wb, formato_tabla("adaptaciones_preguntas"), unir("preguntas", CAMPOS_ADAPTACION_PREGUNTA),
             listas = list(estado = lista_estado))
  hoja_tabla(wb, formato_tabla("adaptaciones_nuevas"), unir("preguntas_nuevas", CAMPOS_ADAPTACION_NUEVA),
             listas = list(estado = lista_estado))
  hoja_tabla(wb, formato_tabla("adaptaciones_glosario"), unir("glosario", CAMPOS_ADAPTACION_GLOSARIO),
             listas = list(estado = lista_estado))
  hoja_tabla(wb, formato_tabla("adaptaciones_territorios"),
             unir("territorios", c("nivel", "codigo", "nombre", "tipo", "codigo_superior")),
             listas = list(nivel = lista_nivel))
  invisible(wb)
}

#' Write the "Léame" sheet
#'
#' Instructions for authors: what each sheet holds, which columns are computed,
#' how to mark bold, and how to add questions and translations.
#'
#' @param wb Workbook being built.
#' @param def An `hmd_definicion` object.
#' @keywords internal
#' @noRd
hoja_leame <- function(wb, def) {
  fuente <- toupper(idioma_fuente(def))
  lineas <- c(
    paste("Catálogo de preguntas", def$version$id),
    "",
    "Este libro es la vista de autoría de una versión de la Herramienta de Monitoreo. El equipo técnico lo genera y lo vuelve a leer con el paquete procesadorHMD; las definiciones en YAML son la fuente oficial.",
    "",
    "Hojas",
    "Versión: datos de la versión (ID, estado, fecha, idiomas de traducción y notas).",
    "Componentes y Subcomponentes: códigos, nombres y orden. Los subcomponentes pertenecen a un nivel y, en los niveles nacional y subnacional, a un componente.",
    "Preguntas: una fila por pregunta de los tres niveles, con sus cinco descriptores, la evidencia sugerida y los documentos de referencia.",
    paste0("Glosario ", fuente, ": un término por fila. «Variantes» lista otras formas del término separadas por punto y coma; todas muestran la misma definición. Ningún término ni variante puede repetirse en todo el glosario."),
    "Traducción y Glosario por idioma: una fila por texto o término de origen. Escriba la traducción y cambie el estado (pendiente, borrador, revisada).",
    "Registro de IDs: todos los IDs emitidos. Un ID nunca se reutiliza; las preguntas eliminadas quedan como «retirado».",
    "Notas de versión: los cambios respecto de la versión anterior.",
    "Adaptaciones registradas: una fila por país, con el nombre y la versión de la herramienta. El ID de adaptación es gris: se calcula al guardar el archivo y no se edita.",
    "Adaptaciones - preguntas, nuevas, glosario y territorios: el contenido de cada país. Filtre por la columna País. El estado es Propuesta, Aprobada o Rechazada.",
    "Una entrada Rechazada impide generar el libro de respuestas de ese país. Acuerde la redacción con el equipo del país y déjela en Aprobada o Propuesta.",
    "El glosario del país se edita solo en «Adaptaciones - glosario». Un Monitoreo no propone cambios de glosario, y reemplazar la adaptación no los borra.",
    "",
    "Reglas",
    "No cambie los IDs ni los códigos existentes. Para agregar una pregunta, agregue una fila con el ID vacío. procesar_catalogo() le asigna el siguiente ID de ese nivel y escribe el mapeo contra la versión anterior.",
    "Las columnas grises se calculan al generar el catálogo y se ignoran al leerlo.",
    "Para resaltar parte de un texto, use negrita de Excel. No escriba asteriscos.",
    "«Orden» define la posición de la pregunta dentro de su nivel. «No visible» es el número que verán los equipos en los libros de respuestas.",
    "Una traducción aparece como «desactualizada» cuando el texto de origen cambió después de traducirla. Revísela y vuelva a marcarla como «revisada»."
  )
  wb$add_worksheet(HOJA_LEAME)
  wb$add_data(HOJA_LEAME, data.frame(x = lineas), col_names = FALSE)
  wb$set_col_widths(HOJA_LEAME, cols = 1, widths = 130)
  wb$add_cell_style(HOJA_LEAME, dims = openxlsx2::wb_dims(rows = seq_along(lineas), cols = 1),
                    wrap_text = TRUE, vertical = "top")
  wb$add_font(HOJA_LEAME, dims = "A1", bold = TRUE, size = 14, name = FUENTE_BASE)
  for (f in which(lineas %in% c("Hojas", "Reglas"))) {
    wb$add_font(HOJA_LEAME, dims = paste0("A", f), bold = TRUE, size = TAMANO_BASE, name = FUENTE_BASE)
  }
  wb$set_row_heights(HOJA_LEAME, rows = seq_along(lineas), heights = altos_fila(list(lineas), 130))
  invisible(wb)
}

#' Write the "Versión" sheet
#'
#' Two columns, field label and value. Translation languages are written as a
#' list separated by semicolons.
#'
#' @param wb Workbook being built.
#' @param version Version list of a definition.
#' @keywords internal
#' @noRd
hoja_version <- function(wb, version) {
  valores <- vapply(names(ETIQUETAS_VERSION), function(campo) {
    if (campo == "idiomas") unir_lista(list(version$idiomas)) else version[[campo]]
  }, character(1))
  datos <- data.frame(Campo = unname(ETIQUETAS_VERSION), Valor = unname(valores))
  wb$add_worksheet(HOJA_VERSION)
  wb$add_data(HOJA_VERSION, datos)
  wb$set_col_widths(HOJA_VERSION, cols = 1:2, widths = c(24, 90))
  wb$add_font(HOJA_VERSION, dims = "A1:B1", bold = TRUE, size = TAMANO_BASE, name = FUENTE_BASE)
  wb$add_fill(HOJA_VERSION, dims = openxlsx2::wb_dims(rows = 2:(nrow(datos) + 1), cols = 1),
              color = openxlsx2::wb_color(COLOR_CALCULADA))
  wb$add_cell_style(HOJA_VERSION, dims = openxlsx2::wb_dims(rows = seq_len(nrow(datos) + 1), cols = 1:2),
                    wrap_text = TRUE, vertical = "top")
  wb$set_row_heights(HOJA_VERSION, rows = seq_len(nrow(datos)) + 1L,
                     heights = altos_fila(list(datos$Campo, datos$Valor), c(24, 90)))
  invisible(wb)
}
