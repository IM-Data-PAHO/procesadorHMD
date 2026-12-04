MARCA_NEGRITA <- "**"

#' Turn Excel text runs into text with bold markers
#'
#' Receives the runs of one cell as two parallel vectors: the text of each run
#' and whether it is bold. Drops empty runs, merges neighboring runs with the
#' same formatting (Excel splits runs for reasons unrelated to formatting), and
#' wraps each bold piece in `**`. Spaces at the edges of a bold piece are moved
#' outside the markers, and a bold piece made only of spaces is kept as plain
#' text, so the result never contains `** text **` or `****`.
#'
#' @param textos Character vector with the text of each run.
#' @param negritas Logical vector, `TRUE` for bold runs.
#' @return A single string, e.g. `"El organigrama **no incluye** nada."`.
#' @keywords internal
#' @noRd
segmentos_a_marcado <- function(textos, negritas) {
  conservar <- nzchar(textos)
  textos <- textos[conservar]
  negritas <- negritas[conservar]
  if (!length(textos)) return("")
  grupo <- cumsum(c(TRUE, negritas[-1] != negritas[-length(negritas)]))
  t <- vapply(split(textos, grupo), paste, character(1), collapse = "")
  b <- vapply(split(negritas, grupo), `[`, logical(1), 1)
  salida <- character(length(t))
  for (i in seq_along(t)) {
    if (!b[i] || !grepl("\\S", t[i], perl = TRUE)) {
      salida[i] <- t[i]
      next
    }
    m <- regmatches(t[i], regexec("(?s)^(\\s*)(.*?)(\\s*)$", t[i], perl = TRUE))[[1]]
    salida[i] <- paste0(m[2], MARCA_NEGRITA, m[3], MARCA_NEGRITA, m[4])
  }
  paste(salida, collapse = "")
}

#' Split text with bold markers into segments
#'
#' Inverse of the conversion from runs: splitting on `**` gives pieces that
#' alternate plain, bold, plain, and so on, starting with plain. Empty pieces
#' are dropped. With an odd number of markers, the text after the last marker
#' is treated as bold; the validator rejects such texts earlier.
#'
#' @param x A single text with bold marked as `**text**`.
#' @return Data frame with columns `texto` and `negrita`.
#' @export
marcado_a_segmentos <- function(x) {
  if (is.na(x) || !nzchar(x)) return(data.frame(texto = character(), negrita = logical()))
  partes <- strsplit(x, MARCA_NEGRITA, fixed = TRUE)[[1]]
  negrita <- seq_along(partes) %% 2 == 0
  conservar <- nzchar(partes)
  data.frame(texto = partes[conservar], negrita = negrita[conservar])
}

#' Remove bold markers
#'
#' @param x Character vector.
#' @return Character vector without `**`.
#' @export
quitar_marcas <- function(x) gsub(MARCA_NEGRITA, "", x, fixed = TRUE)

#' Check that bold markers are paired
#'
#' @param x Character vector.
#' @return Logical vector, `TRUE` when the text has an even number of `**`.
#' @keywords internal
#' @noRd
marcas_balanceadas <- function(x) {
  n <- lengths(regmatches(x, gregexpr(MARCA_NEGRITA, x, fixed = TRUE)))
  n %% 2 == 0
}

#' Convert Excel string XML into text with bold markers
#'
#' Parses the XML of a shared string (`<si>`) or an inline string (`<is>`).
#' Plain strings hold their text in a single `<t>`; formatted strings hold a
#' sequence of runs (`<r>`), each with optional properties (`<rPr>`) and text.
#'
#' A run is bold when its properties contain `<b>`. Excel writes that element
#' in three forms: `<b/>` (bold; no `val` attribute, so `xml_attr()` returns
#' `NA`), `<b val="1"/>` or `<b val="true"/>` (bold), and `<b val="0"/>` or
#' `<b val="false"/>` (explicitly not bold, used to cancel inherited bold).
#' Hence a run is bold when `val` is absent or is not a false value.
#'
#' @param xml Character vector of `<si>` or `<is>` XML strings.
#' @return Character vector of texts with bold marked as `**text**`.
#' @keywords internal
#' @noRd
xml_a_marcado <- function(xml) {
  vapply(xml, function(s) {
    if (is.na(s) || !nzchar(s)) return("")
    doc <- xml2::read_xml(s)
    xml2::xml_ns_strip(doc)
    corridas <- xml2::xml_find_all(doc, "./r")
    if (!length(corridas)) {
      return(paste(xml2::xml_text(xml2::xml_find_all(doc, "./t")), collapse = ""))
    }
    textos <- vapply(corridas, function(r) {
      paste(xml2::xml_text(xml2::xml_find_all(r, "./t")), collapse = "")
    }, character(1))
    negritas <- vapply(corridas, function(r) {
      b <- xml2::xml_find_first(r, "./rPr/b")
      if (inherits(b, "xml_missing")) return(FALSE)
      v <- xml2::xml_attr(b, "val")
      is.na(v) || !(v %in% c("0", "false"))
    }, logical(1))
    segmentos_a_marcado(textos, negritas)
  }, character(1), USE.NAMES = FALSE)
}

#' Convert text with bold markers into Excel rich text
#'
#' Builds one run per segment with [openxlsx2::fmt_txt()], all with the same
#' font and size so bold and plain runs look alike apart from the weight. The
#' runs are joined with `+` and returned with `unclass()`: `as.character()` on
#' an `fmt_txt` object returns only its plain text, which would drop the bold.
#'
#' @param x Character vector with bold marked as `**text**`.
#' @param fuente Font name.
#' @param tamano Font size.
#' @return Character vector of run XML, ready for `wb_add_data()`; empty texts
#'   stay `""`.
#' @keywords internal
#' @noRd
marcado_a_texto_rico <- function(x, fuente = FUENTE_BASE, tamano = TAMANO_BASE) {
  vapply(x, function(s) {
    if (is.na(s) || !nzchar(s)) return("")
    seg <- marcado_a_segmentos(s)
    partes <- Map(function(t, b) {
      openxlsx2::fmt_txt(t, bold = b, font = fuente, size = tamano)
    }, seg$texto, seg$negrita)
    unclass(Reduce(`+`, partes))
  }, character(1), USE.NAMES = FALSE)
}

#' Read the cells of a sheet as text with bold markers
#'
#' `openxlsx2::wb_to_df()` returns plain values and loses bold inside a cell,
#' so this function reads the workbook's internal cell table
#' (`worksheets[[i]]$sheet_data$cc`, one row per cell) and converts each cell
#' according to its type (`c_t`): shared strings (`"s"`, where `v` is a 0-based
#' index into `wb$sharedStrings`; Excel saves text this way), inline strings
#' (`"inlineStr"`, XML in `is`; `openxlsx2` writes text this way), booleans
#' (`"b"`), and numbers or formula results (stored value in `v`). It relies on
#' `openxlsx2` internals; the test with a file saved in Excel guards against
#' changes in future versions.
#'
#' @param wb Workbook loaded with [openxlsx2::wb_load()].
#' @param hoja Sheet name.
#' @return Data frame with columns `fila`, `col` and `texto`.
#' @keywords internal
#' @noRd
leer_celdas <- function(wb, hoja) {
  i <- wb$validate_sheet(hoja)
  cc <- wb$worksheets[[i]]$sheet_data$cc
  if (is.null(cc) || !nrow(cc)) {
    return(data.frame(fila = integer(), col = integer(), texto = character()))
  }
  tipo <- cc$c_t
  v <- cc$v
  texto <- ifelse(is.na(v), "", v)
  compartidas <- tipo == "s" & !vacio(v)
  if (any(compartidas)) {
    texto[compartidas] <- xml_a_marcado(wb$sharedStrings[as.integer(v[compartidas]) + 1L])
  }
  en_linea <- tipo == "inlineStr"
  if (any(en_linea)) texto[en_linea] <- xml_a_marcado(cc$is[en_linea])
  booleanas <- tipo == "b"
  texto[booleanas] <- ifelse(texto[booleanas] == "1", "TRUE", "FALSE")
  data.frame(
    fila = as.integer(cc$row_r),
    col = openxlsx2::col2int(cc$c_r),
    texto = texto
  )
}

#' Arrange cell texts into a matrix
#'
#' Turns the long output of `leer_celdas()` into a matrix indexed by row and
#' column number, so a cell can be read as `m[fila, col]`. Cells outside the
#' requested size are ignored; missing cells are `""`.
#'
#' @param celdas Data frame returned by `leer_celdas()`.
#' @param n_filas,n_cols Matrix size; by default, the last used row and column.
#' @return Character matrix.
#' @keywords internal
#' @noRd
matriz_celdas <- function(celdas, n_filas = max(c(celdas$fila, 0L)), n_cols = max(c(celdas$col, 0L))) {
  m <- matrix("", n_filas, n_cols)
  ok <- celdas$fila <= n_filas & celdas$col <= n_cols
  m[cbind(celdas$fila[ok], celdas$col[ok])] <- celdas$texto[ok]
  m
}
