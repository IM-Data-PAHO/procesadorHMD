NIVELES <- c("nacional", "subnacional", "local")
PREFIJO_NIVEL <- c(nacional = "N", subnacional = "S", local = "L")
CAMPOS_DESCRIPTORES <- paste0("nivel_", 1:5)
CAMPOS_TEXTO_PREGUNTA <- c("pregunta", CAMPOS_DESCRIPTORES)
ESTADOS_TRADUCCION <- c("pendiente", "borrador", "revisada", "desactualizada")
ESTADOS_ID <- c("vigente", "retirado")
FUENTE_BASE <- "Calibri"
TAMANO_BASE <- 10

#' Default for empty values
#'
#' Returns `b` when `a` is `NULL` or has length zero, and `a` otherwise. Used
#' for optional fields read from YAML, which arrive as `NULL` when absent.
#'
#' @param a Value to check.
#' @param b Fallback value.
#' @keywords internal
#' @noRd
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

#' Normalize whitespace in text
#'
#' Unifies line breaks, collapses repeated spaces, removes spaces at the start
#' and end of each line and before punctuation, and limits consecutive blank
#' lines to one.
#'
#' @param x Character vector.
#' @return Normalized character vector; `NA` becomes `""`.
#' @export
normalizar_texto <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- gsub("\r\n?", "\n", x)
  x <- gsub("\u00a0", " ", x, fixed = TRUE)
  x <- gsub("[ \t]+", " ", x)
  x <- gsub(" *\n *", "\n", x)
  x <- gsub(" +([,;:.)])", "\\1", x)
  x <- gsub("\\( +", "(", x)
  x <- gsub("\n{3,}", "\n\n", x)
  trimws(x)
}

#' Short fingerprint of a text
#'
#' @param x Character vector.
#' @return Vector with the first 10 characters of the SHA-1 of each text.
#' @export
huella <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  vapply(x, function(s) substr(digest::digest(s, algo = "sha1", serialize = FALSE), 1, 10),
         character(1), USE.NAMES = FALSE)
}

#' Detect empty values
#'
#' @param x Character vector.
#' @return Logical vector, `TRUE` for `NA` and for strings that are empty or
#'   contain only whitespace.
#' @keywords internal
#' @noRd
vacio <- function(x) is.na(x) | !nzchar(trimws(x))

#' Split delimited strings into lists
#'
#' Used for cells that hold several values, such as glossary variants written
#' as `"a; b; c"` in the catalog.
#'
#' @param x Character vector.
#' @param sep Separator.
#' @return List of character vectors, trimmed and without empty items.
#' @keywords internal
#' @noRd
separar_lista <- function(x, sep = ";") {
  lapply(as.character(x), function(s) {
    if (is.na(s) || !nzchar(trimws(s))) return(character())
    p <- trimws(strsplit(s, sep, fixed = TRUE)[[1]])
    p[nzchar(p)]
  })
}

#' Join lists into delimited strings
#'
#' Inverse of `separar_lista()`, used when writing list fields into a single
#' catalog cell.
#'
#' @param x List of character vectors.
#' @param sep Separator.
#' @return Character vector with one string per list element.
#' @keywords internal
#' @noRd
unir_lista <- function(x, sep = "; ") {
  vapply(x, function(v) paste(v, collapse = sep), character(1), USE.NAMES = FALSE)
}

#' Stop with a message and no call information
#'
#' The pasted message is shown to users as is, without the R call that raised it.
#'
#' @param ... Parts of the message, pasted without separators.
#' @keywords internal
#' @noRd
detener <- function(...) stop(paste0(...), call. = FALSE)
