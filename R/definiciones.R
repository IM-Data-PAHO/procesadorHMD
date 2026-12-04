#' @include utils.R
NULL

COLUMNAS <- list(
  componentes = c("codigo", "nombre", "orden"),
  subcomponentes = c("codigo", "nivel", "componente", "nombre", "orden"),
  preguntas = c("id", "nivel", "componente", "subcomponente", "orden", CAMPOS_TEXTO_PREGUNTA,
                "evidencia_sugerida", "documentos_referencia",
                "reemplaza_a", "nota_cambio"),
  glosario = c("id", "termino", "variantes", "grupo", "definicion", "fuente"),
  registro_ids = c("id", "tipo", "estado", "version_alta", "version_baja"),
  notas_version = c("objeto", "campo", "antes", "despues", "motivo"),
  traduccion_textos = c("objeto", "campo", "texto", "estado", "huella"),
  traduccion_glosario = c("id", "termino", "variantes", "definicion", "estado", "huella"),
  territorios = c("nivel", "codigo", "nombre", "tipo", "codigo_superior")
)

CAMPOS_VERSION <- c("id", "nombre", "version_anterior", "estado", "fecha", "idioma_fuente", "idiomas", "notas")

#' Give a table the standard columns, types and row order
#'
#' Every table in a definition goes through this function, whatever its
#' source (V3, YAML or catalog), so that two definitions with the same content
#' are `identical()`. Missing columns are added empty, `orden` becomes integer,
#' `variantes` becomes a list of character vectors, every other column becomes
#' character with `NA` replaced by `""`, and rows are sorted with
#' `ordenar_tabla()`.
#'
#' @param df Data frame, or `NULL` for an empty table.
#' @param tipo Table name, one of `names(COLUMNAS)`.
#' @return Tibble with the columns of `COLUMNAS[[tipo]]`.
#' @keywords internal
#' @noRd
normalizar_tabla <- function(df, tipo) {
  cols <- COLUMNAS[[tipo]]
  if (is.null(df)) df <- data.frame()
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  n <- nrow(df)
  salida <- lapply(cols, function(col) {
    v <- if (col %in% names(df)) df[[col]] else NULL
    if (col == "orden") {
      if (is.null(v)) return(integer(n))
      return(as.integer(v))
    }
    if (col == "variantes") {
      if (is.null(v)) return(rep(list(character()), n))
      if (!is.list(v)) v <- separar_lista(v)
      return(lapply(v, function(x) {
        x <- as.character(unlist(x))
        x[!is.na(x) & nzchar(x)]
      }))
    }
    if (is.null(v)) return(rep("", n))
    v <- as.character(v)
    v[is.na(v)] <- ""
    v
  })
  names(salida) <- cols
  tb <- tibble::as_tibble(salida)
  ordenar_tabla(tb, tipo)
}

#' Sort the rows of a table in canonical order
#'
#' Components by order; subcomponents and questions by level and order;
#' glossary, registry and glossary translations by ID; text translations by
#' object and field. Sorting uses the `"radix"` method, which does not depend
#' on the locale, so results are the same on every machine. Release notes keep
#' their original order.
#'
#' @param tb Tibble.
#' @param tipo Table name, one of `names(COLUMNAS)`.
#' @return The sorted tibble.
#' @keywords internal
#' @noRd
ordenar_tabla <- function(tb, tipo) {
  if (!nrow(tb)) return(tb)
  o <- switch(tipo,
    componentes = order(tb$orden, tb$codigo, method = "radix"),
    subcomponentes = order(match(tb$nivel, NIVELES), tb$orden, tb$codigo, method = "radix"),
    preguntas = order(match(tb$nivel, NIVELES), tb$orden, tb$id, method = "radix"),
    glosario = order(tb$id, method = "radix"),
    registro_ids = order(tb$id, method = "radix"),
    traduccion_glosario = order(tb$id, method = "radix"),
    traduccion_textos = order(tb$objeto, orden_campo(tb$campo), method = "radix"),
    seq_len(nrow(tb))
  )
  tb <- tb[o, , drop = FALSE]
  rownames(tb) <- NULL
  tb
}

#' Give version metadata the standard fields
#'
#' @param v List with any of the fields in `CAMPOS_VERSION`.
#' @return List with every field of `CAMPOS_VERSION`: `idiomas` as a character
#'   vector, the rest as single strings (`""` when missing).
#' @keywords internal
#' @noRd
normalizar_version <- function(v) {
  v <- v %||% list()
  salida <- lapply(CAMPOS_VERSION, function(campo) {
    x <- v[[campo]]
    if (campo == "idiomas") {
      x <- as.character(unlist(x))
      return(x[!is.na(x) & nzchar(x)])
    }
    if (is.null(x) || length(x) == 0 || is.na(x[1])) "" else as.character(x[1])
  })
  names(salida) <- CAMPOS_VERSION
  salida
}

#' Give translations the standard structure
#'
#' Normalizes the `textos` and `glosario` tables of each language, sorts the
#' languages by code, and drops languages with no entries, so that a language
#' without translations is represented the same way whatever the source.
#'
#' @param tr Named list, one element per language code.
#' @return Named list of `list(textos, glosario)`.
#' @keywords internal
#' @noRd
normalizar_traducciones <- function(tr) {
  tr <- tr %||% list()
  if (!length(tr)) return(list())
  idiomas <- sort(names(tr))
  salida <- lapply(idiomas, function(l) {
    list(
      textos = normalizar_tabla(tr[[l]]$textos, "traduccion_textos"),
      glosario = normalizar_tabla(tr[[l]]$glosario, "traduccion_glosario")
    )
  })
  names(salida) <- idiomas
  vacios <- vapply(salida, function(x) !nrow(x$textos) && !nrow(x$glosario), logical(1))
  if (all(vacios)) return(list())
  salida[!vacios]
}

#' Build a tool definition
#'
#' A definition holds everything that describes a version: version metadata,
#' components, subcomponents, questions for the three levels, glossary,
#' translations, ID registry and release notes.
#'
#' @param version List with `id`, `nombre`, `version_anterior`, `estado`,
#'   `fecha`, `idioma_fuente`, `idiomas` and `notas`.
#' @param componentes,subcomponentes,preguntas,glosario,registro_ids,notas_version
#'   Data frames with the columns of each table.
#' @param traducciones List with one element per language, each with `textos`
#'   and `glosario`.
#' @return An object of class `hmd_definicion`.
#' @export
nueva_definicion <- function(version = list(), componentes = NULL, subcomponentes = NULL,
                             preguntas = NULL, glosario = NULL, registro_ids = NULL,
                             notas_version = NULL, traducciones = list()) {
  structure(
    list(
      version = normalizar_version(version),
      componentes = normalizar_tabla(componentes, "componentes"),
      subcomponentes = normalizar_tabla(subcomponentes, "subcomponentes"),
      preguntas = normalizar_tabla(preguntas, "preguntas"),
      glosario = normalizar_tabla(glosario, "glosario"),
      registro_ids = normalizar_tabla(registro_ids, "registro_ids"),
      notas_version = normalizar_tabla(notas_version, "notas_version"),
      traducciones = normalizar_traducciones(traducciones)
    ),
    class = "hmd_definicion"
  )
}

#' Print a summary of a definition
#'
#' Shows the version ID and state, and counts of questions per level,
#' components, subcomponents, glossary terms, registry IDs and languages.
#'
#' @param x An `hmd_definicion` object.
#' @param ... Unused.
#' @export
print.hmd_definicion <- function(x, ...) {
  cat("Definición HMD-PAI:", x$version$id, paste0("(", x$version$estado, ")"), "\n")
  por_nivel <- table(factor(x$preguntas$nivel, levels = NIVELES))
  cat("  Preguntas:", paste(sprintf("%s %d", names(por_nivel), as.integer(por_nivel)), collapse = ", "), "\n")
  cat("  Componentes:", nrow(x$componentes), " Subcomponentes:", nrow(x$subcomponentes), "\n")
  cat("  Glosario:", nrow(x$glosario), "términos  Registro de IDs:", nrow(x$registro_ids), "\n")
  cat("  Traducciones:", if (length(x$traducciones)) paste(names(x$traducciones), collapse = ", ") else "ninguna", "\n")
  invisible(x)
}

#' Position of a translatable field
#'
#' Gives the fields a fixed order (`nombre`, `pregunta`, `nivel_1` to
#' `nivel_5`) for sorting translation rows.
#'
#' @param campo Character vector of field names.
#' @return Integer vector of positions.
#' @keywords internal
#' @noRd
orden_campo <- function(campo) match(campo, c("nombre", CAMPOS_TEXTO_PREGUNTA))

#' List the source texts that can be translated
#'
#' One row per non-empty text: component names, then subcomponent names, then
#' each question's text and descriptors, in the definition's order. This is the
#' list of rows on each translation sheet of the catalog. The local helper
#' `bloque()` builds the rows of one group with its sort keys.
#'
#' @param def An `hmd_definicion` object.
#' @return Data frame with columns `objeto` (code or ID), `campo` and `texto`.
#' @keywords internal
#' @noRd
textos_traducibles <- function(def) {
  bloque <- function(objeto, campo, texto, b) {
    if (!length(objeto)) return(NULL)
    data.frame(objeto = objeto, campo = campo, texto = texto, bloque = b, orden_obj = seq_along(objeto))
  }
  p <- def$preguntas
  filas <- c(
    list(bloque(def$componentes$codigo, "nombre", def$componentes$nombre, 1L),
         bloque(def$subcomponentes$codigo, "nombre", def$subcomponentes$nombre, 2L)),
    lapply(CAMPOS_TEXTO_PREGUNTA, function(campo) bloque(p$id, campo, p[[campo]], 3L))
  )
  t <- do.call(rbind, filas)
  if (is.null(t)) return(data.frame(objeto = character(), campo = character(), texto = character()))
  t <- t[order(t$bloque, t$orden_obj, orden_campo(t$campo)), c("objeto", "campo", "texto")]
  t <- t[!vacio(t$texto), , drop = FALSE]
  rownames(t) <- NULL
  t
}

#' Fingerprint of a glossary entry
#'
#' Covers the term and its definition together, so a translation becomes
#' outdated when either changes in the source language.
#'
#' @param termino,definicion Character vectors.
#' @return Character vector of fingerprints.
#' @keywords internal
#' @noRd
huella_glosario <- function(termino, definicion) huella(paste(termino, definicion, sep = "\n"))
