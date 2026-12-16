#' @include libro_leer.R adaptaciones.R
NULL

#' Check one answer workbook against the approved definition
#'
#' The reader stops when the workbook is no longer a workbook this package
#' can read. This check is the next layer: the question rows still have to be
#' the approved questions, the dropdowns have to be the approved lists, and a
#' required reason has to be present. It collects every problem instead of
#' stopping at the first one.
#'
#' A territory or a facility that is not on the metadata list is a warning.
#' Consolidation can add it when the batch agrees. A code used at the wrong
#' level is an error. The national sheet's code has to be the country in
#' Metadatos, and there has to be one national sheet. The tool version has to
#' be present and equal to the definition. A workbook with no country and no
#' adaptation id is the vanilla workbook, and `adaptacion` has to be `NULL`.
#' Question text and descriptors may differ from the original when "Motivo de
#' la adaptación" is filled. The component, the subcomponent, the suggested
#' evidence and the reference documents still have to match.
#'
#' @param archivo Path to an answer workbook.
#' @param def The `hmd_definicion` the workbook claims to use.
#' @param adaptacion Optional `hmd_adaptacion`. Substitutions change the text
#'   the question rows are allowed to carry.
#' @param fallar Stop after listing every error. `FALSE` returns them so a
#'   batch can report every workbook together.
#' @return A list with `errores` and `avisos`. When `fallar` is `TRUE` and
#'   there is an error, the function stops instead of returning.
#' @export
validar_carga <- function(archivo, def, adaptacion = NULL, fallar = TRUE) {
  stopifnot(inherits(def, "hmd_definicion"))
  if (!is.null(adaptacion)) stopifnot(inherits(adaptacion, "hmd_adaptacion"))
  lay <- layout_libro()
  leido <- leer_libro_respuestas(archivo, def, adaptacion)
  wb <- openxlsx2::wb_load(archivo)
  errores <- character()
  avisos <- character()
  anotar <- function(...) errores <<- c(errores, paste0(...))
  avisar <- function(...) avisos <<- c(avisos, paste0(...))

  version <- leido$metadatos$version %||% ""
  if (!nzchar(version)) {
    anotar("El libro no tiene versión de la herramienta.")
  } else if (version != def$version$id) {
    anotar("El libro es de la versión «", version, "» y la definición aprobada es «",
           def$version$id, "».")
  }
  vainilla <- !nzchar(leido$metadatos$pais %||% "") && !nzchar(leido$metadatos$id_adaptacion %||% "")
  if (vainilla && !is.null(adaptacion)) {
    anotar("Este libro no tiene adaptación. La validación admite adaptacion = NULL solamente.")
    adaptacion <- NULL
  }

  hojas <- setdiff(openxlsx2::wb_get_sheet_names(wb), unlist(lay$hojas_fijas))
  infos <- stats::setNames(lapply(hojas, function(h) leer_bloques(wb, h, lay)), hojas)
  nacionales <- hojas[vapply(infos, function(x) identical(x$nivel, "nacional"), logical(1))]
  if (length(nacionales) != 1L) {
    anotar("Tiene que haber una sola hoja nacional; hay ", length(nacionales),
           if (length(nacionales)) paste0(" (", paste(nacionales, collapse = ", "), ").") else ".")
  }
  pais <- leido$metadatos$pais %||% ""
  lt <- lay$territorio
  for (hoja in nacionales) {
    cab <- tabla_layout(lt$encabezado)
    codigo <- celda(infos[[hoja]]$matriz, cab$fila[cab$campo == "codigo_territorio"], lt$col_valor)
    if (nzchar(pais) && codigo != pais) {
      anotar("La hoja «", hoja, "» dice país «", codigo, "» y Metadatos dice «", pais, "».")
    }
  }

  lista <- leido$territorios
  revisar_codigo <- function(codigo, nivel, donde) {
    if (!nzchar(codigo)) return()
    esta <- lista$codigo == codigo
    if (!any(esta)) {
      avisar(donde, " «", codigo, "» no está en la lista de territorios.")
      return()
    }
    if (!identical(lista$nivel[which(esta)[1]], nivel)) {
      anotar(donde, " «", codigo, "» figura como ", lista$nivel[which(esta)[1]],
             " en la lista y se usa como ", nivel, ".")
    }
  }
  for (hoja in hojas) {
    info <- infos[[hoja]]
    if (identical(info$nivel, "subnacional")) {
      cab <- tabla_layout(lt$encabezado)
      codigo <- celda(info$matriz, cab$fila[cab$campo == "codigo_territorio"], lt$col_valor)
      revisar_codigo(codigo, "subnacional", paste0("La hoja «", hoja, "», código"))
    }
    if (identical(info$nivel, "local")) {
      for (b in info$bloques) {
        fila_codigo <- b$campos[["codigo_territorio"]]
        if (is.null(fila_codigo) || is.na(fila_codigo)) next
        revisar_codigo(celda(info$matriz, fila_codigo, lt$col_valor), "local",
                       paste0("La hoja «", hoja, "», establecimiento"))
      }
    }
    revisar_preguntas_hoja(info, hoja, lay, def, adaptacion, anotar)
  }
  revisar_razones(leido, lay, anotar)

  if (isTRUE(fallar) && length(errores)) {
    detener("El libro ", basename(archivo), " no pasó la validación:\n",
            paste("-", errores, collapse = "\n"))
  }
  list(errores = errores, avisos = avisos)
}

#' Compare one sheet's question rows with the definition
#'
#' @param info Result of [leer_bloques()].
#' @param hoja Sheet name.
#' @param lay Workbook layout.
#' @param def Approved definition.
#' @param adaptacion Adaptation, or `NULL`.
#' @param anotar Function that records an error.
#' @keywords internal
#' @noRd
revisar_preguntas_hoja <- function(info, hoja, lay, def, adaptacion, anotar) {
  cols <- tabla_layout(lay$territorio$columnas)
  col <- function(campo) match(campo, cols$campo)
  m <- info$matriz
  for (b in info$bloques) {
    preg <- b$preguntas
    if (!nrow(preg)) next
    for (i in seq_len(nrow(preg))) {
      id <- preg$id[i]
      fila <- preg$fila[i]
      ref <- paste0("En la hoja «", hoja, "», celda ", openxlsx2::int2col(col("id_pregunta")), fila)
      p <- def$preguntas[def$preguntas$id == id, , drop = FALSE]
      if (!nrow(p)) {
        anotar(ref, ": «", id, "» no es una pregunta de la definición aprobada.")
        next
      }
      if (!identical(p$nivel[1], info$nivel)) {
        anotar(ref, ": ", id, " es de nivel ", p$nivel[1], " y la hoja es ", info$nivel, ".")
      }
      for (campo in c("componente", "subcomponente", "evidencia_sugerida", "documentos_referencia")) {
        esperado <- p[[campo]][1] %||% ""
        leido_campo <- celda(m, fila, col(campo))
        if (!identical(texto_comparable(leido_campo), texto_comparable(esperado))) {
          anotar("En la hoja «", hoja, "», celda ", openxlsx2::int2col(col(campo)), fila,
                 " (", id, ", ", campo, ") no coincide con la definición aprobada.")
        }
      }
      base_txt <- textos_base_pregunta(def, adaptacion, id, info$nivel)
      diferencia <- FALSE
      if (!is.null(base_txt)) {
        for (campo in CAMPOS_TEXTO_PREGUNTA) {
          if (!identical(texto_comparable(celda(m, fila, col(campo))), texto_comparable(base_txt[[campo]]))) {
            diferencia <- TRUE
          }
        }
      }
      if (diferencia && !nzchar(celda(m, fila, col("motivo_adaptacion")))) {
        anotar("En la hoja «", hoja, "», la pregunta ", id,
               " cambia el texto y no tiene motivo de la adaptación.")
      }
      puntaje <- celda(m, fila, col("puntaje"))
      if (nzchar(puntaje) && !puntaje %in% lay$listas$puntaje) {
        anotar("En la hoja «", hoja, "», celda ", openxlsx2::int2col(col("puntaje")), fila,
               ": «", puntaje, "» no es un puntaje de la lista.")
      }
      estado <- celda(m, fila, col("estado"))
      if (nzchar(estado) && !estado %in% lay$listas$estado) {
        anotar("En la hoja «", hoja, "», celda ", openxlsx2::int2col(col("estado")), fila,
               ": «", estado, "» no es un estado de la lista.")
      }
      operacion <- celda(m, fila, col("operacion"))
      if (nzchar(operacion) && !operacion %in% lay$listas$operacion) {
        anotar("En la hoja «", hoja, "», celda ", openxlsx2::int2col(col("operacion")), fila,
               ": «", operacion, "» no es una operación de la lista.")
      }
    }
  }
}

#' Excluida requires a reason
#'
#' The adaptation-row reason is checked while walking the sheet, because the
#' reader does not keep the row number of an empty reason that failed.
#'
#' @param leido Result of [leer_libro_respuestas()].
#' @param lay Workbook layout.
#' @param anotar Function that records an error.
#' @keywords internal
#' @noRd
revisar_razones <- function(leido, lay, anotar) {
  r <- leido$respuestas
  if (!nrow(r)) return()
  falta <- r$estado == "excluida" & !nzchar(r$motivo)
  falta[is.na(falta)] <- FALSE
  for (i in which(falta)) {
    anotar("En la hoja «", r$hoja[i], "», la pregunta ", r$id_pregunta[i],
           " está excluida y no tiene motivo.")
  }
}

#' Text used to decide that two wordings are the same
#'
#' Bold markers and spacing differences are not a change of the question.
#'
#' @param x Cell text or definition text.
#' @return Normalized plain text.
#' @keywords internal
#' @noRd
texto_comparable <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  normalizar_texto(quitar_marcas(x))
}
