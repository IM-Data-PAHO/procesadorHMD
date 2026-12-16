#' @include adaptaciones.R libro_leer.R
NULL

#' Build an adaptation from a consolidated answer workbook
#'
#' Reads the question rows, the new questions and the territory list. A cell
#' that matches the original text, after substitutions, is not an adaptation. It
#' does not compare them with the adaptation already on file: the technical
#' team decides whether the file it writes replaces the country's adaptation.
#' The glossary is not read. The workbook locks it, and only the authors
#' change it, in the catalog.
#'
#' Each entry keeps the status written in "Estado de adaptación". An entry
#' with wording and no status is `propuesta`. The same question with different
#' wording, or with different statuses, on different territories stops the
#' function: an adaptation has one wording per question, and that disagreement
#' belongs to the consolidation's conflict sheet.
#'
#' The result is marked as having no glossary. [escribir_adaptacion()] then
#' refuses `con_glosario = TRUE`, so saving it cannot replace the country's
#' glossary file. [generar_catalogo()] also refuses this result: read the
#' saved adaptation back with [leer_adaptacion()], which reunites the glossary
#' file, and pass that object.
#'
#' @param archivo Path to a consolidated answer workbook.
#' @param def The approved `hmd_definicion`. Cells that match its text, after
#'   substitutions, are not adaptations.
#' @param adaptacion Optional `hmd_adaptacion`. Only its substitutions are
#'   applied before that comparison.
#' @return An `hmd_adaptacion`. Its id is the workbook's adaptation id; saving
#'   it computes a new id from the content.
#' @export
extraer_adaptacion <- function(archivo, def, adaptacion = NULL) {
  stopifnot(inherits(def, "hmd_definicion"))
  if (!is.null(adaptacion)) stopifnot(inherits(adaptacion, "hmd_adaptacion"))
  l <- leer_libro_respuestas(archivo, def, adaptacion)
  r <- l$respuestas
  textos <- c("pregunta_adaptada", paste0("nivel_", 1:5, "_adaptado"))
  problemas <- character()
  filas <- list()
  for (id in unique(r$id_pregunta[nzchar(r$id_pregunta)])) {
    sub <- r[r$id_pregunta == id, ]
    con_texto <- rowSums(as.data.frame(sub[textos]) != "") > 0
    sub <- sub[con_texto, , drop = FALSE]
    if (!nrow(sub)) next
    firma <- apply(as.data.frame(sub[c(textos, "motivo_adaptacion")]), 1, paste, collapse = "\t")
    if (length(unique(firma)) > 1) {
      problemas <- c(problemas, paste0("La pregunta ", id, " tiene redacciones distintas en: ",
                                       paste(unique(sub$hoja), collapse = ", "), "."))
      next
    }
    estados <- canon_estado_adaptacion(sub$estado_adaptacion)
    estados[!nzchar(sub$estado_adaptacion)] <- "propuesta"
    desconocido <- is.na(estados) & nzchar(sub$estado_adaptacion)
    if (any(desconocido)) {
      problemas <- c(problemas, paste0("La pregunta ", id, " tiene un estado de adaptación desconocido: «",
                                       unique(sub$estado_adaptacion[desconocido]), "»."))
      next
    }
    if (length(unique(estados)) > 1) {
      problemas <- c(problemas, paste0("La pregunta ", id, " tiene estados de adaptación distintos: ",
                                       paste(unique(estados), collapse = ", "), "."))
      next
    }
    una <- sub[1, ]
    filas[[length(filas) + 1]] <- data.frame(
      id_pregunta = id, pregunta = una$pregunta_adaptada, nivel_1 = una$nivel_1_adaptado,
      nivel_2 = una$nivel_2_adaptado, nivel_3 = una$nivel_3_adaptado, nivel_4 = una$nivel_4_adaptado,
      nivel_5 = una$nivel_5_adaptado, motivo = una$motivo_adaptacion, estado = estados[1],
      stringsAsFactors = FALSE)
  }

  pn <- l$preguntas_nuevas
  nuevas <- list()
  if (nrow(pn)) {
    pn <- pn[nzchar(pn$id_temporal) | nzchar(pn$pregunta), , drop = FALSE]
    repetidos <- unique(pn$id_temporal[duplicated(pn$id_temporal) & nzchar(pn$id_temporal)])
    if (length(repetidos)) {
      problemas <- c(problemas, paste0("ID temporal repetido en Preguntas nuevas: ", repetidos, "."))
    }
    for (i in seq_len(nrow(pn))) {
      estado <- canon_estado_adaptacion(pn$estado_adaptacion[i])
      if (!nzchar(pn$estado_adaptacion[i])) estado <- "propuesta"
      if (is.na(estado)) {
        problemas <- c(problemas, paste0("La pregunta nueva ", pn$id_temporal[i],
                                         " tiene un estado de adaptación desconocido: «", pn$estado_adaptacion[i], "»."))
        next
      }
      nuevas[[length(nuevas) + 1]] <- data.frame(
        id = pn$id_temporal[i], nivel = pn$nivel[i], componente = pn$componente[i],
        subcomponente = pn$subcomponente[i], territorio = pn$territorio[i], pregunta = pn$pregunta[i],
        nivel_1 = pn$nivel_1[i], nivel_2 = pn$nivel_2[i], nivel_3 = pn$nivel_3[i],
        nivel_4 = pn$nivel_4[i], nivel_5 = pn$nivel_5[i], reemplaza_a = pn$reemplaza_a[i],
        motivo = pn$motivo[i], propuesta_por = pn$propuesta_por[i], estado = estado,
        stringsAsFactors = FALSE)
    }
  }
  if (length(problemas)) {
    detener("No se puede extraer la adaptación:\n", paste("-", problemas, collapse = "\n"))
  }
  meta <- l$metadatos
  tr <- l$territorios
  adaptacion <- nueva_adaptacion(
    id = meta$id_adaptacion %||% "", pais = meta$pais %||% "", nombre_pais = meta$nombre_pais %||% "",
    version_base = meta$version %||% "",
    territorios = if (nrow(tr)) tr[nzchar(tr$codigo), c("nivel", "codigo", "nombre", "tipo", "codigo_superior")] else NULL,
    preguntas = if (length(filas)) do.call(rbind, filas) else NULL,
    preguntas_nuevas = if (length(nuevas)) do.call(rbind, nuevas) else NULL
  )
  attr(adaptacion, "sin_glosario") <- TRUE
  adaptacion
}
