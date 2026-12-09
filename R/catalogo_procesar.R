#' @include definiciones.R
NULL

#' Assign IDs to a catalog and map it to the previous version
#'
#' Authors keep an existing question's ID when it is the same question, and
#' leave the ID empty when the row is new. This function assigns the next free
#' ID of that level, retires questions that were in the previous version and
#' are absent now, and builds the version-to-version map. IDs already in the
#' registry are never reused, including retired ones.
#'
#' The map has one row per question that stayed (`igual`), each new question
#' (`nueva`), each question present before and absent now (`retirada`), and
#' each ID named in `reemplaza_a` (`reemplaza`). That last kind is what makes
#' a many-to-many link. The registry and `reemplaza_a` remain the source of
#' the link; the CSV is the copy written for comparison. It does not belong
#' in `definiciones/mapeos/`, which is only for older or external formats.
#'
#' Glossary IDs are left as the catalog has them. [leer_catalogo()] is not
#' changed: it still reads the workbook as written.
#'
#' @param catalogo The edited catalog, as an `hmd_definicion` returned by
#'   [leer_catalogo()].
#' @param anterior The previous version, as an `hmd_definicion`.
#' @param archivo_mapeo Path of the CSV to write. Omit it to only return the
#'   map.
#' @return List with `definicion` (the catalog, with IDs and the registry
#'   updated) and `mapeo` (a data frame with `id_anterior`, `id_nuevo`,
#'   `relacion` and `nota`).
#' @export
procesar_catalogo <- function(catalogo, anterior, archivo_mapeo = NULL) {
  if (!inherits(catalogo, "hmd_definicion")) detener("catalogo tiene que ser una definición leída del catálogo.")
  if (!inherits(anterior, "hmd_definicion")) detener("anterior tiene que ser la definición de la versión anterior.")
  version <- catalogo$version$id
  if (!nzchar(version)) detener("El catálogo no tiene ID de versión.")
  if (identical(version, anterior$version$id)) {
    detener("El catálogo y la versión anterior tienen el mismo ID «", version,
            "». Cambie el ID de versión antes de procesar.")
  }

  p <- as.data.frame(catalogo$preguntas, stringsAsFactors = FALSE)
  ant <- anterior$preguntas
  reg <- as.data.frame(anterior$registro_ids, stringsAsFactors = FALSE)
  repetidos <- unique(p$id[duplicated(p$id) & nzchar(p$id)])
  if (length(repetidos)) detener("El catálogo repite el ID ", repetidos[1], ".")

  emitidos <- character()
  # Authors' order is the level and the "orden" column, not the row position
  # of the sheet they happened to edit.
  for (i in order(match(p$nivel, NIVELES), p$orden, seq_len(nrow(p)), method = "radix")) {
    id <- p$id[i]
    nivel <- p$nivel[i]
    etiqueta <- if (nzchar(id)) id else paste0("(", nivel, ", orden ", p$orden[i], ")")
    if (!nivel %in% NIVELES) detener("La pregunta ", etiqueta, " tiene un nivel no válido.")
    if (!nzchar(id)) {
      id <- siguiente_id_pregunta(c(reg$id, emitidos), nivel)
      emitidos <- c(emitidos, id)
      p$id[i] <- id
      next
    }
    fila <- reg[reg$id == id, , drop = FALSE]
    if (!nrow(fila)) {
      detener("El ID ", id, " no está en el registro. Deje el ID vacío para que se asigne el siguiente.")
    }
    if (fila$estado[1] == "retirado") detener("El ID ", id, " está retirado y no se reutiliza.")
    if (!startsWith(fila$tipo[1], "pregunta")) detener("El ID ", id, " no es un ID de pregunta.")
    prev <- ant[ant$id == id, , drop = FALSE]
    if (!nrow(prev)) {
      detener("El ID ", id, " figura como vigente en el registro y no está entre las preguntas de la versión anterior.")
    }
    if (prev$nivel[1] != nivel) {
      detener("La pregunta ", id, " cambió de nivel. Un ID pertenece a un solo nivel; deje el ID vacío si es una pregunta nueva.")
    }
  }

  faltan <- setdiff(ant$id[nzchar(ant$id)], p$id)
  for (id in faltan) {
    k <- match(id, reg$id)
    if (is.na(k) || reg$estado[k] == "retirado") next
    reg$estado[k] <- "retirado"
    reg$version_baja[k] <- version
  }

  solo_nuevos <- setdiff(p$id, reg$id)
  if (length(solo_nuevos)) {
    nivel_de <- p$nivel[match(solo_nuevos, p$id)]
    reg <- rbind(reg, data.frame(
      id = solo_nuevos, tipo = paste("pregunta", nivel_de), estado = "vigente",
      version_alta = version, version_baja = "", stringsAsFactors = FALSE
    ))
  }

  se_conserva <- p$id %in% ant$id
  mapa <- data.frame(
    id_anterior = ifelse(se_conserva, p$id, ""),
    id_nuevo = p$id,
    relacion = ifelse(se_conserva, "igual", "nueva"),
    nota = p$nota_cambio,
    stringsAsFactors = FALSE
  )
  if (length(faltan)) {
    mapa <- rbind(mapa, data.frame(
      id_anterior = faltan, id_nuevo = "", relacion = "retirada", nota = "",
      stringsAsFactors = FALSE
    ))
  }
  for (i in which(nzchar(p$reemplaza_a))) {
    ids <- separar_lista(p$reemplaza_a[i])[[1]]
    desconocidos <- setdiff(ids, reg$id)
    if (length(desconocidos)) {
      detener("«Reemplaza a» de ", p$id[i], " menciona ", desconocidos[1],
              ", que no está en el registro de IDs.")
    }
    mapa <- rbind(mapa, data.frame(
      id_anterior = ids, id_nuevo = rep(p$id[i], length(ids)), relacion = "reemplaza",
      nota = p$nota_cambio[i], stringsAsFactors = FALSE
    ))
  }
  mapa <- mapa[order(match(mapa$relacion, c("igual", "nueva", "retirada", "reemplaza")),
                      mapa$id_nuevo, mapa$id_anterior, method = "radix"), , drop = FALSE]
  rownames(mapa) <- NULL

  def <- nueva_definicion(
    version = catalogo$version, componentes = catalogo$componentes,
    subcomponentes = catalogo$subcomponentes, preguntas = p, glosario = catalogo$glosario,
    registro_ids = reg, notas_version = catalogo$notas_version,
    traducciones = catalogo$traducciones
  )
  if (!is.null(archivo_mapeo)) {
    utils::write.csv(mapa, archivo_mapeo, row.names = FALSE, fileEncoding = "UTF-8", na = "")
  }
  list(definicion = def, mapeo = mapa)
}

#' Next unused question ID of one level
#'
#' The number is one past the highest ID of that level already issued,
#' retired IDs included.
#'
#' @param ids IDs already issued.
#' @param nivel `nacional`, `subnacional` or `local`.
#' @return An ID such as `N-0004`.
#' @keywords internal
#' @noRd
siguiente_id_pregunta <- function(ids, nivel) {
  prefijo <- unname(PREFIJO_NIVEL[[nivel]])
  propios <- ids[grepl(paste0("^", prefijo, "-[0-9]{4}$"), ids)]
  n <- if (!length(propios)) 0L else max(as.integer(substring(propios, nchar(prefijo) + 2)))
  sprintf("%s-%04d", prefijo, n + 1L)
}
