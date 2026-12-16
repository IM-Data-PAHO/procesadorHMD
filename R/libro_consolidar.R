#' @include libro_leer.R
NULL

CAMPOS_VISITA <- c(
  "puntaje_texto", "estado", "motivo_exclusion", "desafio_pai", "desafio_ms",
  "desafio_otros_sectores", "desafio_ops", "recomendaciones", "comentarios",
  "evidencia_respaldo"
)
CAMPOS_ADAPTACION_FILA <- c(
  "pregunta_adaptada", paste0("nivel_", 1:5, "_adaptado"), "motivo_adaptacion"
)
CAMPOS_RESPUESTA_FILA <- c(CAMPOS_VISITA, CAMPOS_ADAPTACION_FILA)
CAMPOS_VISITA_HOJA <- c(
  "puntaje", "estado", "motivo_exclusion", "desafio_pai", "desafio_ms", "desafio_otros_sectores",
  "desafio_ops", "recomendaciones", "comentarios", "evidencia_respaldo",
  "ultima_modificacion", "editor_fila", "operacion"
)

#' Consolidate filled answer workbooks
#'
#' Reads `base` and every workbook in `cargas` with [leer_libro_respuestas()]
#' and writes one workbook. Hidden rows are read with the rest: a filter does
#' not remove them. The reference sheets are not read.
#'
#' Every file in the batch has to share `id_monitoreo`, `version` and
#' `id_adaptacion`. One difference stops the batch before anything is written.
#' Each upload needs EDITOR. The file passed as `base` is the one whose values
#' stay when uploads disagree, and whose upload log is kept. Which workbook is
#' the current consolidated parent is a team procedure; the function records
#' that choice in `id_consolidacion_origen`.
#'
#' A row is a question on a territory sheet. On a local sheet the territory is
#' the facility. An empty operation fills cells that are empty in the base. The
#' same new value from several uploads is kept once. A value that differs from
#' one the base already has is a conflict, and the base value stays, unless the
#' upload asked to overwrite or to delete. Sobrescribir replaces the answer,
#' including the adaptation wording. Limpiar fila clears it whether or not the
#' uploaded row still has content, and the question cell is written back to
#' the original wording. Two uploads that do not
#' agree leave the base value and each attempt goes on the Conflictos sheet.
#' Sobrescribir and Limpiar fila apply only when the stored row has not
#' changed since the upload's base date. A later change is a conflict, the
#' stored value stays, and the cell is highlighted with a note.
#' When a change to the adaptation wording, its descriptors or its reason is
#' accepted, "Estado de adaptación" on that question becomes Propuesta.
#' Clearing the wording clears the status. The same Propuesta rule applies on
#' Preguntas nuevas. A conflict leaves the status as it was.
#'
#' A facility typed into a blank local block, and a territory sheet that the
#' base does not have, are added when the uploads agree. The sheet name is part
#' of the row identity, so copies of the same territory have to keep the same
#' name. Proposed new questions are united the same way. The definition files
#' are not modified.
#'
#' The new workbook gets a new consolidation id, `fecha_base` set to `fecha`,
#' and one row on Registro de cargas. EDITOR is cleared so the next team writes
#' its own before uploading. Distributing the file is what makes it the base of
#' the next round.
#'
#' @param base Path of the workbook whose values stay when uploads disagree.
#' @param cargas Paths of the filled workbooks to merge into `base`.
#' @param archivo Path of the consolidated workbook. Ignored when `simular`
#'   is `TRUE`.
#' @param fecha Time of this consolidation. Also used in the consolidation id.
#' @param def The approved `hmd_definicion`. Every workbook is checked against
#'   it before anything is merged.
#' @param simular Return the counts and the conflicts without writing a file.
#' @param adaptacion Optional `hmd_adaptacion`, so the check accepts the
#'   country's substitutions.
#' @return A list with `archivo`, `id_consolidacion`, `id_consolidacion_origen`,
#'   `nuevas`, `sobrescritas`, `borradas`, `en_conflicto` and `avisos`. The four
#'   counts are the ones written on Registro de cargas. `en_conflicto` counts
#'   answer rows, visit fields and new questions that were not accepted.
#'   `avisos` are territories the batch would add. With `simular = TRUE`,
#'   `archivo` is `NA` and `conflictos` carries the rows that would be written.
#' @seealso [generar_libro_respuestas()], [leer_libro_respuestas()]
#' @export
consolidar_respuestas <- function(base, cargas, archivo, fecha = Sys.time(), def, simular = FALSE,
                                adaptacion = NULL) {
  if (missing(def)) {
    detener("Falta la definición aprobada. consolidar_respuestas() la necesita para validar los libros.")
  }
  stopifnot(inherits(def, "hmd_definicion"))
  cargas <- as.character(cargas)
  if (!length(cargas)) detener("No hay libros para consolidar.")
  if (!file.exists(base)) detener("No se encuentra el libro base: ", base)
  faltan <- cargas[!file.exists(cargas)]
  if (length(faltan)) detener("No se encuentra el libro: ", faltan[1])

  lay <- layout_libro()
  libros <- c(list(leer_para_consolidar(base, lay, def, adaptacion)),
              lapply(cargas, leer_para_consolidar, lay, def, adaptacion))
  exigir_lote(libros)
  informes <- lapply(libros, function(lib) validar_carga(lib$archivo, def, adaptacion, fallar = FALSE))
  errores <- unlist(lapply(seq_along(informes), function(i) {
    if (!length(informes[[i]]$errores)) return(character())
    paste0(basename(libros[[i]]$archivo), ": ", informes[[i]]$errores)
  }))
  if (length(errores)) {
    detener("El lote no se consolidó. La validación encontró problemas:\n", paste("-", errores, collapse = "\n"))
  }
  avisos <- unique(unlist(lapply(informes, `[[`, "avisos")))

  wb <- openxlsx2::wb_load(base)
  plantillas <- plantillas_adaptacion(libros[[1]])
  fusion <- fusionar_lote(libros, lay, plantillas)
  id <- paste0("C-", format(as.POSIXct(fecha), "%Y%m%d-%H%M%S"))
  origen <- libros[[1]]$metadatos$id_consolidacion
  momento <- format(as.POSIXct(fecha), "%Y-%m-%d %H:%M:%S")
  salida <- list(
    archivo = NA_character_,
    id_consolidacion = id,
    id_consolidacion_origen = origen,
    nuevas = fusion$nuevas,
    sobrescritas = fusion$sobrescritas,
    borradas = fusion$borradas,
    en_conflicto = fusion$en_conflicto,
    avisos = avisos
  )
  if (isTRUE(simular)) return(c(salida, list(conflictos = fusion$conflictos)))

  escribir_fusion(wb, lay, fusion, momento, def, adaptacion)
  escribir_metadatos_consolidacion(wb, lay, id, origen, fecha)
  anexar_territorios_nuevos(wb, lay, fusion$territorios)
  anexar_registro(wb, lay, momento, libros[-1], fusion, id)
  escribir_conflictos(wb, lay, fusion$conflictos, momento)

  dir.create(dirname(archivo), recursive = TRUE, showWarnings = FALSE)
  wb$save(archivo)
  salida$archivo <- archivo
  salida
}

#' Read one workbook for consolidation
#'
#' @param archivo Path.
#' @param lay Workbook layout.
#' @return The [leer_libro_respuestas()] result plus sheet headers.
#' @keywords internal
#' @noRd
leer_para_consolidar <- function(archivo, lay, def, adaptacion) {
  leido <- leer_libro_respuestas(archivo, def, adaptacion)
  wb <- openxlsx2::wb_load(archivo)
  hojas <- setdiff(openxlsx2::wb_get_sheet_names(wb), unlist(lay$hojas_fijas))
  encabezados <- lapply(hojas, function(h) encabezado_de_hoja(wb, h, lay))
  names(encabezados) <- hojas
  c(leido, list(archivo = archivo, hojas = hojas, encabezados = encabezados))
}

#' Stop unless the batch is one Monitoreo and every upload names an editor
#'
#' @param libros Result of [leer_para_consolidar()] for the base and the uploads.
#' @keywords internal
#' @noRd
exigir_lote <- function(libros) {
  ref <- libros[[1]]
  for (lib in libros[-1]) {
    for (k in c("id_monitoreo", "version", "id_adaptacion")) {
      if (!identical(lib$metadatos[[k]], ref$metadatos[[k]])) {
        detener(
          "El lote no se consolidó. ", basename(lib$archivo), " tiene ", k, " «", lib$metadatos[[k]],
          "» y ", basename(ref$archivo), " tiene «", ref$metadatos[[k]],
          "». Todos los libros tienen que compartir el Monitoreo, la versión de la herramienta y la adaptación."
        )
      }
    }
    if (!nzchar(lib$metadatos$editor)) detener("El lote no se consolidó. A ", basename(lib$archivo), " le falta EDITOR.")
  }
  for (lib in libros) {
    k <- clave_respuesta(lib$respuestas)
    if (anyDuplicated(k)) detener("El libro ", basename(lib$archivo), " repite una pregunta en el mismo territorio.")
    ids <- lib$preguntas_nuevas$id_temporal
    ids <- ids[nzchar(ids)]
    if (anyDuplicated(ids)) detener("El libro ", basename(lib$archivo), " repite el id temporal «", ids[duplicated(ids)][1], "».")
  }
}

#' Header values of one territory sheet
#'
#' @param wb Workbook.
#' @param hoja Sheet name.
#' @param lay Workbook layout.
#' @return Named list of the header fields that apply to the sheet's level.
#' @keywords internal
#' @noRd
encabezado_de_hoja <- function(wb, hoja, lay) {
  lt <- lay$territorio
  m <- matriz_celdas(leer_celdas(wb, hoja))
  cab <- tabla_layout(lt$encabezado)
  nivel <- celda(m, cab$fila[cab$campo == "nivel"], lt$col_valor)
  cab <- cab[vapply(cab$niveles, function(n) !length(n) || nivel %in% n, logical(1)), ]
  vals <- lapply(seq_len(nrow(cab)), function(i) celda(m, cab$fila[i], lt$col_valor))
  names(vals) <- cab$campo
  vals$nivel <- nivel
  vals
}

#' Question blocks of a territory sheet
#'
#' Local sheets have one block per facility. Other levels have one block.
#'
#' @param wb Workbook.
#' @param hoja Sheet name.
#' @param lay Workbook layout.
#' @return List with `nivel`, `matriz` and `bloques`. Each block has `campos`
#'   (facility field to row) and `preguntas` (id and question row). The
#'   adaptation is on that same row.
#' @keywords internal
#' @noRd
leer_bloques <- function(wb, hoja, lay) {
  lt <- lay$territorio
  m <- matriz_celdas(leer_celdas(wb, hoja))
  cab <- tabla_layout(lt$encabezado)
  nivel <- celda(m, cab$fila[cab$campo == "nivel"], lt$col_valor)
  cols <- tabla_layout(lt$columnas)
  col_id <- match("id_pregunta", cols$campo)
  col_tipo <- match("tipo_fila", cols$campo)
  tipos <- lay$tipos_fila
  campos_est <- tabla_layout(lt$establecimiento)
  fila0 <- lt$fila_encabezado_tabla
  filas <- if (nrow(m) > fila0) (fila0 + 1L):nrow(m) else integer()
  bloques <- list()
  actual <- NULL
  for (r in filas) {
    tipo <- celda(m, r, col_tipo)
    id <- celda(m, r, col_id)
    if (tipo == tipos$establecimiento) {
      k <- match(celda(m, r, lt$col_etiqueta), campos_est$etiqueta)
      if (is.na(k)) next
      campo <- campos_est$campo[k]
      if (campo == "codigo_territorio" || is.null(actual)) {
        if (!is.null(actual)) bloques[[length(bloques) + 1L]] <- actual
        actual <- list(
          campos = stats::setNames(rep(NA_integer_, nrow(campos_est)), campos_est$campo),
          preguntas = data.frame(id = character(), fila = integer(), fila_adaptacion = integer())
        )
      }
      actual$campos[[campo]] <- r
    } else if (tipo == tipos$pregunta) {
      if (is.null(actual)) {
        actual <- list(campos = list(), preguntas = data.frame(id = character(), fila = integer(), fila_adaptacion = integer()))
      }
      actual$preguntas <- rbind(actual$preguntas, data.frame(id = id, fila = r, fila_adaptacion = r))
    }
  }
  if (!is.null(actual)) bloques[[length(bloques) + 1L]] <- actual
  list(nivel = nivel, matriz = m, bloques = bloques)
}

#' Adapted wording already read on each level
#'
#' A new sheet or a new facility keeps this wording as its base value. The
#' values are the classified adaptation fields, empty where the cell shows
#' the original text.
#'
#' @param leido Base workbook as read for consolidation.
#' @return Named list of levels, each a named list of question ids.
#' @keywords internal
#' @noRd
plantillas_adaptacion <- function(leido) {
  d <- leido$respuestas
  out <- list()
  if (!nrow(d)) return(out)
  for (i in seq_len(nrow(d))) {
    nivel <- canon_respuesta(d$nivel[i])
    id <- canon_respuesta(d$id_pregunta[i])
    if (!nzchar(nivel) || !nzchar(id) || !is.null(out[[nivel]][[id]])) next
    out[[nivel]][[id]] <- stats::setNames(
      vapply(CAMPOS_ADAPTACION_FILA, function(k) canon_respuesta(d[[k]][i]), character(1)),
      CAMPOS_ADAPTACION_FILA
    )
  }
  out
}

#' Row identity used to line up answers across workbooks
#'
#' @param d Answers table.
#' @return Character vector, one key per row.
#' @keywords internal
#' @noRd
clave_respuesta <- function(d) {
  if (!nrow(d)) return(character())
  paste(d$hoja, d$codigo_superior, d$codigo_territorio, d$id_pregunta, sep = "\u001f")
}

#' Text of one answer cell
#'
#' @param x Value from an answers table.
#' @return `""` when the cell is empty.
#' @keywords internal
#' @noRd
canon_respuesta <- function(x) {
  if (is.null(x) || !length(x) || is.na(x)) "" else as.character(x)
}

#' Parse a workbook timestamp
#'
#' Accepts a date or a date with time. Empty stays missing.
#'
#' @param x Cell text.
#' @return `POSIXct`, or `NA` when `x` is empty or not a time.
#' @keywords internal
#' @noRd
instante <- function(x) {
  x <- canon_respuesta(x)
  if (!nzchar(x)) return(as.POSIXct(NA))
  p <- as.POSIXct(x, format = "%Y-%m-%d %H:%M:%S")
  if (is.na(p)) p <- as.POSIXct(x, format = "%Y-%m-%d")
  p
}

#' Whether the stored row changed after the upload was generated
#'
#' An empty base date means the upload is the first workbook of the Monitoreo,
#' so the operation is allowed. Equal timestamps are allowed: the team has
#' seen that version.
#'
#' @param modificacion `ultima_modificacion` of the stored row.
#' @param fecha_base `fecha_base` of the upload.
#' @return `TRUE` when the stored row is newer than the upload.
#' @keywords internal
#' @noRd
fila_posterior <- function(modificacion, fecha_base) {
  guardado <- instante(modificacion)
  visto <- instante(fecha_base)
  !is.na(guardado) && !is.na(visto) && guardado > visto
}

#' Text written in the workbook for one answer field
#'
#' @param campo Field of the answers table.
#' @param valor Canonical value.
#' @param lay Workbook layout.
#' @return Dropdown label or the text itself.
#' @keywords internal
#' @noRd
presentar_respuesta <- function(campo, valor, lay) {
  valor <- canon_respuesta(valor)
  if (campo == "estado" && nzchar(valor)) {
    i <- match(valor, c("incluida", "excluida"))
    if (!is.na(i)) return(lay$listas$estado[[i]])
  }
  valor
}

#' Column of the territory table that stores a field
#'
#' @param campo Field of the answers table.
#' @return Column name on the sheet.
#' @keywords internal
#' @noRd
columna_respuesta <- function(campo) {
  if (campo == "puntaje_texto") return("puntaje")
  if (campo == "pregunta_adaptada") return("pregunta")
  if (grepl("^nivel_[1-5]_adaptado$", campo)) return(sub("_adaptado$", "", campo))
  campo
}

#' What one upload proposes for one cell
#'
#' A normal upload fills an empty cell. The same cell with a value already in
#' the base is a conflict unless this upload asked to overwrite or to delete.
#'
#' @param op `""`, `"sobrescribir"` or `"borrar"`.
#' @param valor Value in the upload.
#' @param base Value in the base.
#' @param editor EDITOR of the upload.
#' @return One-row data frame, or zero rows when the upload leaves the cell alone.
#' @keywords internal
#' @noRd
proponer_valor <- function(op, valor, base, editor, cambiada = FALSE) {
  valor <- canon_respuesta(valor)
  base <- canon_respuesta(base)
  vacio <- data.frame(valor = character(), editor = character(), choca = logical())
  if (identical(op, "borrar") || identical(op, "sobrescribir")) {
    if (isTRUE(cambiada)) return(vacio)
    if (identical(op, "borrar")) return(data.frame(valor = "", editor = editor, choca = FALSE))
    return(data.frame(valor = valor, editor = editor, choca = FALSE))
  }
  if (!nzchar(valor) || identical(valor, base)) return(vacio)
  data.frame(valor = valor, editor = editor, choca = nzchar(base))
}

#' Decide the value that stays for one cell
#'
#' @param base Value in the base.
#' @param propuestas Rows from [proponer_valor()].
#' @return List with `valor`, `escribir`, `conflicto`, `editores` and `intentos`.
#' @keywords internal
#' @noRd
resolver_valor <- function(base, propuestas) {
  base <- canon_respuesta(base)
  if (!nrow(propuestas)) {
    return(list(valor = base, escribir = FALSE, conflicto = FALSE, editores = character(), intentos = propuestas))
  }
  valores <- unique(propuestas$valor)
  if (length(valores) == 1L && !any(propuestas$choca)) {
    return(list(
      valor = valores, escribir = !identical(valores, base), conflicto = FALSE,
      editores = unique(propuestas$editor), intentos = propuestas[0, ]
    ))
  }
  list(valor = base, escribir = FALSE, conflicto = TRUE, editores = character(), intentos = propuestas)
}

#' Merge every answer, visit field and new question in the batch
#'
#' @param libros Base first, then uploads.
#' @param lay Workbook layout.
#' @param plantillas Result of [plantillas_adaptacion()].
#' @return List of decisions, conflicts and counts.
#' @keywords internal
#' @noRd
fusionar_lote <- function(libros, lay, plantillas) {
  base <- libros[[1]]
  cargas <- libros[-1]
  conflictos <- conflictos_vacios()
  temas <- character()
  anotar <- function(tema, codigo, nombre, id, campo, conservado, intentos) {
    if (!nrow(intentos)) return()
    conservado <- canon_respuesta(conservado)
    n0 <- nrow(conflictos)
    for (i in seq_len(nrow(intentos))) {
      intento <- canon_respuesta(intentos$valor[i])
      if (identical(intento, conservado)) next
      conflictos[nrow(conflictos) + 1L, ] <<- list(
        codigo, nombre, id, campo, conservado, intento, intentos$editor[i]
      )
    }
    if (nrow(conflictos) > n0) temas <<- c(temas, tema)
  }

  filas <- fusionar_respuestas(base, cargas, lay, plantillas, anotar)
  encabezados <- fusionar_encabezados(base, cargas, anotar)
  instalaciones <- fusionar_instalaciones(base, cargas, anotar)
  preguntas <- fusionar_preguntas_nuevas(base, cargas, lay, anotar)
  territorios <- territorios_nuevos(base, encabezados, instalaciones)

  list(
    filas = filas$filas,
    encabezados = encabezados,
    instalaciones = instalaciones,
    preguntas = preguntas,
    conflictos = conflictos,
    territorios = territorios,
    nuevas = filas$nuevas,
    sobrescritas = filas$sobrescritas,
    borradas = filas$borradas,
    en_conflicto = length(unique(temas))
  )
}

#' Empty conflicts table with the sheet's columns
#'
#' @return Data frame with zero rows.
#' @keywords internal
#' @noRd
conflictos_vacios <- function() {
  data.frame(
    codigo_territorio = character(), nombre_territorio = character(), id_pregunta = character(),
    campo = character(), valor_conservado = character(), valor_intentado = character(),
    editor = character(), stringsAsFactors = FALSE
  )
}

#' Merge answer rows
#'
#' @param base,cargas Workbooks read for consolidation.
#' @param lay Workbook layout.
#' @param plantillas Adapted wording of the base.
#' @param anotar Function that records a conflict.
#' @return List with `filas` and the three row counts.
#' @keywords internal
#' @noRd
fusionar_respuestas <- function(base, cargas, lay, plantillas, anotar) {
  claves <- unique(c(clave_respuesta(base$respuestas), unlist(lapply(cargas, function(lib) clave_respuesta(lib$respuestas)))))
  filas <- list()
  nuevas <- sobrescritas <- borradas <- 0L
  por_libro <- function(lib) {
    k <- clave_respuesta(lib$respuestas)
    stats::setNames(seq_len(nrow(lib$respuestas)), k)
  }
  idx_base <- por_libro(base)
  idx_cargas <- lapply(cargas, por_libro)
  for (clave in claves) {
    if (clave %in% names(idx_base)) {
      origen <- base$respuestas[idx_base[[clave]], ]
      nueva_fila <- FALSE
    } else {
      muestra <- NULL
      for (i in seq_along(cargas)) {
        if (clave %in% names(idx_cargas[[i]])) {
          muestra <- cargas[[i]]$respuestas[idx_cargas[[i]][[clave]], ]
          break
        }
      }
      origen <- fila_sintetica(lay, muestra, plantillas)
      nueva_fila <- TRUE
    }
    decisiones <- list()
    editores <- character()
    hubo <- FALSE
    notas <- character()
    for (i in seq_along(cargas)) {
      if (!clave %in% names(idx_cargas[[i]])) next
      fila_carga <- cargas[[i]]$respuestas[idx_cargas[[i]][[clave]], ]
      op <- canon_respuesta(fila_carga$operacion)
      if (!op %in% c("sobrescribir", "borrar")) next
      if (!fila_posterior(origen$ultima_modificacion, cargas[[i]]$metadatos$fecha_base)) next
      hubo <- TRUE
      etiqueta <- if (identical(op, "borrar")) "Limpiar fila" else "Sobrescribir"
      notas <- c(notas, paste0(
        cargas[[i]]$metadatos$editor, " pidió ", etiqueta,
        " y la fila cambió después de la fecha base de ese libro."
      ))
      anotar(
        paste("respuesta", clave), origen$codigo_territorio, origen$nombre_territorio, origen$id_pregunta,
        "operacion", presentar_respuesta("puntaje_texto", origen$puntaje_texto, lay),
        data.frame(valor = etiqueta, editor = cargas[[i]]$metadatos$editor, choca = TRUE)
      )
    }
    for (campo in CAMPOS_RESPUESTA_FILA) {
      base_valor <- canon_respuesta(origen[[campo]])
      propuestas <- data.frame(valor = character(), editor = character(), choca = logical())
      for (i in seq_along(cargas)) {
        if (!clave %in% names(idx_cargas[[i]])) next
        fila <- cargas[[i]]$respuestas[idx_cargas[[i]][[clave]], ]
        propuestas <- rbind(propuestas, proponer_valor(
          canon_respuesta(fila$operacion), fila[[campo]], base_valor, cargas[[i]]$metadatos$editor,
          cambiada = fila_posterior(origen$ultima_modificacion, cargas[[i]]$metadatos$fecha_base)
        ))
      }
      decision <- resolver_valor(base_valor, propuestas)
      decisiones[[campo]] <- decision
      if (decision$escribir) editores <- c(editores, decision$editores)
      if (decision$conflicto) {
        hubo <- TRUE
        anotar(
          paste("respuesta", clave), origen$codigo_territorio, origen$nombre_territorio, origen$id_pregunta,
          columna_respuesta(campo), presentar_respuesta(campo, decision$valor, lay),
          transformar_intentos(decision$intentos, campo, lay)
        )
      }
    }
    clase <- clase_fila(origen, decisiones, hubo)
    if (clase == "nueva") nuevas <- nuevas + 1L
    if (clase == "sobrescrita") sobrescritas <- sobrescritas + 1L
    if (clase == "borrada") borradas <- borradas + 1L
    filas[[length(filas) + 1L]] <- list(
      hoja = origen$hoja, nivel = origen$nivel, codigo_territorio = origen$codigo_territorio,
      codigo_superior = origen$codigo_superior, id_pregunta = origen$id_pregunta,
      nueva_fila = nueva_fila, decisiones = decisiones, editores = unique(editores), clase = clase,
      nota = paste(unique(notas), collapse = " ")
    )
  }
  list(filas = filas, nuevas = nuevas, sobrescritas = sobrescritas, borradas = borradas)
}

#' One answer row for a question the base workbook does not list yet
#'
#' Visit cells start empty. Adaptation cells start from the wording already
#' printed on that level.
#'
#' @param lay Workbook layout.
#' @param muestra One answers row from an upload.
#' @param plantillas Adapted wording of the base.
#' @return One-row answers table.
#' @keywords internal
#' @noRd
fila_sintetica <- function(lay, muestra, plantillas) {
  d <- respuestas_vacias(lay)
  d[1, setdiff(names(d), c("puntaje", "fila"))] <- ""
  d$puntaje <- NA_integer_
  d$fila <- NA_integer_
  for (k in c("id_monitoreo", "pais", "version", "id_adaptacion", "hoja", "nivel", "codigo_territorio",
              "nombre_territorio", "codigo_superior", "tipo_territorio", "id_pregunta")) {
    d[[k]] <- canon_respuesta(muestra[[k]])
  }
  planta <- plantillas[[canon_respuesta(muestra$nivel)]][[canon_respuesta(muestra$id_pregunta)]]
  if (!is.null(planta)) for (k in names(planta)) d[[k]] <- canon_respuesta(planta[[k]])
  d
}

#' Turn attempted canonical values into the text written on Conflictos
#'
#' @param intentos Proposals that were not kept.
#' @param campo Field name.
#' @param lay Workbook layout.
#' @return The same rows, with `valor` ready for the sheet.
#' @keywords internal
#' @noRd
transformar_intentos <- function(intentos, campo, lay) {
  if (!nrow(intentos)) return(intentos)
  intentos$valor <- vapply(intentos$valor, presentar_respuesta, character(1), campo = campo, lay = lay)
  intentos
}

#' Classify one merged answer row
#'
#' A row with any conflict is `conflicto` even when other fields were accepted.
#'
#' @param origen Base row.
#' @param decisiones Named list from [resolver_valor()].
#' @param hubo `TRUE` when at least one field is in conflict.
#' @return `"nueva"`, `"sobrescrita"`, `"borrada"`, `"conflicto"` or `"igual"`.
#' @keywords internal
#' @noRd
clase_fila <- function(origen, decisiones, hubo) {
  if (hubo) return("conflicto")
  antes <- vapply(CAMPOS_RESPUESTA_FILA, function(campo) canon_respuesta(origen[[campo]]), character(1))
  despues <- vapply(CAMPOS_RESPUESTA_FILA, function(campo) canon_respuesta(decisiones[[campo]]$valor), character(1))
  if (all(antes == despues)) return("igual")
  if (!any(nzchar(antes)) && any(nzchar(despues))) return("nueva")
  if (any(nzchar(antes)) && !any(nzchar(despues))) return("borrada")
  "sobrescrita"
}

#' Merge visit dates, teams and risk, and the identity of a new sheet
#'
#' @param base,cargas Workbooks read for consolidation.
#' @param anotar Function that records a conflict.
#' @return Named list of sheets.
#' @keywords internal
#' @noRd
fusionar_encabezados <- function(base, cargas, anotar) {
  hojas <- unique(c(base$hojas, unlist(lapply(cargas, function(lib) lib$hojas))))
  out <- list()
  for (hoja in hojas) {
    esta <- hoja %in% names(base$encabezados)
    enc <- if (esta) base$encabezados[[hoja]] else cargas[[which(vapply(cargas, function(lib) hoja %in% names(lib$encabezados), logical(1)))[1]]]$encabezados[[hoja]]
    nivel <- enc$nivel
    campos <- c("fecha_aplicacion", "equipo", if (identical(nivel, "subnacional")) "riesgo")
    if (!esta) campos <- c("codigo_territorio", "nombre_territorio", campos)
    decisiones <- list()
    for (campo in campos) {
      base_valor <- if (esta) canon_respuesta(base$encabezados[[hoja]][[campo]]) else ""
      propuestas <- data.frame(valor = character(), editor = character(), choca = logical())
      for (lib in cargas) {
        if (!hoja %in% names(lib$encabezados)) next
        propuestas <- rbind(propuestas, proponer_valor("", lib$encabezados[[hoja]][[campo]], base_valor, lib$metadatos$editor))
      }
      decisiones[[campo]] <- resolver_valor(base_valor, propuestas)
      if (decisiones[[campo]]$conflicto) {
        anotar(
          paste("encabezado", hoja), decisiones[["codigo_territorio"]]$valor %||% enc$codigo_territorio,
          decisiones[["nombre_territorio"]]$valor %||% enc$nombre_territorio, "", campo,
          decisiones[[campo]]$valor, decisiones[[campo]]$intentos
        )
      }
    }
    out[[hoja]] <- list(nivel = nivel, nueva = !esta, decisiones = decisiones)
  }
  out
}

#' Merge facility name, type and risk
#'
#' The facility code identifies the block. A code the base does not have is a
#' new block.
#'
#' @param base,cargas Workbooks read for consolidation.
#' @param anotar Function that records a conflict.
#' @return List of facilities.
#' @keywords internal
#' @noRd
fusionar_instalaciones <- function(base, cargas, anotar) {
  tomar <- function(lib) {
    d <- lib$respuestas
    d <- d[d$nivel == "local" & nzchar(d$codigo_territorio), c("hoja", "codigo_territorio", "nombre_territorio", "tipo_territorio", "riesgo", "codigo_superior")]
    if (!nrow(d)) return(d)
    d[!duplicated(paste(d$hoja, d$codigo_territorio)), , drop = FALSE]
  }
  base_ins <- tomar(base)
  out <- list()
  vistos <- unique(c(
    if (nrow(base_ins)) paste(base_ins$hoja, base_ins$codigo_territorio, sep = "\u001f") else character(),
    unlist(lapply(cargas, function(lib) {
      d <- tomar(lib)
      if (!nrow(d)) character() else paste(d$hoja, d$codigo_territorio, sep = "\u001f")
    }), use.names = FALSE)
  ))
  for (clave in vistos) {
    partes <- strsplit(clave, "\u001f", fixed = TRUE)[[1]]
    hoja <- partes[1]
    codigo <- partes[2]
    en_base <- nrow(base_ins) && any(base_ins$hoja == hoja & base_ins$codigo_territorio == codigo)
    fila_base <- if (en_base) base_ins[base_ins$hoja == hoja & base_ins$codigo_territorio == codigo, ][1, ] else NULL
    campos <- c("nombre_territorio", "tipo_territorio", "riesgo")
    decisiones <- list()
    for (campo in campos) {
      base_valor <- if (en_base) canon_respuesta(fila_base[[campo]]) else ""
      propuestas <- data.frame(valor = character(), editor = character(), choca = logical())
      for (lib in cargas) {
        d <- tomar(lib)
        sel <- d[d$hoja == hoja & d$codigo_territorio == codigo, ]
        if (!nrow(sel)) next
        propuestas <- rbind(propuestas, proponer_valor("", sel[[campo]][1], base_valor, lib$metadatos$editor))
      }
      decisiones[[campo]] <- resolver_valor(base_valor, propuestas)
      if (decisiones[[campo]]$conflicto) {
        anotar(
          paste("instalacion", clave), codigo, decisiones[["nombre_territorio"]]$valor %||% "", "", campo,
          decisiones[[campo]]$valor, decisiones[[campo]]$intentos
        )
      }
    }
    superior <- if (en_base) canon_respuesta(fila_base$codigo_superior) else {
      sup <- ""
      for (lib in cargas) {
        d <- tomar(lib)
        sel <- d[d$hoja == hoja & d$codigo_territorio == codigo, ]
        if (nrow(sel) && nzchar(sel$codigo_superior[1])) sup <- sel$codigo_superior[1]
      }
      sup
    }
    out[[length(out) + 1L]] <- list(
      hoja = hoja, codigo = codigo, codigo_superior = superior, nueva = !en_base, decisiones = decisiones
    )
  }
  out
}

#' Merge proposed new questions
#'
#' The same provisional id with different text is a conflict. The base row
#' stays; an id the base does not have is added only for the fields the uploads
#' agree on.
#'
#' @param base,cargas Workbooks read for consolidation.
#' @param lay Workbook layout.
#' @param anotar Function that records a conflict.
#' @return List of question decisions.
#' @keywords internal
#' @noRd
fusionar_preguntas_nuevas <- function(base, cargas, lay, anotar) {
  cols <- tabla_layout(lay$preguntas_nuevas$columnas)$campo
  ids <- unique(c(base$preguntas_nuevas$id_temporal, unlist(lapply(cargas, function(lib) lib$preguntas_nuevas$id_temporal))))
  ids <- ids[nzchar(ids)]
  out <- list()
  for (id in ids) {
    en_base <- id %in% base$preguntas_nuevas$id_temporal
    fila_base <- if (en_base) base$preguntas_nuevas[base$preguntas_nuevas$id_temporal == id, ][1, ] else NULL
    decisiones <- list()
    for (campo in cols) {
      base_valor <- if (en_base) canon_respuesta(fila_base[[campo]]) else if (campo == "id_temporal") id else ""
      propuestas <- data.frame(valor = character(), editor = character(), choca = logical())
      for (lib in cargas) {
        sel <- lib$preguntas_nuevas[lib$preguntas_nuevas$id_temporal == id, ]
        if (!nrow(sel)) next
        propuestas <- rbind(propuestas, proponer_valor("", sel[[campo]][1], base_valor, lib$metadatos$editor))
      }
      decisiones[[campo]] <- resolver_valor(base_valor, propuestas)
      if (decisiones[[campo]]$conflicto) {
        territorio <- if (en_base) canon_respuesta(fila_base$territorio) else canon_respuesta(decisiones[["territorio"]]$valor)
        anotar(paste("pregunta", id), territorio, "", id, campo, decisiones[[campo]]$valor, decisiones[[campo]]$intentos)
      }
    }
    out[[length(out) + 1L]] <- list(id = id, nueva = !en_base, decisiones = decisiones)
  }
  out
}

#' Territory-list rows for sheets and facilities the base did not have
#'
#' @param base Base workbook.
#' @param encabezados,instalaciones Merge results.
#' @return Data frame ready for the metadata list.
#' @keywords internal
#' @noRd
territorios_nuevos <- function(base, encabezados, instalaciones) {
  filas <- list()
  for (hoja in names(encabezados)) {
    enc <- encabezados[[hoja]]
    if (!enc$nueva || !identical(enc$nivel, "subnacional")) next
    codigo <- canon_respuesta(enc$decisiones$codigo_territorio$valor)
    if (!nzchar(codigo)) next
    filas[[length(filas) + 1L]] <- data.frame(
      nivel = "subnacional", codigo = codigo, nombre = canon_respuesta(enc$decisiones$nombre_territorio$valor),
      tipo = "", codigo_superior = "", stringsAsFactors = FALSE
    )
  }
  for (ins in instalaciones) {
    if (!ins$nueva || !nzchar(ins$codigo)) next
    filas[[length(filas) + 1L]] <- data.frame(
      nivel = "local", codigo = ins$codigo, nombre = canon_respuesta(ins$decisiones$nombre_territorio$valor),
      tipo = canon_respuesta(ins$decisiones$tipo_territorio$valor), codigo_superior = ins$codigo_superior,
      stringsAsFactors = FALSE
    )
  }
  if (!length(filas)) return(data.frame(nivel = character(), codigo = character(), nombre = character(), tipo = character(), codigo_superior = character()))
  do.call(rbind, filas)
}

#' Write the merged values into the base workbook
#'
#' @param wb Base workbook, modified in place.
#' @param lay Workbook layout.
#' @param fusion Result of [fusionar_lote()].
#' @param momento Timestamp written on each accepted row.
#' @param def Approved definition. Used to restore original wording.
#' @param adaptacion Adaptation, or `NULL`. Only its substitutions are used.
#' @keywords internal
#' @noRd
escribir_fusion <- function(wb, lay, fusion, momento, def, adaptacion) {
  for (hoja in names(fusion$encabezados)) {
    enc <- fusion$encabezados[[hoja]]
    if (!enc$nueva) next
    origen <- hoja_del_nivel(wb, lay, enc$nivel)
    if (!nzchar(origen)) {
      detener("No hay una hoja ", enc$nivel, " en el libro base para copiar la estructura de «", hoja, "».")
    }
    wb$clone_worksheet(old = origen, new = hoja)
    limpiar_visita(wb, hoja, lay)
    colocar_hoja(wb, hoja, lay$hojas_fijas$preguntas_nuevas)
  }
  for (hoja in names(fusion$encabezados)) escribir_encabezado(wb, hoja, lay, fusion$encabezados[[hoja]])
  for (ins in fusion$instalaciones) escribir_instalacion(wb, lay, ins)
  for (fila in fusion$filas) escribir_fila_respuesta(wb, lay, fila, momento, def, adaptacion)
  escribir_preguntas_nuevas(wb, lay, fusion$preguntas)
}

#' First territory sheet of a level, used as the structure of a new sheet
#'
#' @param wb Workbook.
#' @param lay Workbook layout.
#' @param nivel Level.
#' @return Sheet name, or `""`.
#' @keywords internal
#' @noRd
hoja_del_nivel <- function(wb, lay, nivel) {
  hojas <- setdiff(openxlsx2::wb_get_sheet_names(wb), unlist(lay$hojas_fijas))
  for (h in hojas) {
    if (identical(encabezado_de_hoja(wb, h, lay)$nivel, nivel)) return(h)
  }
  ""
}

#' Move a new territory sheet to sit with the other territory sheets
#'
#' @param wb Workbook.
#' @param hoja Sheet to move.
#' @param antes Sheet that should stay after it.
#' @keywords internal
#' @noRd
colocar_hoja <- function(wb, hoja, antes) {
  nombres <- openxlsx2::wb_get_sheet_names(wb)
  idx <- seq_along(nombres)
  nuevo <- match(hoja, nombres)
  previo <- match(antes, nombres)
  if (is.na(nuevo) || is.na(previo) || nuevo < previo) return(invisible(wb))
  orden <- c(idx[idx < previo], nuevo, idx[idx >= previo & idx != nuevo])
  wb$set_order(orden)
  invisible(wb)
}

#' Clear visit answers on a sheet cloned for a new territory
#'
#' Question text and adaptation wording stay. Scores, comments, facility
#' blocks and the editable header are emptied so only accepted values are written.
#'
#' @param wb Workbook.
#' @param hoja Sheet name.
#' @param lay Workbook layout.
#' @keywords internal
#' @noRd
limpiar_visita <- function(wb, hoja, lay) {
  info <- leer_bloques(wb, hoja, lay)
  lt <- lay$territorio
  cab <- tabla_layout(lt$encabezado)
  cab <- cab[vapply(cab$niveles, function(n) !length(n) || info$nivel %in% n, logical(1)) & cab$editable, ]
  for (i in seq_len(nrow(cab))) poner_celda(wb, hoja, cab$fila[i], lt$col_valor, "")
  cols <- tabla_layout(lt$columnas)
  col <- function(campo) match(campo, cols$campo)
  for (b in info$bloques) {
    for (fila in b$campos) if (!is.na(fila)) poner_celda(wb, hoja, fila, lt$col_valor, "")
    if (!nrow(b$preguntas)) next
    for (i in seq_len(nrow(b$preguntas))) {
      for (campo in CAMPOS_VISITA_HOJA) poner_celda(wb, hoja, b$preguntas$fila[i], col(campo), "")
    }
  }
  invisible(wb)
}

#' Write one cell
#'
#' @param wb Workbook.
#' @param hoja Sheet name.
#' @param fila,col Position. A missing row is ignored.
#' @param valor Text to write.
#' @keywords internal
#' @noRd
poner_celda <- function(wb, hoja, fila, col, valor) {
  if (length(fila) != 1 || length(col) != 1 || is.na(fila) || is.na(col)) return(invisible(wb))
  wb$add_data(hoja, canon_respuesta(valor), dims = paste0(openxlsx2::int2col(col), fila), col_names = FALSE)
  invisible(wb)
}

#' Write accepted header values
#'
#' @param wb Workbook.
#' @param hoja Sheet name.
#' @param lay Workbook layout.
#' @param enc Header decision.
#' @keywords internal
#' @noRd
escribir_encabezado <- function(wb, hoja, lay, enc) {
  lt <- lay$territorio
  cab <- tabla_layout(lt$encabezado)
  cab <- cab[vapply(cab$niveles, function(n) !length(n) || enc$nivel %in% n, logical(1)), ]
  for (campo in names(enc$decisiones)) {
    decision <- enc$decisiones[[campo]]
    if (!isTRUE(decision$escribir)) next
    poner_celda(wb, hoja, cab$fila[cab$campo == campo], lt$col_valor, decision$valor)
  }
}

#' Write one facility into its block
#'
#' A new code uses the first block whose code is empty.
#'
#' @param wb Workbook.
#' @param lay Workbook layout.
#' @param ins Facility decision.
#' @keywords internal
#' @noRd
escribir_instalacion <- function(wb, lay, ins) {
  info <- leer_bloques(wb, ins$hoja, lay)
  lt <- lay$territorio
  codigos <- vapply(info$bloques, function(b) {
    fila <- b$campos[["codigo_territorio"]]
    if (is.null(fila) || is.na(fila)) "" else celda(info$matriz, fila, lt$col_valor)
  }, character(1))
  bloque <- match(ins$codigo, codigos)
  if (is.na(bloque) && ins$nueva) bloque <- match("", codigos)
  if (is.na(bloque)) {
    detener("La hoja «", ins$hoja, "» no tiene un bloque de establecimiento libre para «", ins$codigo, "».")
  }
  b <- info$bloques[[bloque]]
  if (ins$nueva) poner_celda(wb, ins$hoja, b$campos[["codigo_territorio"]], lt$col_valor, ins$codigo)
  for (campo in names(ins$decisiones)) {
    decision <- ins$decisiones[[campo]]
    if (!isTRUE(decision$escribir)) next
    poner_celda(wb, ins$hoja, b$campos[[campo]], lt$col_valor, decision$valor)
  }
  invisible(wb)
}

#' Write one merged answer onto its question row
#'
#' @param wb Workbook.
#' @param lay Workbook layout.
#' @param fila Row decision.
#' @param momento Timestamp for `ultima_modificacion`.
#' @param def Approved definition.
#' @param adaptacion Adaptation, or `NULL`.
#' @keywords internal
#' @noRd
escribir_fila_respuesta <- function(wb, lay, fila, momento, def, adaptacion) {
  if (fila$clase == "igual") return(invisible(wb))
  info <- leer_bloques(wb, fila$hoja, lay)
  lt <- lay$territorio
  bloque <- 1L
  if (identical(info$nivel, "local")) {
    codigos <- vapply(info$bloques, function(b) {
      f <- b$campos[["codigo_territorio"]]
      if (is.null(f) || is.na(f)) "" else celda(info$matriz, f, lt$col_valor)
    }, character(1))
    bloque <- match(fila$codigo_territorio, codigos)
  }
  if (is.na(bloque)) {
    detener("No está el establecimiento «", fila$codigo_territorio, "» en la hoja «", fila$hoja, "».")
  }
  preg <- info$bloques[[bloque]]$preguntas
  k <- match(fila$id_pregunta, preg$id)
  if (is.na(k)) detener("No está la pregunta ", fila$id_pregunta, " en la hoja «", fila$hoja, "».")
  cols <- tabla_layout(lt$columnas)
  col <- function(campo) match(campo, cols$campo)
  base_txt <- textos_base_pregunta(def, adaptacion, fila$id_pregunta, info$nivel)
  campos_texto <- c("pregunta_adaptada", paste0("nivel_", 1:5, "_adaptado"))
  for (campo in names(fila$decisiones)) {
    decision <- fila$decisiones[[campo]]
    if (!isTRUE(decision$escribir)) next
    destino <- if (campo %in% CAMPOS_ADAPTACION_FILA) preg$fila_adaptacion[k] else preg$fila[k]
    valor <- presentar_respuesta(campo, decision$valor, lay)
    if (campo %in% campos_texto && !nzchar(canon_respuesta(decision$valor))) {
      origen_campo <- if (campo == "pregunta_adaptada") "pregunta" else sub("_adaptado$", "", campo)
      valor <- if (is.null(base_txt)) "" else quitar_marcas(base_txt[[origen_campo]] %||% "")
    }
    poner_celda(wb, fila$hoja, destino, col(columna_respuesta(campo)), valor)
  }
  if (length(fila$editores) || fila$clase == "borrada") {
    poner_celda(wb, fila$hoja, preg$fila[k], col("ultima_modificacion"), momento)
    poner_celda(wb, fila$hoja, preg$fila[k], col("editor_fila"), paste(fila$editores, collapse = "; "))
    poner_celda(wb, fila$hoja, preg$fila[k], col("operacion"), "")
  }
  cambio_adaptacion <- any(vapply(CAMPOS_ADAPTACION_FILA, function(campo) {
    isTRUE(fila$decisiones[[campo]]$escribir)
  }, logical(1)))
  if (cambio_adaptacion && !is.na(preg$fila_adaptacion[k])) {
    quedo <- any(nzchar(vapply(campos_texto, function(campo) {
      canon_respuesta(fila$decisiones[[campo]]$valor)
    }, character(1))))
    poner_celda(wb, fila$hoja, preg$fila_adaptacion[k], col("estado_adaptacion"),
                if (quedo) lay$listas$estado_adaptacion[[1]] else "")
  }
  marcar_conflictos(wb, fila, preg$fila[k], preg$fila_adaptacion[k], col)
  invisible(wb)
}

#' Highlight a conflicting cell and attach the note
#'
#' @param wb Workbook.
#' @param fila Row decision.
#' @param fila_pregunta Row of the question.
#' @param fila_adaptacion Row of the adaptation, or `NA`.
#' @param col Function from field name to column number.
#' @keywords internal
#' @noRd
marcar_conflictos <- function(wb, fila, fila_pregunta, fila_adaptacion, col) {
  nota <- fila$nota %||% ""
  celdas <- character()
  for (campo in names(fila$decisiones)) {
    decision <- fila$decisiones[[campo]]
    if (!isTRUE(decision$conflicto)) next
    destino <- if (campo %in% CAMPOS_ADAPTACION_FILA) fila_adaptacion else fila_pregunta
    if (is.na(destino)) next
    intentos <- if (nrow(decision$intentos)) {
      paste(decision$intentos$editor, decision$intentos$valor, sep = ": ", collapse = "; ")
    } else {
      ""
    }
    if (nzchar(intentos)) nota <- paste(nota, intentos)
    celdas <- c(celdas, paste0(openxlsx2::int2col(col(columna_respuesta(campo))), destino))
  }
  if (!nzchar(nota)) return(invisible(wb))
  if (!length(celdas)) celdas <- paste0(openxlsx2::int2col(col("puntaje")), fila_pregunta)
  for (dims in unique(celdas)) {
    wb$add_fill(fila$hoja, dims = dims, color = openxlsx2::wb_color(COLORES_LIBRO[["alerta"]]))
    wb$add_comment(fila$hoja, dims = dims, comment = openxlsx2::wb_comment(
      paste0("Conflicto. Se conserva el valor del libro base. ", nota),
      author = "Consolidación", width = 5, height = 4
    ))
  }
  invisible(wb)
}

#' Write accepted new-question cells
#'
#' @param wb Workbook.
#' @param lay Workbook layout.
#' @param preguntas Question decisions.
#' @keywords internal
#' @noRd
escribir_preguntas_nuevas <- function(wb, lay, preguntas) {
  if (!length(preguntas)) return(invisible(wb))
  hoja <- lay$hojas_fijas$preguntas_nuevas
  lp <- lay$preguntas_nuevas
  cols <- tabla_layout(lp$columnas)
  m <- matriz_celdas(leer_celdas(wb, hoja))
  ids <- if (nrow(m) >= lp$fila_encabezado) celda_col(m, lp$fila_encabezado, match("id_temporal", cols$campo)) else character()
  for (preg in preguntas) {
    pos <- match(preg$id, unname(ids))
    if (is.na(pos)) {
      vacias <- which(!nzchar(unname(ids)))
      if (!length(vacias)) detener("La hoja «", hoja, "» no tiene una fila libre para la pregunta ", preg$id, ".")
      pos <- vacias[1]
      ids[pos] <- preg$id
    }
    fila <- as.integer(names(ids)[pos])
    for (campo in names(preg$decisiones)) {
      decision <- preg$decisiones[[campo]]
      if (preg$nueva && campo == "id_temporal") {
        poner_celda(wb, hoja, fila, match(campo, cols$campo), preg$id)
        next
      }
      if (!isTRUE(decision$escribir)) next
      poner_celda(wb, hoja, fila, match(campo, cols$campo), decision$valor)
    }
    aceptada <- any(vapply(preg$decisiones, function(d) isTRUE(d$escribir), logical(1)))
    if ((aceptada || isTRUE(preg$nueva)) && "estado_adaptacion" %in% cols$campo) {
      poner_celda(wb, hoja, fila, match("estado_adaptacion", cols$campo), lay$listas$estado_adaptacion[[1]])
    }
  }
  invisible(wb)
}

#' Values of one column below a position, indexed by absolute row
#'
#' @param m Cell matrix.
#' @param fila_encabezado Header row.
#' @param col Column number.
#' @return Character vector. Names are the absolute row numbers.
#' @keywords internal
#' @noRd
celda_col <- function(m, fila_encabezado, col) {
  if (nrow(m) <= fila_encabezado) return(character())
  filas <- (fila_encabezado + 1L):nrow(m)
  stats::setNames(vapply(filas, function(fila) celda(m, fila, col), character(1)), filas)
}

#' Write the consolidation identity on Metadatos and clear EDITOR
#'
#' @param wb Workbook.
#' @param lay Workbook layout.
#' @param id,origen Consolidation ids.
#' @param fecha Consolidation time. The metadata stores the date.
#' @keywords internal
#' @noRd
escribir_metadatos_consolidacion <- function(wb, lay, id, origen, fecha) {
  hoja <- lay$hojas_fijas$metadatos
  campos <- tabla_layout(lay$metadatos$campos)
  poner <- function(campo, valor) {
    poner_celda(wb, hoja, campos$fila[campos$campo == campo], lay$metadatos$col_valor, valor)
  }
  poner("fecha_base", format(as.POSIXct(fecha), "%Y-%m-%d %H:%M:%S"))
  poner("id_consolidacion", id)
  poner("id_consolidacion_origen", origen)
  poner("editor", "")
}

#' Append territories that this consolidation added
#'
#' @param wb Workbook.
#' @param lay Workbook layout.
#' @param nuevos Rows from [territorios_nuevos()].
#' @keywords internal
#' @noRd
anexar_territorios_nuevos <- function(wb, lay, nuevos) {
  if (!nrow(nuevos)) return(invisible(wb))
  hoja <- lay$hojas_fijas$metadatos
  lt <- lay$metadatos$territorios
  cols <- tabla_layout(lt$columnas)
  m <- matriz_celdas(leer_celdas(wb, hoja))
  codigos <- celda_col(m, lt$fila_encabezado, match("codigo", cols$campo))
  for (i in seq_len(nrow(nuevos))) {
    if (nuevos$codigo[i] %in% codigos) next
    libre <- which(!nzchar(codigos))[1]
    if (is.na(libre)) detener("La lista de territorios no tiene una fila libre para «", nuevos$codigo[i], "».")
    fila <- as.integer(names(codigos)[libre])
    for (campo in cols$campo) poner_celda(wb, hoja, fila, match(campo, cols$campo), nuevos[[campo]][i])
    codigos[libre] <- nuevos$codigo[i]
  }
  invisible(wb)
}

#' Append this consolidation to Registro de cargas
#'
#' @param wb Workbook.
#' @param lay Workbook layout.
#' @param momento Timestamp.
#' @param cargas Uploads, for the editor and the territory list.
#' @param fusion Merge result.
#' @param id Consolidation id.
#' @keywords internal
#' @noRd
anexar_registro <- function(wb, lay, momento, cargas, fusion, id) {
  hoja <- lay$hojas_fijas$registro_cargas
  cols <- tabla_layout(lay$registro_cargas$columnas)
  m <- matriz_celdas(leer_celdas(wb, hoja))
  fechas <- celda_col(m, lay$registro_cargas$fila_encabezado, match("fecha", cols$campo))
  libres <- which(!nzchar(fechas))
  fila <- if (length(libres)) as.integer(names(fechas)[libres[1]]) else lay$registro_cargas$fila_encabezado + 1L
  editores <- paste(unique(vapply(cargas, function(lib) lib$metadatos$editor, character(1))), collapse = "; ")
  codigos <- unique(c(
    vapply(fusion$filas, function(f) if (f$clase == "igual") "" else f$codigo_territorio, character(1)),
    nuevos_codigos(fusion)
  ))
  valores <- c(
    fecha = momento, editor = editores, territorios = paste(codigos[nzchar(codigos)], collapse = ", "),
    nuevas = fusion$nuevas, sobrescritas = fusion$sobrescritas, borradas = fusion$borradas,
    en_conflicto = fusion$en_conflicto, id_consolidacion = id
  )
  for (campo in names(valores)) poner_celda(wb, hoja, fila, match(campo, cols$campo), valores[[campo]])
}

#' Territory codes added by this consolidation
#'
#' @param fusion Merge result.
#' @return Character vector.
#' @keywords internal
#' @noRd
nuevos_codigos <- function(fusion) {
  c(
    unlist(lapply(fusion$instalaciones, function(ins) if (ins$nueva) ins$codigo else "")),
    unlist(lapply(fusion$encabezados, function(enc) {
      if (!enc$nueva) return("")
      canon_respuesta(enc$decisiones$codigo_territorio$valor)
    }))
  )
}

#' Replace the Conflictos sheet body with this consolidation's attempts
#'
#' @param wb Workbook.
#' @param lay Workbook layout.
#' @param conflictos Data frame of attempts that were not kept.
#' @keywords internal
#' @noRd
escribir_conflictos <- function(wb, lay, conflictos, momento) {
  hoja <- lay$hojas_fijas$conflictos
  cols <- tabla_layout(lay$conflictos$columnas)
  fila0 <- lay$conflictos$fila_encabezado
  m <- matriz_celdas(leer_celdas(wb, hoja))
  n_viejas <- max(0L, nrow(m) - fila0)
  n_nuevas <- nrow(conflictos)
  if (!"cuando" %in% names(conflictos)) conflictos$cuando <- rep("", nrow(conflictos))
  if (n_nuevas) conflictos$cuando <- momento
  if (n_nuevas) {
    datos <- conflictos[cols$campo]
    wb$add_data(hoja, datos, start_row = fila0 + 1L, col_names = FALSE)
  }
  if (n_viejas > n_nuevas) {
    blanco <- as.data.frame(matrix("", n_viejas - n_nuevas, nrow(cols)))
    wb$add_data(hoja, blanco, start_row = fila0 + 1L + n_nuevas, col_names = FALSE)
  }
  invisible(wb)
}
