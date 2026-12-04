ESTRUCTURA_V3 <- list(
  nacional = list(hoja = "Nivel nacional", filas = 4:151, col_docs = 14L, col_glosario = 17:18),
  subnacional = list(hoja = "Nivel subnacional A", filas = 4:91, col_docs = 13L, col_glosario = 16:17),
  local = list(hoja = "Nivel local", filas = 8:33, col_docs = 13L, col_glosario = 16:17)
)
HOJA_GLOSARIO_V3 <- " Glosario"
FILAS_GLOSARIO_V3 <- 2:35
RELLENO_SUBCOMPONENTE_V3 <- "FFD9D2E9"

VERSION_V4_INICIAL <- list(
  id = "HMD-PAI-v4.0",
  nombre = "Herramienta de Monitoreo del Desempeño del PAI (HMD-PAI), versión 4.0",
  version_anterior = "V3 (HMD-PAI 2.3, 19/09/2025)",
  estado = "borrador",
  idioma_fuente = "es",
  idiomas = "en",
  notas = "Versión generada a partir de la V3, sin adaptaciones de país."
)

#' Path of the V3 corrections file shipped with the package
#'
#' @return Path to `extdata/correcciones_v3.csv`.
#' @keywords internal
#' @noRd
archivo_correcciones_v3 <- function() {
  system.file("extdata", "correcciones_v3.csv", package = "procesadorHMD", mustWork = TRUE)
}

#' Fill color of each cell in a column
#'
#' Follows the cell's style index (`c_s`) to its entry in `cellXfs`, then the
#' entry's `fillId` to the fill definition, and returns the foreground color
#' when it is an explicit RGB value. Theme colors (such as the V3 component
#' rows) come back empty, since only the subcomponent color is needed.
#'
#' @param wb Workbook loaded with [openxlsx2::wb_load()].
#' @param hoja Sheet name.
#' @param col Column letter.
#' @return Data frame with columns `fila` and `relleno` (`"FFD9D2E9"` or `""`).
#' @keywords internal
#' @noRd
rellenos_columna <- function(wb, hoja, col) {
  cc <- wb$worksheets[[wb$validate_sheet(hoja)]]$sheet_data$cc
  cc <- cc[cc$c_r == col, , drop = FALSE]
  atributo <- function(xml, patron) {
    m <- regmatches(xml, regexec(patron, xml))
    vapply(m, function(x) if (length(x) > 1) x[2] else NA_character_, character(1))
  }
  fill_id <- as.integer(atributo(wb$styles_mgr$styles$cellXfs, 'fillId="([0-9]+)"'))
  rgb <- toupper(atributo(wb$styles_mgr$styles$fills, '<fgColor[^>]*rgb="([0-9A-Fa-f]{8})"'))
  estilo <- suppressWarnings(as.integer(cc$c_s))
  estilo[is.na(estilo)] <- 0L
  fid <- fill_id[estilo + 1L]
  relleno <- ifelse(is.na(fid), NA_character_, rgb[fid + 1L])
  relleno[is.na(relleno)] <- ""
  data.frame(fila = as.integer(cc$row_r), relleno = relleno)
}

#' Copy the value of merged cells to every cell of the merge
#'
#' Excel keeps the value of a merged range only in its top-left cell. The V3
#' glossary merges its source column over groups of terms, and each of those
#' terms needs the source.
#'
#' @param m Character matrix from `matriz_celdas()`.
#' @param wb Workbook.
#' @param hoja Sheet name.
#' @return The matrix with merged ranges filled.
#' @keywords internal
#' @noRd
expandir_combinadas <- function(m, wb, hoja) {
  refs <- wb$worksheets[[wb$validate_sheet(hoja)]]$mergeCells
  refs <- sub('.*ref="([A-Z]+[0-9]+:[A-Z]+[0-9]+)".*', "\\1", refs)
  for (ref in refs) {
    p <- regmatches(ref, regexec("^([A-Z]+)([0-9]+):([A-Z]+)([0-9]+)$", ref))[[1]]
    filas <- as.integer(p[3]):as.integer(p[5])
    cols <- openxlsx2::col2int(p[2]):openxlsx2::col2int(p[4])
    filas <- filas[filas <= nrow(m)]
    cols <- cols[cols <= ncol(m)]
    if (length(filas) && length(cols)) m[filas, cols] <- m[filas[1], cols[1]]
  }
  m
}

#' Read the raw content of the V3 workbook
#'
#' Reads the rows of the three level sheets and of the glossary at the fixed
#' positions in `ESTRUCTURA_V3`, keeping bold as `**` markers and without
#' normalizing text. Each level row has the V3 number (column A), the text in
#' column B, the five descriptors (C to G), the reference documents, whether
#' the side glossary columns have content, and the fill color of column B.
#'
#' @param archivo Path to the V3 workbook.
#' @return List with `filas` (one row per sheet row) and `glosario`.
#' @keywords internal
#' @noRd
leer_v3 <- function(archivo) {
  if (!file.exists(archivo)) detener("No se encuentra el archivo V3: ", archivo)
  wb <- openxlsx2::wb_load(archivo)
  filas <- lapply(NIVELES, function(n) {
    e <- ESTRUCTURA_V3[[n]]
    m <- matriz_celdas(leer_celdas(wb, e$hoja), n_filas = max(e$filas), n_cols = max(e$col_glosario))
    r <- rellenos_columna(wb, e$hoja, "B")
    f <- e$filas
    datos <- data.frame(
      nivel = n, hoja = e$hoja, fila = f, numero = m[f, 1], texto = m[f, 2],
      documentos = m[f, e$col_docs],
      glosario_hoja = apply(m[f, e$col_glosario, drop = FALSE], 1, function(x) any(!vacio(x))),
      relleno = r$relleno[match(f, r$fila)]
    )
    for (k in 1:5) datos[[CAMPOS_DESCRIPTORES[k]]] <- m[f, 2 + k]
    datos$relleno[is.na(datos$relleno)] <- ""
    datos
  })
  g <- matriz_celdas(leer_celdas(wb, HOJA_GLOSARIO_V3), n_filas = max(FILAS_GLOSARIO_V3), n_cols = 3)
  g <- expandir_combinadas(g, wb, HOJA_GLOSARIO_V3)
  f <- FILAS_GLOSARIO_V3
  list(
    filas = do.call(rbind, filas),
    glosario = data.frame(fila = f, termino = g[f, 1], definicion = g[f, 2], fuente = g[f, 3])
  )
}

#' Apply the V3 corrections list
#'
#' Each row of the list replaces a literal text inside one field of one V3
#' row. The search runs on normalized text. A row that matches nothing stops
#' the conversion, so the list cannot silently fall out of date.
#'
#' @param f Level rows, already normalized and with an `objeto` column.
#' @param g Glossary rows, already normalized and with an `objeto` column.
#' @param correcciones Data frame with columns `nivel`, `fila_v3`, `campo`,
#'   `buscar`, `reemplazar` and `motivo`.
#' @return List with the corrected `f` and `g`, and `notas` (one release note
#'   per correction).
#' @keywords internal
#' @noRd
aplicar_correcciones_v3 <- function(f, g, correcciones) {
  columna <- c(pregunta = "texto", nombre = "nombre", documentos_referencia = "documentos",
               stats::setNames(CAMPOS_DESCRIPTORES, CAMPOS_DESCRIPTORES),
               termino = "termino", definicion = "definicion", fuente = "fuente")
  notas <- vector("list", nrow(correcciones))
  for (i in seq_len(nrow(correcciones))) {
    co <- correcciones[i, ]
    donde <- paste0(co$nivel, ", fila ", co$fila_v3, ", ", co$campo)
    col <- columna[co$campo]
    if (is.na(col)) detener("Corrección V3 (", donde, "): campo desconocido.")
    tabla <- if (co$nivel == "glosario") g else f
    j <- if (co$nivel == "glosario") which(g$fila == as.integer(co$fila_v3)) else
      which(f$nivel == co$nivel & f$fila == as.integer(co$fila_v3))
    if (length(j) != 1 || !col %in% names(tabla)) detener("Corrección V3 (", donde, "): la fila no existe.")
    antes <- tabla[[col]][j]
    if (!grepl(co$buscar, antes, fixed = TRUE)) {
      detener("Corrección V3 (", donde, "): no se encuentra «", co$buscar, "».")
    }
    despues <- gsub(co$buscar, co$reemplazar, antes, fixed = TRUE)
    tabla[[col]][j] <- despues
    if (co$nivel == "glosario") g <- tabla else f <- tabla
    notas[[i]] <- data.frame(objeto = tabla$objeto[j], campo = co$campo, antes = antes,
                             despues = despues, motivo = co$motivo)
  }
  list(f = f, g = g, notas = do.call(rbind, notas))
}

#' Convert the V3 workbook into a V4 definition
#'
#' Builds the first V4 definition from the V3 content only:
#'
#' * Level rows are classified as components ("Componente N: nombre"),
#'   questions (all five descriptors present), subcomponents (the V3
#'   subcomponent fill and no descriptors), empty rows, or unrecognized rows,
#'   which are reported.
#' * Questions get permanent IDs (`N-0001`, `S-0001`, `L-0001`) in V3 order.
#'   Components keep their V3 number (`C01`); subcomponents are numbered within
#'   their component (`N-C02-S01`; local ones `L-S01`). A component's name comes
#'   from the national sheet when it exists there.
#' * All texts are normalized with [normalizar_texto()]; then the corrections
#'   list is applied and trailing periods are removed from subcomponent names.
#'   Every change is recorded in the release notes.
#' * Glossary group header rows ("Sarampión y rubéola", "Polio") become the
#'   `grupo` of the terms below them.
#' * Every question and term is registered as active in the ID registry.
#'
#' @param archivo Path to the V3 workbook.
#' @param correcciones Path to the corrections CSV (columns `nivel`, `fila_v3`,
#'   `campo`, `buscar`, `reemplazar`, `motivo`). By default, the list shipped
#'   with the package.
#' @param version List of version fields that override the defaults (for
#'   example `fecha`).
#' @return List with `definicion` (an `hmd_definicion`), `mapeo` (one row per
#'   question with its V3 position) and `incidencias` (findings that need a
#'   person's attention).
#' @export
convertir_v3 <- function(archivo, correcciones = archivo_correcciones_v3(), version = list()) {
  bruto <- leer_v3(archivo)
  version <- utils::modifyList(c(VERSION_V4_INICIAL, list(fecha = as.character(Sys.Date()))), version)
  inc <- list()
  incidencia <- function(tipo, nivel, fila, objeto, detalle) {
    if (!length(fila)) return(invisible())
    inc[[length(inc) + 1]] <<- data.frame(tipo = tipo, nivel = nivel, fila_v3 = fila, objeto = objeto, detalle = detalle)
  }

  f <- bruto$filas
  g <- bruto$glosario
  campos_f <- c("numero", "texto", CAMPOS_DESCRIPTORES, "documentos")
  campos_g <- c("termino", "definicion", "fuente")
  crudos <- c(unlist(f[campos_f]), unlist(g[campos_g]))
  for (campo in campos_f) f[[campo]] <- normalizar_texto(f[[campo]])
  for (campo in campos_g) g[[campo]] <- normalizar_texto(g[[campo]])
  n_normalizados <- sum(crudos != c(unlist(f[campos_f]), unlist(g[campos_g])), na.rm = TRUE)

  plano <- quitar_marcas(f$texto)
  m_comp <- regmatches(plano, regexec("^Componente\\s+([0-9]+)\\s*:\\s*(.*)$", plano))
  es_comp <- lengths(m_comp) > 0
  con_desc <- !vacio(as.matrix(f[CAMPOS_DESCRIPTORES]))
  f$tipo <- ifelse(es_comp, "componente",
            ifelse(rowSums(con_desc) == 5, "pregunta",
            ifelse(f$relleno == RELLENO_SUBCOMPONENTE_V3 & rowSums(con_desc) == 0, "subcomponente",
            ifelse(vacio(f$texto) & vacio(f$numero) & rowSums(con_desc) == 0, "vacia", "otra"))))
  f$nombre <- ifelse(f$tipo == "subcomponente", plano, "")
  f$nombre[es_comp] <- vapply(m_comp[es_comp], `[`, character(1), 3)

  f$componente <- ""
  f$subcomponente <- ""
  f$objeto <- ""
  for (n in NIVELES) {
    comp <- ""
    sc <- ""
    k_sc <- 0L
    k_p <- 0L
    for (i in which(f$nivel == n)) {
      if (f$tipo[i] == "componente") {
        comp <- sprintf("C%02d", as.integer(m_comp[[i]][2]))
        sc <- ""
        k_sc <- 0L
        f$objeto[i] <- comp
      } else if (f$tipo[i] == "subcomponente") {
        k_sc <- k_sc + 1L
        sc <- if (nzchar(comp)) sprintf("%s-%s-S%02d", PREFIJO_NIVEL[[n]], comp, k_sc) else
          sprintf("%s-S%02d", PREFIJO_NIVEL[[n]], k_sc)
        f$objeto[i] <- sc
      } else if (f$tipo[i] == "pregunta") {
        k_p <- k_p + 1L
        f$objeto[i] <- sprintf("%s-%04d", PREFIJO_NIVEL[[n]], k_p)
      }
      f$componente[i] <- comp
      f$subcomponente[i] <- if (f$tipo[i] %in% c("pregunta", "subcomponente")) sc else ""
    }
  }

  es_grupo <- !vacio(g$termino) & vacio(g$definicion) & vacio(g$fuente)
  g$grupo <- ""
  grupo <- ""
  for (i in seq_len(nrow(g))) {
    if (es_grupo[i]) grupo <- g$termino[i] else g$grupo[i] <- grupo
  }
  es_termino <- !es_grupo & !vacio(g$termino)
  g$objeto <- ""
  g$objeto[es_termino] <- sprintf("T-%03d", seq_len(sum(es_termino)))

  corr <- utils::read.csv(correcciones, colClasses = "character", fileEncoding = "UTF-8",
                          na.strings = character(), strip.white = FALSE)
  aplicadas <- aplicar_correcciones_v3(f, g, corr)
  f <- aplicadas$f
  g <- aplicadas$g

  notas <- list(data.frame(
    objeto = "(todos)", campo = "(todos)", antes = "", despues = "",
    motivo = paste0("Se normalizaron los espacios en ", n_normalizados, " textos de la V3: espacios repetidos, ",
                    "espacios al inicio o al final de cada línea, espacios antes de la puntuación y líneas en blanco repetidas.")
  ), aplicadas$notas)

  es_sc <- f$tipo == "subcomponente"
  con_punto <- es_sc & grepl("\\.$", f$nombre)
  if (any(con_punto)) {
    nuevo <- sub("\\.+$", "", f$nombre[con_punto])
    notas[[length(notas) + 1]] <- data.frame(
      objeto = f$objeto[con_punto], campo = "nombre", antes = f$nombre[con_punto], despues = nuevo,
      motivo = "Se quitó el punto final del nombre del subcomponente."
    )
    f$nombre[con_punto] <- nuevo
  }

  fc <- f[f$tipo == "componente", ]
  codigos <- sort(unique(fc$objeto))
  componentes <- data.frame(codigo = codigos, nombre = "", orden = as.integer(sub("C", "", codigos)))
  for (j in seq_along(codigos)) {
    filas_c <- fc[fc$objeto == codigos[j], ]
    elegido <- if (any(filas_c$nivel == "nacional")) filas_c$nombre[filas_c$nivel == "nacional"][1] else filas_c$nombre[1]
    componentes$nombre[j] <- elegido
    otros <- filas_c[filas_c$nombre != elegido, ]
    if (nrow(otros)) {
      notas[[length(notas) + 1]] <- data.frame(
        objeto = codigos[j], campo = "nombre", antes = otros$nombre, despues = elegido,
        motivo = paste0("En la V3, el nivel ", otros$nivel, " usaba otro nombre; la V4 usa el del nivel nacional.")
      )
    }
  }

  fs <- f[es_sc, ]
  subcomponentes <- data.frame(
    codigo = fs$objeto, nivel = fs$nivel, componente = fs$componente, nombre = fs$nombre,
    orden = stats::ave(seq_len(nrow(fs)), fs$nivel, FUN = seq_along)
  )
  incidencia("subcomponente sin nombre", fs$nivel[vacio(fs$nombre)], fs$fila[vacio(fs$nombre)],
             fs$objeto[vacio(fs$nombre)], "La fila tiene el formato de subcomponente pero no tiene nombre.")

  fp <- f[f$tipo == "pregunta", ]
  preguntas <- data.frame(
    id = fp$objeto, nivel = fp$nivel, componente = fp$componente, subcomponente = fp$subcomponente,
    orden = stats::ave(seq_len(nrow(fp)), fp$nivel, FUN = seq_along),
    pregunta = fp$texto, fp[CAMPOS_DESCRIPTORES],
    documentos_referencia = fp$documentos
  )
  m <- !grepl("^[0-9]+$", fp$numero)
  incidencia("numeración V3", fp$nivel[m], fp$fila[m], fp$objeto[m],
             paste0("La columna «No» de la V3 dice «", fp$numero[m], "»; se conservó en el mapeo V3-V4."))
  m <- fp$glosario_hoja
  incidencia("glosario de la hoja", fp$nivel[m], fp$fila[m], fp$objeto[m],
             "La fila tiene texto en las columnas de glosario de la hoja de la V3 (Definición y Fuente); no se trasladó al catálogo.")
  fo <- f[f$tipo == "otra", ]
  incidencia("fila no reconocida", fo$nivel, fo$fila, "",
             paste0("No es componente, subcomponente ni pregunta: «", substr(fo$texto, 1, 80), "»."))

  gt <- g[es_termino, ]
  glosario <- data.frame(id = gt$objeto, termino = gt$termino, grupo = gt$grupo,
                         definicion = gt$definicion, fuente = gt$fuente)

  registro <- data.frame(
    id = c(preguntas$id, glosario$id),
    tipo = c(paste("pregunta", preguntas$nivel), rep("término de glosario", nrow(glosario))),
    estado = "vigente", version_alta = version$id
  )

  def <- nueva_definicion(
    version = version, componentes = componentes, subcomponentes = subcomponentes,
    preguntas = preguntas, glosario = glosario, registro_ids = registro,
    notas_version = do.call(rbind, notas)
  )
  mapeo <- data.frame(id_v4 = fp$objeto, nivel = fp$nivel, hoja_v3 = fp$hoja, fila_v3 = fp$fila,
                      componente = fp$componente, no_v3 = fp$numero)
  incidencias <- if (length(inc)) do.call(rbind, inc) else
    data.frame(tipo = character(), nivel = character(), fila_v3 = integer(), objeto = character(), detalle = character())
  list(definicion = def, mapeo = mapeo, incidencias = incidencias)
}

#' Write the V3 conversion report as a workbook
#'
#' Sheets: a summary with counts, the incidents, the release notes, the V3 to
#' V4 mapping, and the validation findings.
#'
#' @param conv Result of [convertir_v3()].
#' @param archivo Destination `.xlsx` path.
#' @keywords internal
#' @noRd
escribir_reporte_conversion <- function(conv, archivo) {
  def <- conv$definicion
  v <- validar_definiciones(def)
  por_nivel <- table(factor(def$preguntas$nivel, levels = NIVELES))
  resumen <- data.frame(
    Concepto = c("Versión", paste("Preguntas", NIVELES), "Componentes", "Subcomponentes",
                 "Términos de glosario", "Notas de versión", "Incidencias", "Errores de validación",
                 "Avisos de validación"),
    Valor = c(def$version$id, as.integer(por_nivel), nrow(def$componentes), nrow(def$subcomponentes),
              nrow(def$glosario), nrow(def$notas_version), nrow(conv$incidencias),
              sum(v$gravedad == "error"), sum(v$gravedad == "aviso"))
  )
  hojas <- list(
    "Resumen" = list(resumen, c(30, 30)),
    "Incidencias" = list(conv$incidencias, c(24, 12, 8, 12, 90)),
    "Notas de versión" = list(as.data.frame(def$notas_version), c(14, 12, 60, 60, 50)),
    "Mapeo V3-V4" = list(conv$mapeo, c(10, 12, 22, 8, 12, 14)),
    "Validación" = list(as.data.frame(v), c(10, 8, 16, 80))
  )
  wb <- openxlsx2::wb_workbook(creator = "procesadorHMD")
  wb$set_base_font(font_size = TAMANO_BASE, font_name = FUENTE_BASE)
  for (h in names(hojas)) {
    df <- hojas[[h]][[1]]
    if (!nrow(df)) df[1, ] <- NA
    wb$add_worksheet(h)
    wb$add_data_table(h, df, table_name = gsub("[^A-Za-z]", "", h), table_style = "TableStyleLight1", na.strings = "")
    wb$set_col_widths(h, cols = seq_along(hojas[[h]][[2]]), widths = hojas[[h]][[2]])
    wb$add_cell_style(h, dims = openxlsx2::wb_dims(rows = seq_len(nrow(df) + 1), cols = seq_len(ncol(df))),
                      wrap_text = TRUE, vertical = "top")
    wb$freeze_pane(h, first_row = TRUE)
  }
  dir.create(dirname(archivo), recursive = TRUE, showWarnings = FALSE)
  wb$save(archivo)
  invisible(archivo)
}
