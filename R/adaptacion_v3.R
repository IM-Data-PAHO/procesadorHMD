#' @include adaptaciones.R v3.R
NULL

MOTIVO_IMPORTACION_V3 <- "Texto distinto del de la V4 en el libro V3 adaptado del país."

#' IDs a V3 glossary would get, in sheet order
#'
#' Group header rows (a term and no definition or source) get no ID. Terms are
#' numbered `T-001` upward, which is how [convertir_v3()] numbers them.
#'
#' @param g Glossary data frame with normalized `termino`, `definicion` and `fuente`.
#' @return Character vector of IDs, `""` for rows that are not terms.
#' @keywords internal
#' @noRd
ids_glosario_v3 <- function(g) {
  es_grupo <- !vacio(g$termino) & vacio(g$definicion) & vacio(g$fuente)
  es_termino <- !es_grupo & !vacio(g$termino)
  id <- rep("", nrow(g))
  id[es_termino] <- sprintf("T-%03d", seq_len(sum(es_termino)))
  id
}

#' Normalize the text columns of a V3 read
#'
#' @param bruto Result of `leer_v3()`.
#' @return The same list, with question and glossary texts normalized.
#' @keywords internal
#' @noRd
normalizar_v3 <- function(bruto) {
  f <- bruto$filas
  for (campo in c("texto", CAMPOS_DESCRIPTORES)) f[[campo]] <- normalizar_texto(f[[campo]])
  g <- bruto$glosario
  for (campo in c("termino", "definicion", "fuente")) g[[campo]] <- normalizar_texto(g[[campo]])
  g$id <- ids_glosario_v3(g)
  list(filas = f, glosario = g)
}

#' A field the country changed, rather than one the conversion changed
#'
#' The country's text has to differ both from the original V3 text and from
#' the V4 text, and the text without bold markers has to differ too. A
#' difference that exists only between the original V3 and the V4 is a
#' correction made during the conversion. An empty country cell is not treated
#' as a deletion, and a difference that is only where the bold starts and ends
#' is not treated as a change: the V3 files split bold runs in the middle of
#' words.
#'
#' @param pais,base,v4 One field's text in the country file, the original V3
#'   and the V4 definition.
#' @return Logical.
#' @keywords internal
#' @noRd
cambio_de_pais <- function(pais, base, v4) {
  nzchar(pais) & pais != base & pais != v4 & quitar_marcas(pais) != quitar_marcas(v4)
}

#' Changed questions between a country V3 file and the V4 definition
#'
#' @param pais,base Normalized `filas` of the country file and of the original V3.
#' @param preguntas Questions tibble of the V4 definition.
#' @param mapeo Data frame with `id_v4`, `hoja_v3` and `fila_v3`.
#' @return List with `preguntas` (the adaptation table) and `informe`
#'   (`no_encontradas`, `sin_mapeo`).
#' @keywords internal
#' @noRd
cambios_preguntas_v3 <- function(pais, base, preguntas, mapeo) {
  filas <- list()
  no_encontradas <- list()
  for (i in seq_len(nrow(mapeo))) {
    m <- mapeo[i, ]
    jp <- which(pais$hoja == m$hoja_v3 & pais$fila == m$fila_v3)
    jb <- which(base$hoja == m$hoja_v3 & base$fila == m$fila_v3)
    q <- preguntas[preguntas$id == m$id_v4, ]
    if (length(jp) != 1 || nrow(q) != 1) {
      no_encontradas[[length(no_encontradas) + 1]] <- data.frame(
        id_v4 = m$id_v4, hoja_v3 = m$hoja_v3, fila_v3 = m$fila_v3)
      next
    }
    valor <- function(tabla, j, campo) if (campo == "pregunta") tabla$texto[j] else tabla[[campo]][j]
    cambios <- stats::setNames(as.list(rep("", length(CAMPOS_TEXTO_PREGUNTA))), CAMPOS_TEXTO_PREGUNTA)
    alguno <- FALSE
    for (campo in CAMPOS_TEXTO_PREGUNTA) {
      vp <- valor(pais, jp, campo)
      vb <- if (length(jb) == 1) valor(base, jb, campo) else ""
      if (cambio_de_pais(vp, vb, q[[campo]][1])) {
        cambios[[campo]] <- vp
        alguno <- TRUE
      }
    }
    if (!alguno) next
    filas[[length(filas) + 1]] <- c(list(id_pregunta = m$id_v4), cambios, list(motivo = MOTIVO_IMPORTACION_V3))
  }
  clave <- paste(mapeo$hoja_v3, mapeo$fila_v3)
  con_desc <- rowSums(vapply(pais[CAMPOS_DESCRIPTORES], nzchar, logical(nrow(pais)))) == 5
  fuera <- con_desc & !paste(pais$hoja, pais$fila) %in% clave
  list(
    preguntas = tabla_adaptacion(if (length(filas)) do.call(rbind, lapply(filas, as.data.frame)) else NULL,
                                 CAMPOS_ADAPTACION_PREGUNTA),
    no_encontradas = if (length(no_encontradas)) do.call(rbind, no_encontradas) else
      data.frame(id_v4 = character(), hoja_v3 = character(), fila_v3 = integer()),
    sin_mapeo = data.frame(hoja = pais$hoja[fuera], fila = pais$fila[fuera], texto = pais$texto[fuera])
  )
}

#' Changed glossary terms between a country V3 file and the V4 definition
#'
#' Terms keep the ID of the same row of the original V3 glossary. A term on a
#' row that has no term in the original is a new term, numbered from the
#' country code.
#'
#' @param pais,base Normalized glossary of the country file and of the original V3.
#' @param glosario Glossary tibble of the V4 definition.
#' @param codigo_pais Country code used in provisional IDs.
#' @return List with `glosario` and `sin_par` (country terms whose row is not a
#'   term of the original and could not be numbered, which does not happen:
#'   `sin_par` holds base terms missing from the country file).
#' @keywords internal
#' @noRd
cambios_glosario_v3 <- function(pais, base, glosario, codigo_pais) {
  filas <- list()
  sin_par <- list()
  for (i in which(nzchar(base$id))) {
    id <- base$id[i]
    jp <- which(pais$fila == base$fila[i])
    q <- glosario[glosario$id == id, ]
    if (length(jp) != 1 || nrow(q) != 1) {
      sin_par[[length(sin_par) + 1]] <- data.frame(fila = base$fila[i], id = id, termino = base$termino[i])
      next
    }
    campos <- c("termino", "definicion", "fuente")
    if (!any(mapply(cambio_de_pais, pais[jp, campos], base[i, campos], q[1, campos]))) next
    filas[[length(filas) + 1]] <- data.frame(
      id = id, termino = pais$termino[jp], definicion = pais$definicion[jp], fuente = pais$fuente[jp])
  }
  k <- 0L
  prefijo <- if (nzchar(codigo_pais)) paste0(codigo_pais, "-T-") else "NUEVO-T-"
  for (i in seq_len(nrow(pais))) {
    es_grupo <- !vacio(pais$termino[i]) & vacio(pais$definicion[i]) & vacio(pais$fuente[i])
    if (es_grupo || vacio(pais$termino[i])) next
    b <- base[base$fila == pais$fila[i], ]
    if (nrow(b) == 1 && nzchar(b$id)) next
    k <- k + 1L
    filas[[length(filas) + 1]] <- data.frame(
      id = sprintf("%s%03d", prefijo, k), termino = pais$termino[i],
      definicion = pais$definicion[i], fuente = pais$fuente[i])
  }
  list(
    glosario = tabla_adaptacion(if (length(filas)) do.call(rbind, filas) else NULL, CAMPOS_ADAPTACION_GLOSARIO),
    sin_par = if (length(sin_par)) do.call(rbind, sin_par) else
      data.frame(fila = integer(), id = character(), termino = character())
  )
}

#' Read a country's V3 adaptation
#'
#' Compares a country's V3 workbook with the original V3 workbook and keeps,
#' under the V4 IDs, only the texts the country changed. The link from a V3
#' row to a V4 question is `mapeo`, the table written by [convertir_v3()] as
#' `definiciones/mapeos/v3_v4.csv`: each row has `id_v4`, `hoja_v3` and
#' `fila_v3`. The mapping does not contain the adapted text.
#'
#' For each mapped question, and for each glossary row, a text is kept when
#' it differs from the original V3 and also differs from the V4 text once bold
#' markers are removed. A difference that exists only between the original V3
#' and the V4 comes from the conversion (normalization or the corrections list)
#' and is not a country adaptation. An empty cell in the country file is not
#' treated as a deletion, and neither is a difference that only moves the bold.
#' Changed questions get the reason "Texto distinto del de la V4 en el libro
#' V3 adaptado del país."; the V3 file has no place where the country recorded
#' one.
#'
#' A question row of the country file that has five descriptors and is not in
#' the mapping is not turned into a new question. It is reported in the
#' `informe` attribute, as `sin_mapeo`, and skipped. A mapped question the
#' country file does not have is reported as `no_encontradas` and skipped.
#' Glossary terms keep the ID of the same row of the original glossary. A
#' term on a row that has none in the original becomes a new term whose ID
#' starts with the country code.
#'
#' The territory list is not read from the V3 file. The sheets named A to E
#' are the units visited in one application, not the country's list, so
#' `territorios` is an argument. Scores are not read either: they belong to
#' that application, and the answer workbook records them on the question row.
#'
#' The glossary is read at the fixed V3 rows (2 to 35). A term added below
#' that range is not seen.
#'
#' @param archivo Path to the country's adapted V3 workbook.
#' @param archivo_base Path to the original V3 workbook the V4 was converted from.
#' @param def The V4 `hmd_definicion`.
#' @param mapeo The V3 to V4 mapping, as a data frame or as a path to the CSV.
#' @param id,pais,nombre_pais Identity of the adaptation.
#' @param territorios Territory list passed through to [nueva_adaptacion()].
#' @return An `hmd_adaptacion`. The attribute `informe` is a list with
#'   `no_encontradas`, `sin_mapeo` and `glosario_sin_par`.
#' @export
leer_adaptacion_v3 <- function(archivo, archivo_base, def, mapeo, id = "", pais = "",
                              nombre_pais = "", territorios = NULL) {
  stopifnot(inherits(def, "hmd_definicion"))
  if (is.character(mapeo) && length(mapeo) == 1) {
    mapeo <- utils::read.csv(mapeo, colClasses = "character", fileEncoding = "UTF-8",
                             na.strings = character(), strip.white = FALSE)
  }
  mapeo$fila_v3 <- as.integer(mapeo$fila_v3)
  pais_v3 <- normalizar_v3(leer_v3(archivo))
  base_v3 <- normalizar_v3(leer_v3(archivo_base))
  preg <- cambios_preguntas_v3(pais_v3$filas, base_v3$filas, def$preguntas, mapeo)
  glos <- cambios_glosario_v3(pais_v3$glosario, base_v3$glosario, def$glosario, pais)
  if (nrow(preg$preguntas)) preg$preguntas$estado <- "aprobada"
  if (nrow(glos$glosario)) glos$glosario$estado <- "aprobada"
  adaptacion <- nueva_adaptacion(
    id = id, pais = pais, nombre_pais = nombre_pais, version_base = def$version$id,
    territorios = territorios, preguntas = preg$preguntas, glosario = glos$glosario)
  validar_adaptacion(adaptacion, def)
  informe <- list(no_encontradas = preg$no_encontradas, sin_mapeo = preg$sin_mapeo,
                  glosario_sin_par = glos$sin_par)
  cat(sprintf("Adaptación %s: %d preguntas con texto distinto, %d términos, %d filas sin mapeo, %d preguntas mapeadas no encontradas, %d términos base sin par.\n",
              pais, nrow(adaptacion$preguntas), nrow(adaptacion$glosario), nrow(informe$sin_mapeo),
              nrow(informe$no_encontradas), nrow(informe$glosario_sin_par)))
  structure(adaptacion, informe = informe)
}
