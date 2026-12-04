#' Validate a definition
#'
#' Checks uniqueness and format of codes and IDs, references between tables,
#' required texts, bold markers, the ID registry, uniqueness of glossary terms
#' and variants, and translation states.
#'
#' Rule codes start with the table they check: `V` version, `C` components,
#' `S` subcomponents, `P` questions, `R` ID registry, `G` glossary and `T`
#' translations. The local helpers are `agregar()`, which records findings for
#' a vector of objects, `duplicados()`, which lists repeated non-empty values,
#' and `comprobar_registro()`, which checks that existing IDs are active in
#' the registry and that active registry IDs exist.
#'
#' @param def An `hmd_definicion` object.
#' @return Tibble with columns `gravedad` (`"error"` or `"aviso"`), `regla`,
#'   `objeto` and `mensaje`. No rows when there are no findings.
#' @export
validar_definiciones <- function(def) {
  stopifnot(inherits(def, "hmd_definicion"))
  inc <- list()
  agregar <- function(gravedad, regla, objeto, mensaje) {
    if (!length(objeto)) return(invisible())
    inc[[length(inc) + 1]] <<- data.frame(gravedad = gravedad, regla = regla, objeto = objeto, mensaje = mensaje)
  }
  duplicados <- function(x) unique(x[duplicated(x) & nzchar(x)])

  if (!nzchar(def$version$id)) agregar("error", "V01", "versión", "La versión no tiene ID.")

  co <- def$componentes
  d <- duplicados(co$codigo)
  agregar("error", "C01", d, "Código de componente repetido.")
  m <- !grepl("^C[0-9]{2}$", co$codigo)
  agregar("error", "C02", co$codigo[m], "El código de componente debe tener el formato C00.")
  m <- vacio(co$nombre)
  agregar("error", "C03", co$codigo[m], "El componente no tiene nombre.")

  sc <- def$subcomponentes
  d <- duplicados(sc$codigo)
  agregar("error", "S01", d, "Código de subcomponente repetido.")
  m <- !sc$nivel %in% NIVELES
  agregar("error", "S02", sc$codigo[m], paste0("Nivel no válido: «", sc$nivel[m], "»."))
  m <- nzchar(sc$componente) & !sc$componente %in% co$codigo
  agregar("error", "S03", sc$codigo[m], paste0("El componente ", sc$componente[m], " no existe."))
  m <- vacio(sc$nombre)
  agregar("aviso", "S04", sc$codigo[m], "El subcomponente no tiene nombre.")

  p <- def$preguntas
  etiqueta <- ifelse(nzchar(p$id), p$id, paste0("(", p$nivel, ", orden ", p$orden, ")"))
  m <- vacio(p$id)
  agregar("error", "P01", etiqueta[m], "La pregunta no tiene ID.")
  d <- duplicados(p$id)
  agregar("error", "P02", d, "ID de pregunta repetido.")
  m <- !p$nivel %in% NIVELES
  agregar("error", "P04", etiqueta[m], paste0("Nivel no válido: «", p$nivel[m], "»."))
  esperado <- paste0("^", PREFIJO_NIVEL[match(p$nivel, NIVELES)], "-[0-9]{4}$")
  formato_ok <- vapply(seq_len(nrow(p)), function(i) grepl(esperado[i], p$id[i]), logical(1))
  m <- nzchar(p$id) & p$nivel %in% NIVELES & !formato_ok
  agregar("error", "P03", p$id[m], paste0("El ID no corresponde al formato del nivel ", p$nivel[m], "."))
  m <- p$nivel %in% c("nacional", "subnacional") & vacio(p$componente)
  agregar("error", "P05", etiqueta[m], "La pregunta no tiene componente.")
  m <- nzchar(p$componente) & !p$componente %in% co$codigo
  agregar("error", "P05", etiqueta[m], paste0("El componente ", p$componente[m], " no existe."))
  con_sc <- nzchar(p$subcomponente)
  i_sc <- match(p$subcomponente, sc$codigo)
  m <- con_sc & is.na(i_sc)
  agregar("error", "P06", etiqueta[m], paste0("El subcomponente ", p$subcomponente[m], " no existe."))
  m <- con_sc & !is.na(i_sc) & (sc$nivel[i_sc] != p$nivel | sc$componente[i_sc] != p$componente)
  agregar("error", "P06", etiqueta[m],
          paste0("El subcomponente ", p$subcomponente[m], " pertenece a otro nivel o componente."))
  m <- is.na(p$orden) | p$orden < 1
  agregar("error", "P07", etiqueta[m], "El orden debe ser un entero positivo.")
  clave <- paste(p$nivel, p$orden)
  m <- !is.na(p$orden) & clave %in% duplicados(clave)
  agregar("error", "P07", etiqueta[m], paste0("Orden repetido en el nivel ", p$nivel[m], "."))
  m <- vacio(p$pregunta)
  agregar("error", "P08", etiqueta[m], "La pregunta no tiene texto.")
  for (k in seq_along(CAMPOS_DESCRIPTORES)) {
    m <- vacio(p[[CAMPOS_DESCRIPTORES[k]]])
    agregar("error", "P08", etiqueta[m], paste0("Falta el descriptor del nivel ", k, "."))
  }
  for (campo in CAMPOS_TEXTO_PREGUNTA) {
    m <- !marcas_balanceadas(p[[campo]])
    agregar("error", "P09", etiqueta[m], paste0("Marcas de negrita (**) sin cerrar en «", campo, "»."))
  }
  reg <- def$registro_ids
  for (i in which(nzchar(p$reemplaza_a))) {
    ids <- separar_lista(p$reemplaza_a[i])[[1]]
    faltan <- setdiff(ids, reg$id)
    agregar("error", "P10", rep(etiqueta[i], length(faltan)),
            paste0("«Reemplaza a» menciona ", faltan, ", que no está en el registro de IDs."))
  }

  d <- duplicados(reg$id)
  agregar("error", "R01", d, "ID repetido en el registro.")
  m <- !reg$estado %in% ESTADOS_ID
  agregar("error", "R02", reg$id[m], paste0("Estado no válido en el registro: «", reg$estado[m], "»."))
  comprobar_registro <- function(ids, es_tipo, nombre) {
    vigentes <- reg$id[es_tipo & reg$estado == "vigente"]
    faltan <- setdiff(ids[nzchar(ids)], vigentes)
    agregar("error", "R03", faltan, paste0("El ", nombre, " no está vigente en el registro de IDs."))
    sobran <- setdiff(vigentes, ids)
    agregar("error", "R04", sobran, paste0("El registro marca este ", nombre, " como vigente, pero no existe."))
  }
  comprobar_registro(p$id, startsWith(reg$tipo, "pregunta"), "ID de pregunta")
  comprobar_registro(def$glosario$id, reg$tipo == "término de glosario", "ID de término")

  g <- def$glosario
  d <- duplicados(g$id)
  agregar("error", "G01", d, "ID de término repetido.")
  m <- vacio(g$termino)
  agregar("error", "G02", g$id[m], "El término no tiene texto.")
  m <- vacio(g$definicion)
  agregar("aviso", "G03", g$id[m], "El término no tiene definición.")
  formas <- data.frame(
    id = c(g$id, rep(g$id, lengths(g$variantes))),
    forma = c(g$termino, unlist(g$variantes))
  )
  formas$clave <- tolower(normalizar_texto(quitar_marcas(formas$forma)))
  formas <- formas[nzchar(formas$clave), , drop = FALSE]
  for (cl in duplicados(formas$clave)) {
    f <- formas[formas$clave == cl, ]
    agregar("error", "G04", paste(unique(f$id), collapse = ", "),
            paste0("«", f$forma[1], "» aparece más de una vez entre términos y variantes."))
  }

  traducibles <- paste(textos_traducibles(def)$objeto, textos_traducibles(def)$campo)
  for (l in names(def$traducciones)) {
    tr <- def$traducciones[[l]]
    for (tabla in c("textos", "glosario")) {
      t <- tr[[tabla]]
      obj <- if (tabla == "textos") paste(t$objeto, t$campo) else t$id
      m <- !t$estado %in% ESTADOS_TRADUCCION
      agregar("error", "T01", obj[m], paste0("Estado de traducción no válido (", l, "): «", t$estado[m], "»."))
    }
    t <- tr$textos
    m <- !paste(t$objeto, t$campo) %in% traducibles
    agregar("aviso", "T02", paste(t$objeto[m], t$campo[m]),
            paste0("La traducción (", l, ") corresponde a un texto que ya no existe."))
    m <- !tr$glosario$id %in% g$id
    agregar("aviso", "T03", tr$glosario$id[m],
            paste0("La traducción del glosario (", l, ") corresponde a un término que ya no existe."))
  }

  if (!length(inc)) {
    return(tibble::tibble(gravedad = character(), regla = character(), objeto = character(), mensaje = character()))
  }
  v <- do.call(rbind, inc)
  v <- v[order(v$gravedad != "error", v$regla, v$objeto, method = "radix"), ]
  rownames(v) <- NULL
  tibble::as_tibble(v)
}

#' Print a summary of validation findings
#'
#' @param v Result of [validar_definiciones()].
#' @export
resumen_validacion <- function(v) {
  if (!nrow(v)) {
    cat("Sin incidencias.\n")
    return(invisible(v))
  }
  cat(sprintf("%d errores, %d avisos\n", sum(v$gravedad == "error"), sum(v$gravedad == "aviso")))
  cat(sprintf("[%s] %s %s: %s\n", v$gravedad, v$regla, v$objeto, v$mensaje), sep = "")
  invisible(v)
}
