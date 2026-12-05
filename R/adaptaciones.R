#' @include utils.R
NULL

CAMPOS_ADAPTACION_PREGUNTA <- c("id_pregunta", CAMPOS_TEXTO_PREGUNTA, "motivo")
CAMPOS_ADAPTACION_NUEVA <- c("id", "nivel", "componente", "subcomponente", "territorio",
                             CAMPOS_TEXTO_PREGUNTA, "reemplaza_a", "motivo", "propuesta_por")
CAMPOS_ADAPTACION_GLOSARIO <- c("id", "termino", "definicion", "fuente")

#' Give an adaptation table its columns
#'
#' Missing columns arrive empty and `NA` becomes `""`, so a hand-built data
#' frame and one read back from YAML compare equal.
#'
#' @param df Data frame, or `NULL` for an empty table.
#' @param campos Column names, in order.
#' @return Tibble.
#' @keywords internal
#' @noRd
tabla_adaptacion <- function(df, campos) {
  if (is.null(df)) df <- data.frame()
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  n <- nrow(df)
  salida <- lapply(campos, function(col) {
    v <- if (col %in% names(df)) as.character(df[[col]]) else rep("", n)
    v[is.na(v)] <- ""
    v
  })
  tibble::as_tibble(stats::setNames(salida, campos))
}

#' Build a country adaptation
#'
#' An adaptation is the country's copy of one tool version. It holds the
#' territory list and three lists that start empty and are filled from the
#' country's V3 workbook by [leer_adaptacion_v3()], or by hand:
#'
#' * `preguntas`: one row per base question whose wording or descriptors
#'   differ. `id_pregunta` is the base question's ID. Empty text fields mean
#'   "unchanged". `motivo` says why the country changed it.
#' * `preguntas_nuevas`: questions the country adds. `id` is provisional and
#'   must not be an ID already in the registry.
#' * `glosario`: one row per term the country rewords, or a new term. An `id`
#'   that already exists in the base glossary is a substitution; any other id
#'   is a new term.
#'
#' The score of a question is not part of the adaptation. Teams record it on
#' the question row of the answer workbook.
#'
#' @param id Adaptation ID (for example `BOL-v4-3f9a2c`).
#' @param pais ISO three-letter country code.
#' @param nombre_pais Country name.
#' @param version_base ID of the tool version the adaptation applies to.
#' @param territorios Data frame with columns `nivel` (`"subnacional"` or
#'   `"local"`), `codigo`, `nombre`, `tipo` and `codigo_superior` (for
#'   facilities, the code of their subnational unit).
#' @param preguntas,preguntas_nuevas,glosario Data frames with the columns
#'   described above. `NULL` gives an empty list.
#' @return An object of class `hmd_adaptacion`.
#' @export
nueva_adaptacion <- function(id = "", pais = "", nombre_pais = "", version_base = "",
                             territorios = NULL, preguntas = NULL, preguntas_nuevas = NULL,
                             glosario = NULL) {
  structure(
    list(id = id, pais = pais, nombre_pais = nombre_pais, version_base = version_base,
         territorios = normalizar_tabla(territorios, "territorios"),
         preguntas = tabla_adaptacion(preguntas, CAMPOS_ADAPTACION_PREGUNTA),
         preguntas_nuevas = tabla_adaptacion(preguntas_nuevas, CAMPOS_ADAPTACION_NUEVA),
         glosario = tabla_adaptacion(glosario, CAMPOS_ADAPTACION_GLOSARIO)),
    class = "hmd_adaptacion"
  )
}

#' Check a territory list
#'
#' Codes must be present and unique; levels must be subnational or local;
#' every facility must point to a listed subnational unit, and subnational
#' units must not point to anything. Stops with every problem found.
#'
#' @param tr Territory table of an adaptation.
#' @return `tr`, invisibly.
#' @keywords internal
#' @noRd
validar_territorios <- function(tr) {
  problemas <- character()
  m <- !tr$nivel %in% c("subnacional", "local")
  problemas <- c(problemas, sprintf("Nivel no válido para %s: «%s».", tr$codigo[m], tr$nivel[m]))
  if (any(vacio(tr$codigo))) problemas <- c(problemas, "Hay territorios sin código.")
  d <- unique(tr$codigo[duplicated(tr$codigo) & nzchar(tr$codigo)])
  problemas <- c(problemas, sprintf("Código de territorio repetido: %s.", d))
  sub <- tr$codigo[tr$nivel == "subnacional"]
  m <- tr$nivel == "local" & !tr$codigo_superior %in% sub
  problemas <- c(problemas, sprintf("El establecimiento %s no pertenece a un territorio subnacional de la lista.", tr$codigo[m]))
  m <- tr$nivel == "subnacional" & nzchar(tr$codigo_superior)
  problemas <- c(problemas, sprintf("El territorio subnacional %s no debe tener territorio superior.", tr$codigo[m]))
  if (length(problemas)) detener("Lista de territorios con problemas:\n", paste("-", problemas, collapse = "\n"))
  invisible(tr)
}

#' Check an adaptation against its base version
#'
#' Checks the territory list and the three lists. Stops with every problem
#' found, each one naming the row. A list with no rows passes.
#'
#' * A changed question must name a question of the base version, once only,
#'   carry some adapted text, and give a reason.
#' * A new question must have a provisional ID that is not in the registry, a
#'   level, a text and five descriptors. National and subnational questions
#'   must name a component of the base version.
#' * A glossary row must have an ID and a term, once only. An ID of the base
#'   glossary is a substitution and must carry a new term or a new definition.
#'   Any other ID is a new term and must carry a definition, and its term must
#'   not repeat a term of the base glossary.
#'
#' @param adaptacion An `hmd_adaptacion` object.
#' @param def The `hmd_definicion` the adaptation applies to.
#' @return `adaptacion`, invisibly.
#' @export
validar_adaptacion <- function(adaptacion, def) {
  stopifnot(inherits(adaptacion, "hmd_adaptacion"), inherits(def, "hmd_definicion"))
  validar_territorios(adaptacion$territorios)
  problemas <- character()
  anotar <- function(...) {
    if (any(vapply(list(...), length, integer(1)) == 0)) return()
    problemas <<- c(problemas, paste0(...))
  }
  if (nzchar(adaptacion$version_base) && adaptacion$version_base != def$version$id) {
    anotar("La adaptación es de la versión «", adaptacion$version_base,
           "» y la definición es «", def$version$id, "».")
  }

  p <- adaptacion$preguntas
  ids <- def$preguntas$id
  faltan <- p$id_pregunta[nzchar(p$id_pregunta) & !p$id_pregunta %in% ids]
  anotar("Pregunta adaptada desconocida: ", faltan, ".")
  anotar("Hay una pregunta adaptada sin ID.", rep("", sum(vacio(p$id_pregunta))))
  d <- unique(p$id_pregunta[duplicated(p$id_pregunta) & nzchar(p$id_pregunta)])
  anotar("Pregunta adaptada repetida: ", d, ".")
  textos <- do.call(cbind, lapply(CAMPOS_TEXTO_PREGUNTA, function(campo) nzchar(p[[campo]])))
  sin_texto <- if (nrow(p)) rowSums(textos) == 0 else logical()
  anotar("La pregunta ", p$id_pregunta[sin_texto], " no tiene ningún texto adaptado.")
  sin_motivo <- nzchar(p$id_pregunta) & !nzchar(p$motivo)
  anotar("La pregunta ", p$id_pregunta[sin_motivo], " no tiene motivo.")

  n <- adaptacion$preguntas_nuevas
  anotar("Pregunta nueva sin ID.", rep("", sum(vacio(n$id))))
  d <- unique(n$id[duplicated(n$id) & nzchar(n$id)])
  anotar("ID de pregunta nueva repetido: ", d, ".")
  chocan <- n$id[n$id %in% def$registro_ids$id]
  anotar("El ID ", chocan, " ya está en el registro de la versión base.")
  mal_nivel <- !n$nivel %in% NIVELES
  anotar("Nivel no válido para la pregunta nueva ", n$id[mal_nivel], ": «", n$nivel[mal_nivel], "».")
  anotar("La pregunta nueva ", n$id[vacio(n$pregunta)], " no tiene texto.")
  for (campo in CAMPOS_DESCRIPTORES) {
    m <- vacio(n[[campo]])
    anotar("La pregunta nueva ", n$id[m], " no tiene ", campo, ".")
  }
  pide_comp <- n$nivel %in% c("nacional", "subnacional")
  anotar("La pregunta nueva ", n$id[pide_comp & vacio(n$componente)], " no tiene componente.")
  mal_comp <- pide_comp & nzchar(n$componente) & !n$componente %in% def$componentes$codigo
  anotar("La pregunta nueva ", n$id[mal_comp], " usa el componente «", n$componente[mal_comp], "», que no existe.")

  g <- adaptacion$glosario
  anotar("Término adaptado sin ID.", rep("", sum(vacio(g$id))))
  d <- unique(g$id[duplicated(g$id) & nzchar(g$id)])
  anotar("ID de término adaptado repetido: ", d, ".")
  anotar("El término ", g$id[vacio(g$termino)], " no tiene texto.")
  conocido <- g$id %in% def$glosario$id
  sin_cambio <- conocido & vacio(g$termino) & vacio(g$definicion)
  anotar("El término ", g$id[sin_cambio], " no cambia ni el término ni la definición.")
  nuevo <- !conocido & nzchar(g$id)
  anotar("El término nuevo ", g$id[nuevo & vacio(g$definicion)], " no tiene definición.")
  chocan <- g$id[nuevo & g$id %in% def$registro_ids$id]
  anotar("El ID ", chocan, " ya está en el registro de la versión base.")
  clave <- function(x) tolower(quitar_marcas(normalizar_texto(x)))
  base <- clave(def$glosario$termino)
  propios <- clave(g$termino)
  d <- unique(g$termino[duplicated(propios) & nzchar(propios)])
  anotar("Término repetido en la adaptación: «", d, "».")
  pisan <- nuevo & propios %in% base
  anotar("El término nuevo «", g$termino[pisan], "» ya existe en el glosario base.")

  if (length(problemas)) detener("Adaptación con problemas:\n", paste("-", problemas, collapse = "\n"))
  invisible(adaptacion)
}

#' Glossary shown in a country's workbook
#'
#' Substitutes the terms the adaptation rewords and appends its new terms.
#' The base definition is not modified.
#'
#' @param def An `hmd_definicion` object.
#' @param g Adaptation glossary table.
#' @return Glossary tibble.
#' @keywords internal
#' @noRd
glosario_adaptado <- function(def, g) {
  base <- def$glosario
  for (i in seq_len(nrow(g))) {
    j <- match(g$id[i], base$id)
    if (is.na(j)) {
      base <- tibble::add_row(base, id = g$id[i], termino = g$termino[i], variantes = list(character()),
                              grupo = "", definicion = g$definicion[i], fuente = g$fuente[i])
    } else {
      if (nzchar(g$termino[i])) base$termino[j] <- g$termino[i]
      if (nzchar(g$definicion[i])) base$definicion[j] <- g$definicion[i]
      if (nzchar(g$fuente[i])) base$fuente[j] <- g$fuente[i]
    }
  }
  base
}

#' Write an adaptation as YAML
#'
#' One file holds the identity, the territory list and the three lists. Empty
#' text fields of a changed question are left out.
#'
#' @param adaptacion An `hmd_adaptacion` object.
#' @param archivo Destination `.yaml` path.
#' @return `archivo`, invisibly.
#' @export
escribir_adaptacion <- function(adaptacion, archivo) {
  stopifnot(inherits(adaptacion, "hmd_adaptacion"))
  a <- adaptacion
  contenido <- list(
    id = a$id, pais = a$pais, nombre_pais = a$nombre_pais, version_base = a$version_base,
    territorios = tabla_a_lista(a$territorios),
    preguntas = tabla_a_lista(a$preguntas, opcionales = CAMPOS_TEXTO_PREGUNTA),
    preguntas_nuevas = tabla_a_lista(a$preguntas_nuevas, opcionales = c("componente", "subcomponente", "territorio", "reemplaza_a", "motivo", "propuesta_por")),
    glosario = tabla_a_lista(a$glosario, opcionales = "fuente")
  )
  escribir_yaml(contenido, archivo, c(
    "Written by procesadorHMD::escribir_adaptacion(); comments added by hand are lost when it runs again.",
    "Reference: ?procesadorHMD::leer_adaptacion_v3"
  ))
  invisible(archivo)
}

#' Read an adaptation written by [escribir_adaptacion()]
#'
#' @param archivo Path to the YAML file.
#' @return An `hmd_adaptacion` object.
#' @export
leer_adaptacion <- function(archivo) {
  x <- leer_yaml(archivo)
  filas <- function(lst, campos) {
    if (!length(lst)) return(tabla_adaptacion(NULL, campos))
    df <- do.call(rbind, lapply(lst, function(fila) {
      v <- stats::setNames(as.list(rep("", length(campos))), campos)
      for (k in intersect(names(fila), campos)) v[[k]] <- paste(as.character(fila[[k]]), collapse = "\n")
      as.data.frame(v, stringsAsFactors = FALSE)
    }))
    tabla_adaptacion(df, campos)
  }
  nueva_adaptacion(
    id = x$id %||% "", pais = x$pais %||% "", nombre_pais = x$nombre_pais %||% "",
    version_base = x$version_base %||% "",
    territorios = filas(x$territorios, COLUMNAS$territorios),
    preguntas = filas(x$preguntas, CAMPOS_ADAPTACION_PREGUNTA),
    preguntas_nuevas = filas(x$preguntas_nuevas, CAMPOS_ADAPTACION_NUEVA),
    glosario = filas(x$glosario, CAMPOS_ADAPTACION_GLOSARIO)
  )
}
