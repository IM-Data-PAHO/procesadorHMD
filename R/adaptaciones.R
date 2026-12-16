#' @include utils.R
NULL

CAMPOS_ADAPTACION_PREGUNTA <- c("id_pregunta", CAMPOS_TEXTO_PREGUNTA, "motivo", "estado")
CAMPOS_ADAPTACION_NUEVA <- c("id", "nivel", "componente", "subcomponente", "territorio",
                             CAMPOS_TEXTO_PREGUNTA, "reemplaza_a", "motivo", "propuesta_por", "estado")
CAMPOS_ADAPTACION_GLOSARIO <- c("id", "termino", "definicion", "fuente", "estado")
CAMPOS_SUSTITUCION <- c("termino", "reemplazo", "nacional", "subnacional", "local")
ESTADOS_ADAPTACION <- c("propuesta", "aprobada", "rechazada")
ETIQUETAS_ESTADO_ADAPTACION <- c(propuesta = "Propuesta", aprobada = "Aprobada", rechazada = "Rechazada")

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
#'   "unchanged". `motivo` says why the country changed it. `estado` is
#'   `propuesta`, `aprobada` or `rechazada`.
#' * `preguntas_nuevas`: questions the country adds. `id` is provisional and
#'   must not be an ID already in the registry. `estado` is the same list.
#' * `glosario`: one row per term the country rewords, or a new term. An `id`
#'   that already exists in the base glossary is a substitution; any other id
#'   is a new term. `estado` is the same list. The glossary is stored in its
#'   own file; see [escribir_adaptacion()].
#' * `sustituciones`: terms replaced in the base wording, so a few country
#'   terms do not have to be rewritten on every question. `reemplazo` is the
#'   general replacement. `nacional`, `subnacional` and `local` are optional
#'   and, when filled, replace it at that level. A question the country
#'   already rewrote is left as written.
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
#' @param preguntas,preguntas_nuevas,glosario,sustituciones Data frames with
#'   the columns described above. `NULL` gives an empty list.
#' @return An object of class `hmd_adaptacion`.
#' @export
nueva_adaptacion <- function(id = "", pais = "", nombre_pais = "", version_base = "",
                             territorios = NULL, preguntas = NULL, preguntas_nuevas = NULL,
                             glosario = NULL, sustituciones = NULL) {
  structure(
    list(id = id, pais = pais, nombre_pais = nombre_pais, version_base = version_base,
         territorios = normalizar_tabla(territorios, "territorios"),
         preguntas = tabla_adaptacion(preguntas, CAMPOS_ADAPTACION_PREGUNTA),
         preguntas_nuevas = tabla_adaptacion(preguntas_nuevas, CAMPOS_ADAPTACION_NUEVA),
         glosario = tabla_adaptacion(glosario, CAMPOS_ADAPTACION_GLOSARIO),
         sustituciones = tabla_adaptacion(sustituciones, CAMPOS_SUSTITUCION)),
    class = "hmd_adaptacion"
  )
}

#' Empty substitution table
#'
#' @return Tibble with the substitution columns and no rows.
#' @keywords internal
#' @noRd
sustituciones_vacias <- function() tabla_adaptacion(NULL, CAMPOS_SUSTITUCION)

#' Replace country terms in one base text
#'
#' A filled level column wins over `reemplazo` on that level. Text a country
#' already wrote itself is not passed here.
#'
#' @param texto Base text.
#' @param nivel `nacional`, `subnacional` or `local`.
#' @param sustituciones Substitution table.
#' @return The text after the replacements.
#' @keywords internal
#' @noRd
aplicar_sustituciones <- function(texto, nivel, sustituciones) {
  if (is.null(sustituciones) || !nrow(sustituciones) || !nzchar(texto %||% "")) return(texto %||% "")
  for (i in seq_len(nrow(sustituciones))) {
    termino <- sustituciones$termino[i]
    if (!nzchar(termino)) next
    reemplazo <- sustituciones$reemplazo[i]
    if (nivel %in% CAMPOS_SUSTITUCION && nzchar(sustituciones[[nivel]][i])) reemplazo <- sustituciones[[nivel]][i]
    if (!nzchar(reemplazo)) next
    texto <- gsub(termino, reemplazo, texto, fixed = TRUE)
  }
  texto
}

#' Question text the generator prints when the country did not rewrite it
#'
#' Substitutions from `adaptacion` are applied. A question the country rewrote
#' is not part of this baseline: the reader compares the cell with this text
#' and treats a difference as the adaptation.
#'
#' @param def An `hmd_definicion` object.
#' @param adaptacion An `hmd_adaptacion`, or `NULL`. Only its substitutions are used.
#' @param id Question id.
#' @param nivel `nacional`, `subnacional` or `local`.
#' @return Named character vector of the question and the five descriptors, or
#'   `NULL` when `id` is not in the definition.
#' @keywords internal
#' @noRd
textos_base_pregunta <- function(def, adaptacion, id, nivel) {
  p <- def$preguntas[def$preguntas$id == id, , drop = FALSE]
  if (!nrow(p)) return(NULL)
  sust <- if (is.null(adaptacion)) sustituciones_vacias() else adaptacion$sustituciones
  stats::setNames(vapply(CAMPOS_TEXTO_PREGUNTA, function(campo) {
    aplicar_sustituciones(p[[campo]][1] %||% "", nivel, sust)
  }, character(1)), CAMPOS_TEXTO_PREGUNTA)
}

#' Adaptation fields for one question, empty where the cell matches the baseline
#'
#' @param visibles Named character vector of the cells as printed.
#' @param base Result of [textos_base_pregunta()], or `NULL`.
#' @return Named character vector. A field that matches the baseline is `""`.
#'   When `base` is `NULL`, every non-empty cell is kept.
#' @keywords internal
#' @noRd
textos_de_adaptacion <- function(visibles, base) {
  out <- stats::setNames(rep("", length(visibles)), names(visibles))
  for (campo in names(visibles)) {
    visible <- visibles[[campo]] %||% ""
    if (is.null(base)) {
      out[[campo]] <- visible
    } else if (!identical(texto_comparable(visible), texto_comparable(base[[campo]] %||% ""))) {
      out[[campo]] <- visible
    }
  }
  out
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
#' * `version_base` is required and has to be the definition's version id.
#' * A changed question must name a question of the base version, once only,
#'   carry some adapted text, and give a reason.
#' * A new question must have a provisional ID that is not in the registry, a
#'   level, a text and five descriptors. National and subnational questions
#'   must name a component of the base version.
#' * Every question, new question and glossary row must have `estado`
#'   `propuesta`, `aprobada` or `rechazada`.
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
  if (!nzchar(adaptacion$version_base %||% "")) {
    anotar("La adaptación no tiene versión base.")
  } else if (adaptacion$version_base != def$version$id) {
    anotar("La adaptación es de la versión «", adaptacion$version_base,
           "» y la definición es «", def$version$id, "».")
  }

  p <- adaptacion$preguntas
  ids <- def$preguntas$id
  faltan <- p$id_pregunta[nzchar(p$id_pregunta) & !p$id_pregunta %in% ids]
  for (id in faltan) {
    reg <- def$registro_ids[def$registro_ids$id == id, , drop = FALSE]
    quien <- def$preguntas$id[vapply(def$preguntas$reemplaza_a, function(x) id %in% separar_lista(x)[[1]], logical(1))]
    if (nrow(reg) && identical(reg$estado[1], "retirado")) {
      anotar("La pregunta ", id, " está retirada",
             if (length(quien)) paste0("; la reemplaza ", paste(quien, collapse = ", ")) else "", ".")
    } else {
      anotar("Pregunta adaptada desconocida: ", id, ".")
    }
  }
  anotar("Hay una pregunta adaptada sin ID.", rep("", sum(vacio(p$id_pregunta))))
  d <- unique(p$id_pregunta[duplicated(p$id_pregunta) & nzchar(p$id_pregunta)])
  anotar("Pregunta adaptada repetida: ", d, ".")
  textos <- do.call(cbind, lapply(CAMPOS_TEXTO_PREGUNTA, function(campo) nzchar(p[[campo]])))
  sin_texto <- if (nrow(p)) rowSums(textos) == 0 else logical()
  anotar("La pregunta ", p$id_pregunta[sin_texto], " no tiene ningún texto adaptado.")
  sin_motivo <- nzchar(p$id_pregunta) & !nzchar(p$motivo)
  anotar("La pregunta ", p$id_pregunta[sin_motivo], " no tiene motivo.")
  anotar("Estado no válido en la pregunta ", p$id_pregunta[!p$estado %in% ESTADOS_ADAPTACION],
         ": «", p$estado[!p$estado %in% ESTADOS_ADAPTACION], "». Use propuesta, aprobada o rechazada.")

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
  anotar("Estado no válido en la pregunta nueva ", n$id[!n$estado %in% ESTADOS_ADAPTACION],
         ": «", n$estado[!n$estado %in% ESTADOS_ADAPTACION], "». Use propuesta, aprobada o rechazada.")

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
  anotar("Estado no válido en el término ", g$id[!g$estado %in% ESTADOS_ADAPTACION],
         ": «", g$estado[!g$estado %in% ESTADOS_ADAPTACION], "». Use propuesta, aprobada o rechazada.")

  s <- adaptacion$sustituciones
  if (is.null(s)) s <- sustituciones_vacias()
  anotar("Hay una sustitución sin término.", rep("", sum(vacio(s$termino))))
  d <- unique(s$termino[duplicated(s$termino) & nzchar(s$termino)])
  anotar("Término sustituido repetido: «", d, "».")
  sin_reemplazo <- nzchar(s$termino) & !nzchar(s$reemplazo) & !nzchar(s$nacional) &
    !nzchar(s$subnacional) & !nzchar(s$local)
  anotar("La sustitución de «", s$termino[sin_reemplazo], "» no tiene reemplazo.")

  avisos <- character()
  for (i in seq_len(nrow(p))) {
    if (!nzchar(p$pregunta[i])) next
    igual <- def$preguntas$id[texto_comparable(def$preguntas$pregunta) == texto_comparable(p$pregunta[i])]
    if (length(igual)) {
      avisos <- c(avisos, paste0(
        "El texto de la adaptación de ", p$id_pregunta[i], " coincide con el de la pregunta ",
        paste(igual, collapse = ", "), "."
      ))
    }
  }

  if (length(problemas)) detener("Adaptación con problemas:\n", paste("-", problemas, collapse = "\n"))
  attr(adaptacion, "avisos") <- avisos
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

#' Label shown in workbooks and in the catalog for an adaptation status
#'
#' @param x Status, or the label itself.
#' @return The label, or `NA` when `x` is not a status.
#' @keywords internal
#' @noRd
etiqueta_estado_adaptacion <- function(x) {
  unname(ETIQUETAS_ESTADO_ADAPTACION[tolower(x)])
}

#' Canonical adaptation status
#'
#' @param x Status or its workbook label.
#' @return `propuesta`, `aprobada` or `rechazada`, or `NA` otherwise.
#' @keywords internal
#' @noRd
canon_estado_adaptacion <- function(x) {
  clave <- tolower(x)
  ifelse(clave %in% ESTADOS_ADAPTACION, clave, NA_character_)
}

#' Adaptation id computed from the content the consolidation cares about
#'
#' The glossary is not part of the fingerprint: it lives in its own file and
#' never travels through a Monitoreo. The id itself is not part of it either,
#' so saving the same content twice keeps the same id.
#'
#' @param adaptacion An `hmd_adaptacion` object.
#' @return Character id `PAI-v4-adap-` plus six hex characters, with the
#'   country code in place of `PAI`.
#' @keywords internal
#' @noRd
id_adaptacion <- function(adaptacion) {
  ordenar <- function(df, clave) {
    if (!nrow(df) || !clave %in% names(df)) return(df)
    df[order(df[[clave]]), , drop = FALSE]
  }
  bloque <- function(df) {
    if (!nrow(df)) return("")
    paste(apply(df, 1, function(fila) paste(as.character(fila), collapse = "\t")), collapse = "\n")
  }
  preguntas <- adaptacion$preguntas
  nuevas <- adaptacion$preguntas_nuevas
  texto <- paste(
    adaptacion$pais, adaptacion$nombre_pais, adaptacion$version_base,
    bloque(ordenar(adaptacion$territorios, "codigo")),
    bloque(ordenar(preguntas, "id_pregunta")),
    bloque(ordenar(nuevas, "id")),
    sep = "\n---\n"
  )
  if (nrow(adaptacion$sustituciones)) {
    texto <- paste(texto, bloque(ordenar(adaptacion$sustituciones, "termino")), sep = "\n---\n")
  }
  paste0(adaptacion$pais, "-v4-adap-", substr(digest::digest(texto, serialize = FALSE), 1, 6))
}

#' Path of the glossary file that sits next to an adaptation file
#'
#' @param archivo Path of the adaptation YAML.
#' @return Path of `<name>-glosario.yaml` in the same folder.
#' @keywords internal
#' @noRd
archivo_glosario_adaptacion <- function(archivo) {
  file.path(dirname(archivo), paste0(tools::file_path_sans_ext(basename(archivo)), "-glosario.yaml"))
}

#' Turn a YAML list of rows into an adaptation table
#'
#' @param lst List of named rows, or empty.
#' @param campos Column names, in order.
#' @return Tibble.
#' @keywords internal
#' @noRd
filas_adaptacion <- function(lst, campos) {
  if (!length(lst)) return(tabla_adaptacion(NULL, campos))
  df <- do.call(rbind, lapply(lst, function(fila) {
    v <- stats::setNames(as.list(rep("", length(campos))), campos)
    for (k in intersect(names(fila), campos)) v[[k]] <- paste(as.character(fila[[k]]), collapse = "\n")
    as.data.frame(v, stringsAsFactors = FALSE)
  }))
  tabla_adaptacion(df, campos)
}

#' Write an adaptation as YAML
#'
#' The adaptation file holds the identity, the territory list, the changed
#' questions and the new questions. The id written in the file is computed
#' from that content, so the `id` of the object is replaced. Empty text
#' fields of a changed question are left out.
#'
#' The glossary is a second file, `<name>-glosario.yaml`, in the same folder.
#' It is written only when `con_glosario` is `TRUE`. An adaptation produced by
#' [extraer_adaptacion()] has no glossary, and asking to write it stops,
#' because that would replace the country's glossary with an empty one.
#' Saving an extracted adaptation with the default leaves the glossary file
#' untouched.
#'
#' @param adaptacion An `hmd_adaptacion` object.
#' @param archivo Destination `.yaml` path.
#' @param con_glosario Write the glossary file as well. Default `FALSE`.
#' @return `archivo`, invisibly.
#' @export
escribir_adaptacion <- function(adaptacion, archivo, con_glosario = FALSE) {
  stopifnot(inherits(adaptacion, "hmd_adaptacion"))
  if (isTRUE(con_glosario) && isTRUE(attr(adaptacion, "sin_glosario"))) {
    detener("Esta adaptación salió de un libro de respuestas y no trae glosario. ",
            "escribir_adaptacion() no puede escribir el glosario: reemplazaría el del país por uno vacío. ",
            "Guárdela sin con_glosario y conserve el archivo de glosario que ya existe.")
  }
  a <- adaptacion
  a$id <- id_adaptacion(a)
  contenido <- list(
    id = a$id, pais = a$pais, nombre_pais = a$nombre_pais, version_base = a$version_base,
    territorios = tabla_a_lista(a$territorios),
    preguntas = tabla_a_lista(a$preguntas, opcionales = CAMPOS_TEXTO_PREGUNTA),
    preguntas_nuevas = tabla_a_lista(a$preguntas_nuevas, opcionales = c("componente", "subcomponente", "territorio", "reemplaza_a", "motivo", "propuesta_por"))
  )
  if (nrow(a$sustituciones)) contenido$sustituciones <- tabla_a_lista(a$sustituciones)
  escribir_yaml(contenido, archivo, c(
    "Written by procesadorHMD::escribir_adaptacion(); comments added by hand are lost when it runs again.",
    "The glossary lives in the companion file <name>-glosario.yaml. Reference: ?procesadorHMD::escribir_adaptacion"
  ))
  if (isTRUE(con_glosario)) {
    escribir_yaml(
      list(glosario = tabla_a_lista(a$glosario, opcionales = "fuente")),
      archivo_glosario_adaptacion(archivo),
      c("Glossary of the adaptation. Written by procesadorHMD::escribir_adaptacion().",
        "Only the authors change it, through the catalog. A Monitoreo never proposes glossary entries.")
    )
  }
  invisible(archivo)
}

#' Read an adaptation written by [escribir_adaptacion()]
#'
#' The glossary is read from `<name>-glosario.yaml` in the same folder when
#' that file exists. Otherwise the glossary inside the adaptation file is
#' used, which is how files written before the glossary was split still read.
#'
#' @param archivo Path to the YAML file.
#' @return An `hmd_adaptacion` object. Its `id` is the one stored in the file.
#' @export
leer_adaptacion <- function(archivo) {
  x <- leer_yaml(archivo)
  glosario <- x$glosario
  companion <- archivo_glosario_adaptacion(archivo)
  if (file.exists(companion)) glosario <- leer_yaml(companion)$glosario
  nueva_adaptacion(
    id = x$id %||% "", pais = x$pais %||% "", nombre_pais = x$nombre_pais %||% "",
    version_base = x$version_base %||% "",
    territorios = filas_adaptacion(x$territorios, COLUMNAS$territorios),
    preguntas = filas_adaptacion(x$preguntas, CAMPOS_ADAPTACION_PREGUNTA),
    preguntas_nuevas = filas_adaptacion(x$preguntas_nuevas, CAMPOS_ADAPTACION_NUEVA),
    glosario = filas_adaptacion(glosario, CAMPOS_ADAPTACION_GLOSARIO),
    sustituciones = filas_adaptacion(x$sustituciones, CAMPOS_SUSTITUCION)
  )
}
