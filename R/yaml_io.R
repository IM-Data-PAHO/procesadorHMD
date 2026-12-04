OPCIONALES_PREGUNTA <- c("componente", "subcomponente", "evidencia_sugerida", "documentos_referencia",
                         "reemplaza_a", "nota_cambio")

#' Write text as UTF-8 with LF line endings
#'
#' Writes bytes in binary mode so Windows does not turn `\n` into `\r\n`; the
#' files then diff cleanly in git on any system. Creates the folder if needed.
#'
#' @param texto A single string.
#' @param archivo File path.
#' @keywords internal
#' @noRd
escribir_texto_lf <- function(texto, archivo) {
  dir.create(dirname(archivo), recursive = TRUE, showWarnings = FALSE)
  con <- file(archivo, open = "wb")
  on.exit(close(con))
  writeBin(charToRaw(enc2utf8(texto)), con)
}

#' Write a data frame as a CSV file with LF line endings
#'
#' Used for the V3 to V4 mapping, which lives next to the YAML files and is
#' versioned with them, so it gets the same encoding and line endings.
#'
#' @param df Data frame.
#' @param archivo File path.
#' @keywords internal
#' @noRd
escribir_csv <- function(df, archivo) {
  lineas <- utils::capture.output(utils::write.csv(df, stdout(), row.names = FALSE, na = ""))
  escribir_texto_lf(paste0(paste(lineas, collapse = "\n"), "\n"), archivo)
}

#' Write an R list as a YAML file
#'
#' Keeps accented characters as is (`unicode = TRUE`) and indents lists under
#' their key. Multi-line strings are written as literal blocks (`|-`).
#'
#' @param x List to write.
#' @param archivo File path.
#' @param comentario Optional lines written as YAML comments at the top.
#' @keywords internal
#' @noRd
escribir_yaml <- function(x, archivo, comentario = NULL) {
  cabecera <- if (length(comentario)) paste0(paste0("# ", comentario, collapse = "\n"), "\n") else ""
  escribir_texto_lf(paste0(cabecera, yaml::as.yaml(x, unicode = TRUE, indent.mapping.sequence = TRUE)), archivo)
}

COMENTARIO_DEFINICIONES <- c(
  "Written by procesadorHMD::escribir_definiciones(); comments added by hand are lost when it runs again.",
  "Reference for this file: ?procesadorHMD::formato_definiciones"
)

#' Read a YAML file as an R list
#'
#' @param archivo File path, read as UTF-8.
#' @return List; an empty file gives `list()`.
#' @keywords internal
#' @noRd
leer_yaml <- function(archivo) {
  texto <- readLines(archivo, encoding = "UTF-8", warn = FALSE)
  yaml::yaml.load(paste(texto, collapse = "\n")) %||% list()
}

#' Convert one table row into a named list for YAML
#'
#' Optional fields are left out when empty, which keeps the YAML files short.
#' List columns (such as `variantes`) become YAML sequences.
#'
#' @param df Tibble.
#' @param i Row number.
#' @param campos Columns to include, in output order.
#' @param opcionales Columns to omit when empty.
#' @return Named list.
#' @keywords internal
#' @noRd
fila_a_lista <- function(df, i, campos, opcionales = character()) {
  salida <- list()
  for (campo in campos) {
    v <- df[[campo]][[i]]
    if (campo %in% opcionales && (length(v) == 0 || identical(v, ""))) next
    salida[[campo]] <- if (is.list(df[[campo]])) as.list(v) else v
  }
  salida
}

#' Convert a table into a list of named lists for YAML
#'
#' @param df Tibble.
#' @param opcionales Columns to omit when empty.
#' @return List with one element per row.
#' @keywords internal
#' @noRd
tabla_a_lista <- function(df, opcionales = character()) {
  lapply(seq_len(nrow(df)), function(i) fila_a_lista(df, i, names(df), opcionales))
}

#' Convert questions into the YAML layout
#'
#' The level is not written, since each level has its own file. The five
#' descriptor columns become a single `descriptores` sequence, and optional
#' fields are left out when empty.
#'
#' @param p Questions tibble, usually for one level.
#' @return List with one named list per question.
#' @keywords internal
#' @noRd
preguntas_a_lista <- function(p) {
  lapply(seq_len(nrow(p)), function(i) {
    salida <- list(id = p$id[i])
    for (campo in c("componente", "subcomponente")) {
      if (nzchar(p[[campo]][i])) salida[[campo]] <- p[[campo]][i]
    }
    salida$orden <- p$orden[i]
    salida$pregunta <- p$pregunta[i]
    salida$descriptores <- as.list(unname(unlist(p[i, CAMPOS_DESCRIPTORES])))
    for (campo in setdiff(OPCIONALES_PREGUNTA, c("componente", "subcomponente"))) {
      if (nzchar(p[[campo]][i])) salida[[campo]] <- p[[campo]][i]
    }
    salida
  })
}

#' Extract one field from a list of YAML records as a column
#'
#' Missing fields become `""` (text), `NA` (integer) or `character()` (list).
#'
#' @param lst List of named lists read from YAML.
#' @param campo Field name.
#' @param tipo Column type: `"texto"`, `"entero"` or `"lista"`.
#' @return Character vector, integer vector or list.
#' @keywords internal
#' @noRd
columna_de_lista <- function(lst, campo, tipo = c("texto", "entero", "lista")) {
  tipo <- match.arg(tipo)
  vals <- lapply(lst, function(x) x[[campo]])
  switch(tipo,
    lista = lapply(vals, function(v) as.character(unlist(v))),
    entero = vapply(vals, function(v) if (is.null(v)) NA_integer_ else as.integer(v), integer(1)),
    texto = vapply(vals, function(v) if (is.null(v)) "" else as.character(v), character(1))
  )
}

#' Convert a list of YAML records into a standard table
#'
#' Builds the table column by column and passes it through
#' `normalizar_tabla()`.
#'
#' @param lst List of named lists read from YAML.
#' @param tipo Table name, one of `names(COLUMNAS)`.
#' @return Tibble.
#' @keywords internal
#' @noRd
lista_a_tabla <- function(lst, tipo) {
  if (!length(lst)) return(normalizar_tabla(NULL, tipo))
  cols <- COLUMNAS[[tipo]]
  datos <- lapply(cols, function(col) {
    columna_de_lista(lst, col, if (col == "variantes") "lista" else if (col == "orden") "entero" else "texto")
  })
  names(datos) <- cols
  normalizar_tabla(tibble::as_tibble(datos), tipo)
}

#' Convert one level's YAML questions into the questions table
#'
#' Inverse of `preguntas_a_lista()`: adds the level, spreads `descriptores`
#' into `nivel_1` to `nivel_5`, and fills missing optional fields. Stops if a
#' question does not have exactly five descriptors.
#'
#' @param lst List of question records read from YAML.
#' @param nivel Level of the file the questions came from.
#' @return Questions tibble.
#' @keywords internal
#' @noRd
lista_a_preguntas <- function(lst, nivel) {
  if (!length(lst)) return(normalizar_tabla(NULL, "preguntas"))
  descriptores <- lapply(lst, function(x) {
    d <- as.character(unlist(x$descriptores))
    if (length(d) != 5) detener("La pregunta ", x$id, " debe tener 5 descriptores; tiene ", length(d), ".")
    d
  })
  datos <- list(
    id = columna_de_lista(lst, "id"),
    nivel = rep(nivel, length(lst)),
    orden = columna_de_lista(lst, "orden", "entero"),
    pregunta = columna_de_lista(lst, "pregunta")
  )
  for (k in 1:5) datos[[CAMPOS_DESCRIPTORES[k]]] <- vapply(descriptores, `[`, character(1), k)
  for (campo in OPCIONALES_PREGUNTA) datos[[campo]] <- columna_de_lista(lst, campo)
  normalizar_tabla(tibble::as_tibble(datos), "preguntas")
}

#' Write a definition as YAML files
#'
#' Folder layout:
#' `version.yaml`, `componentes.yaml`, `subcomponentes.yaml`,
#' `preguntas/<nivel>.yaml`, `glosario/<idioma>.yaml`,
#' `traducciones/<idioma>.yaml`, `registro_ids.yaml` and `notas_version.yaml`.
#' Replaces those files and leaves other folders untouched (e.g., `mapeos/`).
#' Each file starts with a comment pointing to [formato_definiciones], where
#' every file and field is described. The local helper `escribir()` writes
#' one file with that comment.
#'
#' @param def An `hmd_definicion` object.
#' @param dir Destination folder.
#' @export
escribir_definiciones <- function(def, dir) {
  stopifnot(inherits(def, "hmd_definicion"))
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  previos <- c(
    file.path(dir, c("version.yaml", "componentes.yaml", "subcomponentes.yaml",
                     "registro_ids.yaml", "notas_version.yaml")),
    Sys.glob(file.path(dir, c("preguntas", "glosario", "traducciones"), "*.yaml"))
  )
  unlink(previos[file.exists(previos)])
  escribir <- function(x, archivo) escribir_yaml(x, archivo, COMENTARIO_DEFINICIONES)

  v <- def$version
  v$idiomas <- as.list(v$idiomas)
  escribir(v, file.path(dir, "version.yaml"))
  escribir(tabla_a_lista(def$componentes), file.path(dir, "componentes.yaml"))
  escribir(tabla_a_lista(def$subcomponentes, opcionales = "componente"),
                file.path(dir, "subcomponentes.yaml"))
  for (n in NIVELES) {
    p <- def$preguntas[def$preguntas$nivel == n, , drop = FALSE]
    escribir(preguntas_a_lista(p), file.path(dir, "preguntas", paste0(n, ".yaml")))
  }
  idioma <- if (nzchar(v$idioma_fuente)) v$idioma_fuente else "es"
  escribir(tabla_a_lista(def$glosario, opcionales = c("variantes", "grupo", "fuente")),
                file.path(dir, "glosario", paste0(idioma, ".yaml")))
  for (l in names(def$traducciones)) {
    tr <- def$traducciones[[l]]
    escribir(
      list(textos = tabla_a_lista(tr$textos),
           glosario = tabla_a_lista(tr$glosario, opcionales = "variantes")),
      file.path(dir, "traducciones", paste0(l, ".yaml"))
    )
  }
  escribir(tabla_a_lista(def$registro_ids, opcionales = "version_baja"),
                file.path(dir, "registro_ids.yaml"))
  escribir(tabla_a_lista(def$notas_version), file.path(dir, "notas_version.yaml"))
  invisible(dir)
}

#' Read a definition from YAML files
#'
#' Missing optional files (such as a level with no questions) count as empty.
#' The local helpers `ruta()` and `opcional()` build paths inside `dir` and
#' read a file only if it exists.
#'
#' @param dir Folder written by [escribir_definiciones()].
#' @return An `hmd_definicion` object.
#' @export
leer_definiciones <- function(dir) {
  if (!file.exists(file.path(dir, "version.yaml"))) {
    detener("No se encuentra version.yaml en ", dir, ".")
  }
  ruta <- function(...) file.path(dir, ...)
  opcional <- function(archivo) if (file.exists(archivo)) leer_yaml(archivo) else list()
  version <- leer_yaml(ruta("version.yaml"))
  idioma <- version$idioma_fuente %||% "es"
  preguntas <- do.call(rbind, lapply(NIVELES, function(n) {
    lista_a_preguntas(opcional(ruta("preguntas", paste0(n, ".yaml"))), n)
  }))
  archivos_tr <- Sys.glob(ruta("traducciones", "*.yaml"))
  traducciones <- lapply(archivos_tr, function(a) {
    x <- leer_yaml(a)
    list(textos = lista_a_tabla(x$textos, "traduccion_textos"),
         glosario = lista_a_tabla(x$glosario, "traduccion_glosario"))
  })
  names(traducciones) <- sub("\\.yaml$", "", basename(archivos_tr))
  nueva_definicion(
    version = version,
    componentes = lista_a_tabla(opcional(ruta("componentes.yaml")), "componentes"),
    subcomponentes = lista_a_tabla(opcional(ruta("subcomponentes.yaml")), "subcomponentes"),
    preguntas = preguntas,
    glosario = lista_a_tabla(opcional(ruta("glosario", paste0(idioma, ".yaml"))), "glosario"),
    registro_ids = lista_a_tabla(opcional(ruta("registro_ids.yaml")), "registro_ids"),
    notas_version = lista_a_tabla(opcional(ruta("notas_version.yaml")), "notas_version"),
    traducciones = traducciones
  )
}
