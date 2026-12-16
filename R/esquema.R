#' @include utils.R
NULL

ARCHIVO_LAYOUT <- c("esquema", "layout.yaml")
ARCHIVO_DICCIONARIO <- c("esquema", "diccionario.yaml")

CLAVES_LAYOUT <- list(
  raiz = c("version", "hojas_fijas", "listas", "tipos_fila", "metadatos", "territorio", "preguntas_nuevas",
           "glosario", "registro_cargas", "conflictos", "respuestas"),
  hojas_fijas = c("instrucciones", "metadatos", "preguntas_nuevas", "glosario", "registro_cargas", "conflictos",
                  "referencia_nacional", "referencia_subnacional", "referencia_local"),
  listas = c("puntaje", "estado", "operacion", "estado_adaptacion", "riesgo", "nivel_territorio"),
  tipos_fila = c("encabezado", "pregunta", "establecimiento"),
  metadatos = c("col_etiqueta", "col_valor", "fila_titulo", "campos", "territorios"),
  metadatos_campo = c("campo", "etiqueta", "fila", "editable", "obligatorio"),
  metadatos_territorios = c("fila_titulo", "fila_encabezado", "filas_libres", "columnas"),
  territorio = c("fila_titulo", "col_etiqueta", "col_valor", "encabezado", "fila_aviso", "fila_encabezado_tabla",
                 "establecimiento", "columnas"),
  territorio_encabezado = c("campo", "etiqueta", "fila", "editable", "niveles"),
  territorio_establecimiento = c("campo", "etiqueta"),
  territorio_columna = c("campo", "etiqueta", "ancho", "llena", "adaptable", "lista"),
  columna_simple = c("campo", "etiqueta", "ancho"),
  preguntas_nuevas = c("fila_encabezado", "filas_libres", "columnas"),
  glosario = c("fila_encabezado", "columnas"),
  registro_cargas = c("fila_encabezado", "columnas"),
  conflictos = c("fila_encabezado", "columnas"),
  respuestas = "columnas"
)

CAMPOS_FIJOS_LAYOUT <- list(
  encabezado = c("nivel", "codigo_territorio", "nombre_territorio", "fecha_aplicacion", "equipo", "riesgo"),
  establecimiento = c("codigo_territorio", "nombre_territorio", "tipo_territorio", "riesgo"),
  columnas = c("id_pregunta", "tipo_fila", "no", "componente", "subcomponente", "pregunta", CAMPOS_DESCRIPTORES,
               "motivo_adaptacion", "puntaje", "estado", "motivo_exclusion", "desafio_pai", "desafio_ms",
               "desafio_otros_sectores", "desafio_ops",
               "recomendaciones", "comentarios", "evidencia_sugerida", "documentos_referencia",
               "evidencia_respaldo", "estado_adaptacion", "ultima_modificacion", "editor_fila", "operacion"),
  respuestas = c("id_monitoreo", "pais", "version", "id_adaptacion", "hoja", "nivel", "codigo_territorio",
                 "nombre_territorio", "codigo_superior", "tipo_territorio", "riesgo", "fecha_aplicacion", "equipo",
                 "id_pregunta", "puntaje", "puntaje_texto", "estado", "motivo_exclusion", "desafio_pai", "desafio_ms",
                 "desafio_otros_sectores", "desafio_ops", "recomendaciones", "comentarios", "evidencia_respaldo",
                 "pregunta_adaptada", paste0(CAMPOS_DESCRIPTORES, "_adaptado"), "motivo_adaptacion",
                 "estado_adaptacion", "operacion",
                 "ultima_modificacion", "editor_fila", "fila")
)

LLENA_LAYOUT <- c("generador", "equipo", "autores")
ARTEFACTOS_DICCIONARIO <- c("catalogo", "yaml", "libro", "respuestas")

#' Read the answer workbook layout
#'
#' Reads `inst/esquema/layout.yaml` and checks it with [validar_layout()],
#' stopping with every problem found. The generator and the reader both use
#' the result.
#'
#' @return List read from the YAML file.
#' @keywords internal
#' @noRd
layout_libro <- function() {
  archivo <- do.call(system.file, c(as.list(ARCHIVO_LAYOUT), package = "procesadorHMD", mustWork = TRUE))
  lay <- leer_yaml(archivo)
  problemas <- problemas_layout(lay, leer_diccionario())
  if (length(problemas)) {
    detener("El layout del libro (", archivo, ") tiene problemas:\n", paste("-", problemas, collapse = "\n"))
  }
  lay
}

#' Check a workbook layout file
#'
#' Checks a layout YAML against the rules described in [esquema_layout]:
#' required and unknown keys, value types, rows that collide, references to
#' lists, fields that the generator and the reader expect, and fields missing
#' from the data dictionary. Use it after editing the layout and before
#' generating workbooks.
#'
#' @param archivo Path to a layout YAML. By default, the layout installed with
#'   the package.
#' @return A character vector of problems, invisibly; empty when the layout is
#'   valid. The problems are also printed.
#' @seealso [esquema_layout] for the meaning of each key.
#' @export
validar_layout <- function(archivo = NULL) {
  archivo <- archivo %||% do.call(system.file, c(as.list(ARCHIVO_LAYOUT), package = "procesadorHMD", mustWork = TRUE))
  problemas <- problemas_layout(leer_yaml(archivo), leer_diccionario())
  if (length(problemas)) {
    cat(sprintf("El layout tiene %d %s:\n", length(problemas), if (length(problemas) == 1) "problema" else "problemas"),
        paste0("- ", problemas, "\n"), sep = "")
  } else {
    cat("El layout no tiene problemas.\n")
  }
  invisible(problemas)
}

#' Problems of a workbook layout
#'
#' The local helpers record problems with a path such as
#' `territorio > columnas > 3`, so a message says where to look in the file.
#' `claves()` reports missing and unknown keys of a mapping, `entero()` checks
#' positive whole numbers, `logico()` checks `true`/`false`, `texto()` checks
#' non-empty text, and `registros()` checks a list of records.
#'
#' @param lay List read from a layout YAML.
#' @param dic Data dictionary from `leer_diccionario()`.
#' @return Character vector of problems.
#' @keywords internal
#' @noRd
problemas_layout <- function(lay, dic) {
  p <- character()
  anotar <- function(ruta, ...) p <<- c(p, paste0(ruta, ": ", ...))
  claves <- function(x, permitidas, ruta, obligatorias = permitidas) {
    if (!is.list(x) || (length(x) && is.null(names(x)))) {
      anotar(ruta, "debe ser un grupo de claves (clave: valor).")
      return(FALSE)
    }
    for (k in setdiff(obligatorias, names(x))) anotar(ruta, "falta la clave «", k, "».")
    for (k in setdiff(names(x), permitidas)) anotar(ruta, "clave desconocida «", k, "».")
    TRUE
  }
  entero <- function(x, ruta) {
    ok <- is.numeric(x) && length(x) == 1 && !is.na(x) && x >= 1 && x == round(x)
    if (!ok) anotar(ruta, "debe ser un número entero mayor o igual que 1.")
    ok
  }
  logico <- function(x, ruta) {
    if (!is.null(x) && !(is.logical(x) && length(x) == 1 && !is.na(x))) anotar(ruta, "debe ser true o false.")
  }
  texto <- function(x, ruta) {
    ok <- is.character(x) && length(x) == 1 && nzchar(trimws(x))
    if (!ok) anotar(ruta, "debe ser un texto no vacío.")
    ok
  }
  registros <- function(lst, ruta, permitidas, obligatorias, enteros = character()) {
    if (!is.list(lst) || !length(lst) || !is.null(names(lst))) {
      anotar(ruta, "debe ser una lista de elementos que empiezan con «- ».")
      return(NULL)
    }
    for (i in seq_along(lst)) {
      r <- paste0(ruta, " > ", i)
      if (!claves(lst[[i]], permitidas, r, obligatorias)) next
      for (k in intersect(c("campo", "etiqueta"), names(lst[[i]]))) {
        v <- lst[[i]][[k]]
        if (is.logical(v)) {
          anotar(paste0(r, " > ", k), "YAML leyó un valor lógico; si escribió no, yes, on u off, póngalo entre comillas (por ejemplo \"no\").")
        } else {
          texto(v, paste0(r, " > ", k))
        }
      }
      for (k in intersect(enteros, names(lst[[i]]))) entero(lst[[i]][[k]], paste0(r, " > ", k))
      for (k in intersect(c("editable", "obligatorio", "adaptable"), names(lst[[i]]))) {
        logico(lst[[i]][[k]], paste0(r, " > ", k))
      }
    }
    t <- tabla_layout(lst)
    t$campo[!vapply(lst, function(x) is.character(x$campo), logical(1))] <- ""
    for (d in unique(t$campo[duplicated(t$campo) & nzchar(t$campo)])) anotar(ruta, "el campo «", d, "» está repetido.")
    for (d in unique(t$etiqueta[duplicated(t$etiqueta) & nzchar(t$etiqueta)])) {
      anotar(ruta, "la etiqueta «", d, "» está repetida; el lector reconoce los campos por su etiqueta.")
    }
    for (cp in setdiff(t$campo[nzchar(t$campo)], dic$campo)) {
      anotar(ruta, "el campo «", cp, "» no está en el diccionario de datos (diccionario.yaml).")
    }
    t
  }
  mismos_campos <- function(t, esperados, ruta) {
    if (is.null(t)) return(invisible())
    for (cp in setdiff(esperados, t$campo)) {
      anotar(ruta, "falta el campo «", cp, "»; el generador y el lector lo necesitan.")
    }
    for (cp in setdiff(t$campo[nzchar(t$campo)], esperados)) {
      anotar(ruta, "el campo «", cp, "» no se puede agregar solo en el layout; requiere cambios en el código del paquete.")
    }
  }
  prefijos <- function(valores, esperados, ruta) {
    n <- prefijo_lista(as.character(unlist(valores)))
    if (!identical(n, as.integer(esperados))) {
      anotar(ruta, "los valores deben empezar con los números ", paste(esperados, collapse = ", "),
             " en ese orden (por ejemplo, «", esperados[1], " - ...»); el lector usa ese número.")
    }
  }

  if (!claves(lay, CLAVES_LAYOUT$raiz, "layout")) return(p)
  if (!identical(lay$version, 1L) && !identical(lay$version, 1)) anotar("version", "esta versión del paquete lee el layout versión 1.")

  if (claves(lay$hojas_fijas, CLAVES_LAYOUT$hojas_fijas, "hojas_fijas")) {
    for (k in intersect(names(lay$hojas_fijas), CLAVES_LAYOUT$hojas_fijas)) {
      if (texto(lay$hojas_fijas[[k]], paste0("hojas_fijas > ", k)) && nchar(lay$hojas_fijas[[k]]) > 31) {
        anotar(paste0("hojas_fijas > ", k), "Excel admite nombres de hoja de hasta 31 caracteres.")
      }
    }
    nombres <- unlist(lay$hojas_fijas)
    for (d in unique(nombres[duplicated(nombres)])) anotar("hojas_fijas", "el nombre «", d, "» está repetido.")
  }

  if (claves(lay$listas, CLAVES_LAYOUT$listas, "listas")) {
    for (k in names(lay$listas)) {
      v <- lay$listas[[k]]
      if (!is.character(v) || !length(v) || any(!nzchar(v))) anotar(paste0("listas > ", k), "debe ser una lista de textos no vacíos.")
      if (any(grepl(",", v))) anotar(paste0("listas > ", k), "los valores no pueden contener comas; Excel las usa para separar la lista.")
    }
    prefijos(lay$listas$puntaje, 0:5, "listas > puntaje")
    prefijos(lay$listas$estado, 1:2, "listas > estado")
    prefijos(lay$listas$operacion, 1:2, "listas > operacion")
    if (!identical(as.character(unlist(lay$listas$nivel_territorio)), c("subnacional", "local"))) {
      anotar("listas > nivel_territorio", "debe ser exactamente [subnacional, local].")
    }
  }

  if (claves(lay$tipos_fila, CLAVES_LAYOUT$tipos_fila, "tipos_fila")) {
    for (k in names(lay$tipos_fila)) texto(lay$tipos_fila[[k]], paste0("tipos_fila > ", k))
    v <- unlist(lay$tipos_fila)
    for (d in unique(v[duplicated(v)])) anotar("tipos_fila", "el texto «", d, "» está repetido.")
  }

  lm <- lay$metadatos
  if (claves(lm, CLAVES_LAYOUT$metadatos, "metadatos")) {
    for (k in c("col_etiqueta", "col_valor", "fila_titulo")) entero(lm[[k]], paste0("metadatos > ", k))
    if (identical(lm$col_etiqueta, lm$col_valor)) anotar("metadatos", "col_etiqueta y col_valor deben ser distintas.")
    if (is.numeric(lm$col_valor) && identical(lm$col_valor + 1, as.numeric(lm$col_etiqueta))) {
      anotar("metadatos", "col_etiqueta no puede estar justo a la derecha de col_valor; ahí va la nota de los campos obligatorios.")
    }
    t <- registros(lm$campos, "metadatos > campos", CLAVES_LAYOUT$metadatos_campo, c("campo", "etiqueta", "fila"), "fila")
    lt <- lm$territorios
    if (claves(lt, CLAVES_LAYOUT$metadatos_territorios, "metadatos > territorios")) {
      for (k in c("fila_titulo", "fila_encabezado", "filas_libres")) entero(lt[[k]], paste0("metadatos > territorios > ", k))
      ct <- registros(lt$columnas, "metadatos > territorios > columnas", CLAVES_LAYOUT$columna_simple,
                      CLAVES_LAYOUT$columna_simple, "ancho")
      if (!is.null(ct)) {
        for (cp in setdiff(ct$campo, COLUMNAS$territorios)) {
          anotar("metadatos > territorios > columnas", "«", cp, "» no es una columna de la lista de territorios (",
                 paste(COLUMNAS$territorios, collapse = ", "), ").")
        }
        for (cp in setdiff(c("nivel", "codigo"), ct$campo)) {
          anotar("metadatos > territorios > columnas", "falta la columna «", cp, "».")
        }
      }
      if (!is.null(t) && is.numeric(lt$fila_titulo) && is.numeric(lt$fila_encabezado)) {
        if (any(t$fila >= lt$fila_titulo, na.rm = TRUE)) {
          anotar("metadatos", "todos los campos deben estar por encima de territorios > fila_titulo.")
        }
        if (lt$fila_encabezado <= lt$fila_titulo) {
          anotar("metadatos > territorios", "fila_encabezado debe estar debajo de fila_titulo.")
        }
      }
    }
    if (!is.null(t)) {
      for (d in unique(t$fila[duplicated(t$fila)])) anotar("metadatos > campos", "dos campos usan la fila ", d, ".")
      if (is.numeric(lm$fila_titulo) && any(t$fila <= lm$fila_titulo, na.rm = TRUE)) {
        anotar("metadatos > campos", "todos los campos deben estar debajo de fila_titulo.")
      }
      if (!"editor" %in% t$campo) anotar("metadatos > campos", "falta el campo «editor»; la carga lo exige.")
    }
  }

  lt <- lay$territorio
  if (claves(lt, CLAVES_LAYOUT$territorio, "territorio")) {
    for (k in c("fila_titulo", "col_etiqueta", "col_valor", "fila_aviso", "fila_encabezado_tabla")) {
      entero(lt[[k]], paste0("territorio > ", k))
    }
    cab <- registros(lt$encabezado, "territorio > encabezado", CLAVES_LAYOUT$territorio_encabezado,
                     c("campo", "etiqueta", "fila"), "fila")
    mismos_campos(cab, CAMPOS_FIJOS_LAYOUT$encabezado, "territorio > encabezado")
    if (!is.null(cab)) {
      for (i in seq_along(lt$encabezado)) {
        n <- lt$encabezado[[i]]$niveles
        if (!is.null(n) && !all(as.character(unlist(n)) %in% NIVELES)) {
          anotar(paste0("territorio > encabezado > ", i, " > niveles"), "solo admite nacional, subnacional y local.")
        }
      }
      for (d in unique(cab$fila[duplicated(cab$fila)])) anotar("territorio > encabezado", "dos campos usan la fila ", d, ".")
      if (is.numeric(lt$fila_titulo) && any(cab$fila <= lt$fila_titulo, na.rm = TRUE)) {
        anotar("territorio > encabezado", "todos los campos deben estar debajo de fila_titulo.")
      }
      if (is.numeric(lt$fila_aviso) && any(cab$fila >= lt$fila_aviso, na.rm = TRUE)) {
        anotar("territorio > encabezado", "todos los campos deben estar por encima de fila_aviso.")
      }
    }
    if (is.numeric(lt$fila_aviso) && is.numeric(lt$fila_encabezado_tabla) && lt$fila_encabezado_tabla <= lt$fila_aviso) {
      anotar("territorio", "fila_encabezado_tabla debe estar debajo de fila_aviso.")
    }
    est <- registros(lt$establecimiento, "territorio > establecimiento", CLAVES_LAYOUT$territorio_establecimiento,
                     CLAVES_LAYOUT$territorio_establecimiento)
    if (!is.null(est)) {
      for (cp in setdiff(est$campo, CAMPOS_FIJOS_LAYOUT$establecimiento)) {
        anotar("territorio > establecimiento", "«", cp, "» no se puede usar; los campos posibles son ",
               paste(CAMPOS_FIJOS_LAYOUT$establecimiento, collapse = ", "), ".")
      }
      if (!identical(est$campo[1], "codigo_territorio")) {
        anotar("territorio > establecimiento", "el primer campo debe ser codigo_territorio; con él empieza cada bloque.")
      }
    }
    cols <- registros(lt$columnas, "territorio > columnas", CLAVES_LAYOUT$territorio_columna,
                      c("campo", "etiqueta", "ancho", "llena"), "ancho")
    mismos_campos(cols, CAMPOS_FIJOS_LAYOUT$columnas, "territorio > columnas")
    if (!is.null(cols)) {
      for (i in which(!cols$llena %in% LLENA_LAYOUT)) {
        anotar(paste0("territorio > columnas > ", i, " > llena"), "debe ser ", paste(LLENA_LAYOUT, collapse = ", "), ".")
      }
      for (i in which(nzchar(cols$lista) & !cols$lista %in% names(lay$listas))) {
        anotar(paste0("territorio > columnas > ", i, " > lista"), "la lista «", cols$lista[i], "» no existe en listas.")
      }
      for (cp in c("puntaje", "estado", "operacion")) {
        lista_cp <- cols$lista[cols$campo == cp]
        if (length(lista_cp) == 1 && lista_cp %in% c("", names(lay$listas)) && lista_cp != cp) {
          anotar("territorio > columnas", "la columna «", cp, "» debe usar la lista «", cp, "».")
        }
      }
      if (!any(cols$adaptable)) anotar("territorio > columnas", "ninguna columna de texto está abierta en la fila de la pregunta.")
      n <- nrow(cols)
      for (k in c("col_etiqueta", "col_valor")) {
        v <- lt[[k]]
        if (is.numeric(v) && v > n) anotar(paste0("territorio > ", k), "la tabla solo tiene ", n, " columnas.")
        if (is.numeric(v) && v <= n && cols$campo[v] %in% c("id_pregunta", "tipo_fila")) {
          anotar(paste0("territorio > ", k), "no puede ser la columna de «", cols$campo[v], "»; el lector la usa para reconocer las filas.")
        }
      }
      if (identical(lt$col_etiqueta, lt$col_valor)) anotar("territorio", "col_etiqueta y col_valor deben ser distintas.")
    }
  }

  for (seccion in c("preguntas_nuevas", "glosario", "registro_cargas", "conflictos")) {
    s <- lay[[seccion]]
    if (!claves(s, CLAVES_LAYOUT[[seccion]], seccion)) next
    entero(s$fila_encabezado, paste0(seccion, " > fila_encabezado"))
    if (!is.null(s$filas_libres)) entero(s$filas_libres, paste0(seccion, " > filas_libres"))
    t <- registros(s$columnas, paste0(seccion, " > columnas"), CLAVES_LAYOUT$columna_simple,
                   CLAVES_LAYOUT$columna_simple, "ancho")
    if (seccion == "glosario" && !is.null(t)) {
      for (cp in setdiff(t$campo, c("termino", "variantes", "definicion", "fuente", "grupo", "id"))) {
        anotar("glosario > columnas", "«", cp, "» no es un campo del glosario.")
      }
    }
  }
  if (is.numeric(lay$preguntas_nuevas$fila_encabezado) && lay$preguntas_nuevas$fila_encabezado < 2) {
    anotar("preguntas_nuevas > fila_encabezado", "debe ser 2 o más; la fila 1 tiene el título de la hoja.")
  }

  if (claves(lay$respuestas, CLAVES_LAYOUT$respuestas, "respuestas")) {
    r <- as.character(unlist(lay$respuestas$columnas))
    for (cp in setdiff(CAMPOS_FIJOS_LAYOUT$respuestas, r)) anotar("respuestas > columnas", "falta «", cp, "».")
    for (cp in setdiff(r, CAMPOS_FIJOS_LAYOUT$respuestas)) {
      anotar("respuestas > columnas", "«", cp, "» no se puede agregar solo en el layout; requiere cambios en el lector.")
    }
    for (cp in setdiff(r, dic$campo)) anotar("respuestas > columnas", "«", cp, "» no está en el diccionario de datos.")
  }
  p
}

#' Read and check the data dictionary
#'
#' @return The dictionary as a tibble (see [diccionario_datos()]).
#' @keywords internal
#' @noRd
leer_diccionario <- function() {
  archivo <- do.call(system.file, c(as.list(ARCHIVO_DICCIONARIO), package = "procesadorHMD", mustWork = TRUE))
  x <- leer_yaml(archivo)
  d <- x$campos
  problemas <- character()
  permitidas <- c("campo", "tipo", "valores", "artefactos", "descripcion")
  for (i in seq_along(d)) {
    nombre <- d[[i]]$campo %||% paste0("elemento ", i)
    for (k in setdiff(c("campo", "tipo", "artefactos", "descripcion"), names(d[[i]]))) {
      problemas <- c(problemas, paste0(nombre, ": falta la clave «", k, "»."))
    }
    for (k in setdiff(names(d[[i]]), permitidas)) problemas <- c(problemas, paste0(nombre, ": clave desconocida «", k, "»."))
    for (a in setdiff(as.character(unlist(d[[i]]$artefactos)), ARTEFACTOS_DICCIONARIO)) {
      problemas <- c(problemas, paste0(nombre, ": artefacto desconocido «", a, "»."))
    }
  }
  campos <- vapply(d, function(x) as.character(x$campo %||% ""), character(1))
  for (cp in unique(campos[duplicated(campos)])) problemas <- c(problemas, paste0("el campo «", cp, "» está repetido."))
  if (length(problemas)) {
    detener("El diccionario de datos (", archivo, ") tiene problemas:\n", paste("-", problemas, collapse = "\n"))
  }
  tibble::tibble(
    campo = campos,
    tipo = columna_de_lista(d, "tipo"),
    valores = columna_de_lista(d, "valores", "lista"),
    artefactos = columna_de_lista(d, "artefactos", "lista"),
    descripcion = columna_de_lista(d, "descripcion")
  )
}

#' Data dictionary
#'
#' The single reference for the fields of the catalog, the YAML definitions,
#' the answer workbook and the answers table. It is read from
#' `inst/esquema/diccionario.yaml`; see [esquema_diccionario] for the format of
#' that file.
#'
#' @return Tibble with columns `campo`, `tipo`, `valores`, `artefactos` and
#'   `descripcion`; `valores` and `artefactos` are list columns.
#' @export
diccionario_datos <- function() leer_diccionario()

#' Turn a list of layout records into a data frame
#'
#' Layout entries such as columns or header fields are lists of records with
#' optional keys. Missing text keys become `""`, missing logical keys
#' (`editable`, `obligatorio`, `adaptable`) become `FALSE`, and `niveles`
#' becomes a list column.
#'
#' @param lst List of records from the layout.
#' @return Data frame with one row per record.
#' @keywords internal
#' @noRd
tabla_layout <- function(lst) {
  claves <- unique(unlist(lapply(lst, names)))
  logicas <- c("editable", "obligatorio", "adaptable")
  datos <- lapply(union(union(claves, logicas), c("campo", "etiqueta")), function(k) {
    if (k %in% logicas) return(vapply(lst, function(x) isTRUE(x[[k]]), logical(1)))
    if (k == "niveles") return(lapply(lst, function(x) as.character(unlist(x[[k]]))))
    if (k %in% c("fila", "ancho")) {
      return(vapply(lst, function(x) {
        v <- x[[k]]
        if (is.numeric(v) && length(v) == 1) as.numeric(v) else NA_real_
      }, numeric(1)))
    }
    vapply(lst, function(x) {
      v <- x[[k]]
      if (is.null(v) || !length(v)) "" else paste(as.character(unlist(v)), collapse = ", ")
    }, character(1))
  })
  names(datos) <- union(union(claves, logicas), c("campo", "etiqueta"))
  tibble::as_tibble(datos)
}
