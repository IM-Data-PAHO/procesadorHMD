#' Read a catalog workbook into a definition
#'
#' Inverse of [generar_catalogo()]. Columns are found by their header label,
#' so their order does not matter; computed (gray) columns are ignored. Bold
#' runs come back as `**` markers, texts are normalized with
#' [normalizar_texto()], and fully empty rows are dropped.
#'
#' Translations: a row is stored when it has text or its state is not
#' "pendiente". Its fingerprint is the one of the current source text, except
#' for rows marked "desactualizada", which keep the fingerprint shown in the
#' sheet until someone reviews them and changes the state.
#'
#' @param archivo Path to a catalog `.xlsx`.
#' @return An `hmd_definicion` object.
#' @export
leer_catalogo <- function(archivo) {
  if (!file.exists(archivo)) detener("No se encuentra el catálogo: ", archivo)
  wb <- openxlsx2::wb_load(archivo)
  hojas <- openxlsx2::wb_get_sheet_names(wb)
  version <- leer_hoja_version(wb, hojas)
  fuente <- if (nzchar(version$idioma_fuente %||% "")) version$idioma_fuente else "es"

  componentes <- leer_hoja_tabla(wb, hojas, formato_tabla("componentes"))
  subcomponentes <- leer_hoja_tabla(wb, hojas, formato_tabla("subcomponentes"))
  preguntas <- leer_hoja_tabla(wb, hojas, formato_tabla("preguntas"))
  glosario <- leer_hoja_tabla(wb, hojas, formato_tabla("glosario", fuente))
  registro <- leer_hoja_tabla(wb, hojas, formato_tabla("registro_ids"))
  notas <- leer_hoja_tabla(wb, hojas, formato_tabla("notas_version"))

  def <- nueva_definicion(
    version = version, componentes = componentes, subcomponentes = subcomponentes,
    preguntas = preguntas, glosario = glosario, registro_ids = registro, notas_version = notas
  )

  prefijo <- sub("{D}", "", FORMATO_CATALOGO$traduccion_textos$hoja, fixed = TRUE)
  idiomas <- tolower(substring(hojas[startsWith(hojas, prefijo)], nchar(prefijo) + 1))
  traducciones <- lapply(idiomas, function(l) {
    textos <- leer_hoja_tabla(wb, hojas, formato_tabla("traduccion_textos", fuente, l), incluir = "huella")
    formato_glosario <- formato_tabla("traduccion_glosario", fuente, l)
    glos <- if (formato_glosario$hoja %in% hojas) leer_hoja_tabla(wb, hojas, formato_glosario, incluir = "huella")
    list(textos = traducciones_guardadas_textos(def, textos),
         glosario = traducciones_guardadas_glosario(def, glos))
  })
  names(traducciones) <- idiomas
  def$traducciones <- normalizar_traducciones(traducciones)
  def
}

#' Read the "Versión" sheet
#'
#' Finds each field by its label in the first column and takes the value from
#' the second.
#'
#' @param wb Workbook.
#' @param hojas Sheet names of the workbook.
#' @return Version list.
#' @keywords internal
#' @noRd
leer_hoja_version <- function(wb, hojas) {
  if (!HOJA_VERSION %in% hojas) detener("El catálogo no tiene la hoja «", HOJA_VERSION, "».")
  m <- matriz_celdas(leer_celdas(wb, HOJA_VERSION))
  if (ncol(m) < 2) detener("La hoja «", HOJA_VERSION, "» está vacía.")
  etiquetas <- normalizar_texto(m[, 1])
  version <- lapply(names(ETIQUETAS_VERSION), function(campo) {
    i <- match(ETIQUETAS_VERSION[[campo]], etiquetas)
    valor <- if (is.na(i)) "" else normalizar_texto(m[i, 2])
    if (campo == "idiomas") separar_lista(valor)[[1]] else valor
  })
  names(version) <- names(ETIQUETAS_VERSION)
  version
}

#' Read one table sheet of the catalog
#'
#' Uses the first row as headers and returns the format's fields that are not
#' computed, plus the computed fields listed in `incluir`. Stops if the sheet
#' or one of those columns is missing.
#'
#' @param wb Workbook.
#' @param hojas Sheet names of the workbook.
#' @param formato Entry returned by `formato_tabla()`.
#' @param incluir Computed fields to read anyway.
#' @return Data frame with one column per field, normalized texts.
#' @keywords internal
#' @noRd
leer_hoja_tabla <- function(wb, hojas, formato, incluir = character()) {
  hoja <- formato$hoja
  if (!hoja %in% hojas) detener("El catálogo no tiene la hoja «", hoja, "».")
  campos <- setdiff(names(formato$columnas), setdiff(formato$calculadas, incluir))
  m <- matriz_celdas(leer_celdas(wb, hoja))
  encabezados <- if (nrow(m)) normalizar_texto(m[1, ]) else character()
  cols <- match(formato$columnas[campos], encabezados)
  if (anyNA(cols)) {
    detener("En la hoja «", hoja, "» falta la columna «", formato$columnas[campos][is.na(cols)][1], "».")
  }
  filas <- if (nrow(m) > 1) 2:nrow(m) else integer()
  datos <- as.data.frame(lapply(cols, function(j) normalizar_texto(m[filas, j])), stringsAsFactors = FALSE)
  names(datos) <- campos
  if (length(filas)) datos <- datos[rowSums(datos != "") > 0, , drop = FALSE]
  rownames(datos) <- NULL
  datos
}

#' Select and fingerprint the text translations read from a sheet
#'
#' @param def Definition with the source texts.
#' @param filas Rows read from the translation sheet.
#' @return Data frame with the `traduccion_textos` fields, only stored rows.
#' @keywords internal
#' @noRd
traducciones_guardadas_textos <- function(def, filas) {
  filas$estado[!nzchar(filas$estado)] <- "pendiente"
  filas <- filas[nzchar(filas$texto) | filas$estado != "pendiente", , drop = FALSE]
  base <- textos_traducibles(def)
  i <- match(paste(filas$objeto, filas$campo), paste(base$objeto, base$campo))
  actual <- huella(base$texto[i])
  conservar <- filas$estado == "desactualizada" | is.na(i)
  filas$huella <- ifelse(conservar, filas$huella, actual)
  filas
}

#' Select and fingerprint the glossary translations read from a sheet
#'
#' @param def Definition with the source glossary.
#' @param filas Rows read from the glossary translation sheet, or `NULL`.
#' @return Data frame with the `traduccion_glosario` fields, only stored rows.
#' @keywords internal
#' @noRd
traducciones_guardadas_glosario <- function(def, filas) {
  if (is.null(filas)) return(NULL)
  filas$estado[!nzchar(filas$estado)] <- "pendiente"
  con_texto <- nzchar(filas$termino) | nzchar(filas$variantes) | nzchar(filas$definicion)
  filas <- filas[con_texto | filas$estado != "pendiente", , drop = FALSE]
  g <- def$glosario
  i <- match(filas$id, g$id)
  actual <- huella_glosario(g$termino[i], g$definicion[i])
  conservar <- filas$estado == "desactualizada" | is.na(i)
  filas$huella <- ifelse(conservar, filas$huella, actual)
  filas
}
