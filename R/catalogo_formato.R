#' @include utils.R
NULL

FORMATO_CATALOGO <- list(
  componentes = list(
    hoja = "Componentes", tabla = "Componentes",
    columnas = c(codigo = "Código", nombre = "Nombre", orden = "Orden"),
    anchos = c(10, 60, 8)
  ),
  subcomponentes = list(
    hoja = "Subcomponentes", tabla = "Subcomponentes",
    columnas = c(codigo = "Código", nivel = "Nivel", componente = "Componente", nombre = "Nombre", orden = "Orden"),
    anchos = c(14, 13, 12, 60, 8)
  ),
  preguntas = list(
    hoja = "Preguntas", tabla = "Preguntas",
    columnas = c(id = "ID pregunta", nivel = "Nivel", componente = "Componente", subcomponente = "Subcomponente",
                 orden = "Orden", no_visible = "No visible", pregunta = "Pregunta",
                 nivel_1 = "Nivel 1", nivel_2 = "Nivel 2", nivel_3 = "Nivel 3", nivel_4 = "Nivel 4",
                 nivel_5 = "Nivel 5", evidencia_sugerida = "Evidencia sugerida",
                 documentos_referencia = "Documentos de referencia",
                 reemplaza_a = "Reemplaza a", nota_cambio = "Nota de cambio"),
    anchos = c(11, 12, 12, 14, 8, 8, 60, 40, 40, 40, 40, 40, 35, 40, 14, 30),
    ricas = c("pregunta", CAMPOS_DESCRIPTORES),
    calculadas = "no_visible"
  ),
  glosario = list(
    hoja = "Glosario {F}", tabla = "Glosario_{F}",
    columnas = c(id = "ID término", termino = "Término", variantes = "Variantes", grupo = "Grupo",
                 definicion = "Definición", fuente = "Fuente"),
    anchos = c(10, 30, 30, 18, 70, 50)
  ),
  traduccion_textos = list(
    hoja = "Traducción {D}", tabla = "Traduccion_{D}",
    columnas = c(objeto = "Objeto", campo = "Campo", texto_fuente = "Texto {F} (referencia)", texto = "Texto {D}",
                 estado = "Estado de traducción", huella = "Huella del texto fuente"),
    anchos = c(12, 10, 60, 60, 16, 12),
    ricas = c("texto_fuente", "texto"),
    calculadas = c("texto_fuente", "huella")
  ),
  traduccion_glosario = list(
    hoja = "Glosario {D}", tabla = "GlosarioTraducido_{D}",
    columnas = c(id = "ID término", termino_fuente = "Término {F} (referencia)",
                 definicion_fuente = "Definición {F} (referencia)", termino = "Término {D}",
                 variantes = "Variantes {D}", definicion = "Definición {D}", estado = "Estado",
                 huella = "Huella"),
    anchos = c(10, 30, 60, 30, 30, 60, 16, 12),
    calculadas = c("termino_fuente", "definicion_fuente", "huella")
  ),
  registro_ids = list(
    hoja = "Registro de IDs", tabla = "RegistroIDs",
    columnas = c(id = "ID", tipo = "Tipo", estado = "Estado", version_alta = "Versión de alta",
                 version_baja = "Versión de baja"),
    anchos = c(11, 22, 10, 16, 16)
  ),
  notas_version = list(
    hoja = "Notas de versión", tabla = "NotasVersion",
    columnas = c(objeto = "Objeto", campo = "Campo", antes = "Antes", despues = "Después", motivo = "Motivo"),
    anchos = c(14, 12, 60, 60, 50),
    ricas = c("antes", "despues")
  ),
  adaptaciones = list(
    hoja = "Adaptaciones registradas", tabla = "AdaptacionesRegistradas",
    columnas = c(pais = "País", nombre_pais = "Nombre del país", version_base = "Versión base",
                 id = "ID de adaptación"),
    anchos = c(10, 28, 20, 22),
    calculadas = "id"
  ),
  adaptaciones_preguntas = list(
    hoja = "Adaptaciones - preguntas", tabla = "AdaptacionesPreguntas",
    columnas = c(pais = "País", id_pregunta = "ID pregunta", pregunta = "Pregunta",
                 nivel_1 = "Nivel 1", nivel_2 = "Nivel 2", nivel_3 = "Nivel 3", nivel_4 = "Nivel 4",
                 nivel_5 = "Nivel 5", motivo = "Motivo", estado = "Estado de adaptación"),
    anchos = c(10, 14, 55, 36, 36, 36, 36, 36, 28, 18),
    ricas = c("pregunta", CAMPOS_DESCRIPTORES)
  ),
  adaptaciones_nuevas = list(
    hoja = "Adaptaciones - nuevas", tabla = "AdaptacionesNuevas",
    columnas = c(pais = "País", id = "ID temporal", nivel = "Nivel", componente = "Componente",
                 subcomponente = "Subcomponente", territorio = "Territorio", pregunta = "Pregunta",
                 nivel_1 = "Nivel 1", nivel_2 = "Nivel 2", nivel_3 = "Nivel 3", nivel_4 = "Nivel 4",
                 nivel_5 = "Nivel 5", reemplaza_a = "Reemplaza a", motivo = "Motivo",
                 propuesta_por = "Propuesta por", estado = "Estado de adaptación"),
    anchos = c(10, 14, 13, 12, 14, 16, 50, 28, 28, 28, 28, 28, 14, 28, 20, 18),
    ricas = c("pregunta", CAMPOS_DESCRIPTORES)
  ),
  adaptaciones_glosario = list(
    hoja = "Adaptaciones - glosario", tabla = "AdaptacionesGlosario",
    columnas = c(pais = "País", id = "ID término", termino = "Término", definicion = "Definición",
                 fuente = "Fuente", estado = "Estado de adaptación"),
    anchos = c(10, 12, 30, 60, 40, 18),
    ricas = c("termino", "definicion")
  ),
  adaptaciones_territorios = list(
    hoja = "Adaptaciones - territorios", tabla = "AdaptacionesTerritorios",
    columnas = c(pais = "País", nivel = "Nivel", codigo = "Código", nombre = "Nombre",
                 tipo = "Tipo", codigo_superior = "Código del territorio superior"),
    anchos = c(10, 14, 16, 36, 22, 24)
  )
)

ETIQUETAS_VERSION <- c(id = "ID de versión", nombre = "Nombre", version_anterior = "Versión anterior",
                       estado = "Estado", fecha = "Fecha", idioma_fuente = "Idioma fuente",
                       idiomas = "Idiomas de traducción", notas = "Notas")

HOJA_LEAME <- "Léame"
HOJA_VERSION <- "Versión"

#' Format of one catalog table for given languages
#'
#' Fills the placeholders of sheet names, table names and column labels with
#' language codes in upper case: `{F}` with the source language and `{D}` with
#' the translation language (for example, sheet "Traducción EN" with columns
#' "Texto ES (referencia)" and "Texto EN").
#'
#' @param tipo Name of an entry in `FORMATO_CATALOGO`.
#' @param fuente Source language code.
#' @param destino Translation language code, for translation tables.
#' @return The entry with its placeholders filled.
#' @keywords internal
#' @noRd
formato_tabla <- function(tipo, fuente = "es", destino = "") {
  f <- FORMATO_CATALOGO[[tipo]]
  llenar <- function(x) gsub("{D}", toupper(destino), gsub("{F}", toupper(fuente), x, fixed = TRUE), fixed = TRUE)
  f$hoja <- llenar(f$hoja)
  f$tabla <- llenar(f$tabla)
  f$columnas[] <- llenar(f$columnas)
  f
}

#' Language codes of a definition's translation sheets
#'
#' The languages declared in the version plus any language that already has
#' translations, so stored translations always get a sheet.
#'
#' @param def An `hmd_definicion` object.
#' @return Character vector of language codes.
#' @keywords internal
#' @noRd
idiomas_catalogo <- function(def) {
  fuente <- idioma_fuente(def)
  l <- unique(c(def$version$idiomas, names(def$traducciones)))
  l[nzchar(l) & l != fuente]
}

#' Source language of a definition
#'
#' @param def An `hmd_definicion` object.
#' @return The `idioma_fuente` of the version, or `"es"` when it is empty.
#' @keywords internal
#' @noRd
idioma_fuente <- function(def) {
  if (nzchar(def$version$idioma_fuente)) def$version$idioma_fuente else "es"
}
