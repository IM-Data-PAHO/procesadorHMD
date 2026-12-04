#' Build a country adaptation
#'
#' For now an adaptation holds the country and its territory list, which the
#' answer workbook generator uses to write the Metadatos list and one sheet
#' per subnational unit, with one block per facility on the local sheets.
#' Question changes and term substitutions are added in the adaptations stage.
#'
#' @param id Adaptation ID (for example `BOL-v4-3f9a2c`).
#' @param pais ISO three-letter country code.
#' @param nombre_pais Country name.
#' @param version_base ID of the tool version the adaptation applies to.
#' @param territorios Data frame with columns `nivel` (`"subnacional"` or
#'   `"local"`), `codigo`, `nombre`, `tipo` and `codigo_superior` (for
#'   facilities, the code of their subnational unit).
#' @return An object of class `hmd_adaptacion`.
#' @export
nueva_adaptacion <- function(id = "", pais = "", nombre_pais = "", version_base = "", territorios = NULL) {
  structure(
    list(id = id, pais = pais, nombre_pais = nombre_pais, version_base = version_base,
         territorios = normalizar_tabla(territorios, "territorios")),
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
