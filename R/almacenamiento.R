#' @include libro_consolidar.R
NULL

#' Read the stored state of a Monitoreo
#'
#' The state of a Monitoreo is the consolidated workbook. This function is the
#' seam a future storage service will replace. Today it reads that workbook.
#'
#' @param archivo Path of the consolidated workbook.
#' @param def The approved `hmd_definicion`.
#' @param adaptacion Optional `hmd_adaptacion`. Only its substitutions are used
#'   when deciding which cells are adaptations.
#' @return The list from [leer_libro_respuestas()].
#' @export
leer_estado <- function(archivo, def, adaptacion = NULL) {
  leer_libro_respuestas(archivo, def, adaptacion)
}

#' Store the state of a Monitoreo
#'
#' Today the state is the workbook itself, so storing it copies the file.
#'
#' @param archivo Path of the workbook to store.
#' @param destino Where the copy is written.
#' @return `destino`, invisibly.
#' @export
guardar_estado <- function(archivo, destino) {
  if (!file.exists(archivo)) detener("No se encuentra el libro: ", archivo)
  dir.create(dirname(destino), recursive = TRUE, showWarnings = FALSE)
  if (!file.copy(archivo, destino, overwrite = TRUE)) detener("No se pudo guardar el estado en ", destino)
  invisible(destino)
}

#' Record one upload against the stored state
#'
#' Today this is [consolidar_respuestas()]. The arguments are the same, so a
#' later storage service can take this place without changing the callers.
#'
#' @inheritParams consolidar_respuestas
#' @return The list from [consolidar_respuestas()].
#' @export
registrar_carga <- function(base, cargas, archivo, fecha = Sys.time(), def, simular = FALSE,
                            adaptacion = NULL) {
  consolidar_respuestas(base, cargas, archivo, fecha = fecha, def = def, simular = simular,
                        adaptacion = adaptacion)
}
