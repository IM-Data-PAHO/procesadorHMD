test_that("un ID vacío recibe el siguiente y el mapeo distingue igual, nueva, retirada y reemplaza", {
  anterior <- def_ejemplo()
  catalogo <- def_ejemplo()
  catalogo$version$id <- "HMD-PAI-siguiente"
  catalogo$version$version_anterior <- "HMD-PAI-prueba"
  p <- catalogo$preguntas
  p <- p[p$id != "N-0002", ]
  nueva <- p[1, ]
  nueva$id <- ""
  nueva$orden <- 3L
  nueva$componente <- "C01"
  nueva$subcomponente <- ""
  nueva$pregunta <- "Pregunta que no estaba."
  nueva$reemplaza_a <- "N-0002; N-0003"
  nueva$nota_cambio <- "Sustituye a N-0002."
  catalogo$preguntas <- rbind(p, nueva)

  archivo <- withr::local_tempfile(fileext = ".csv")
  r <- procesar_catalogo(catalogo, anterior, archivo_mapeo = archivo)

  expect_equal(r$definicion$preguntas$id, c("N-0001", "N-0004", "L-0001"))
  reg <- r$definicion$registro_ids
  fila <- function(id) reg[reg$id == id, ]
  expect_equal(fila("N-0004")$estado, "vigente")
  expect_equal(fila("N-0004")$version_alta, "HMD-PAI-siguiente")
  expect_equal(fila("N-0004")$tipo, "pregunta nacional")
  expect_equal(fila("N-0002")$estado, "retirado")
  expect_equal(fila("N-0002")$version_baja, "HMD-PAI-siguiente")
  expect_equal(fila("N-0003")$estado, "retirado")
  expect_equal(fila("N-0003")$version_baja, "HMD-PAI-prueba")
  expect_equal(anterior$registro_ids$estado[anterior$registro_ids$id == "N-0002"], "vigente")

  expect_equal(
    r$mapeo[c("id_anterior", "id_nuevo", "relacion")],
    data.frame(
      id_anterior = c("L-0001", "N-0001", "", "N-0002", "N-0002", "N-0003"),
      id_nuevo = c("L-0001", "N-0001", "N-0004", "", "N-0004", "N-0004"),
      relacion = c("igual", "igual", "nueva", "retirada", "reemplaza", "reemplaza"),
      stringsAsFactors = FALSE
    )
  )
  escrito <- utils::read.csv(archivo, colClasses = "character", fileEncoding = "UTF-8")
  expect_equal(escrito$relacion, r$mapeo$relacion)
  expect_equal(nrow(validar_definiciones(r$definicion)), 0)
})

test_that("un ID inventado, uno retirado o la misma versión detienen el proceso", {
  anterior <- def_ejemplo()
  inventado <- def_ejemplo()
  inventado$version$id <- "HMD-PAI-siguiente"
  inventado$preguntas$id[inventado$preguntas$id == "N-0001"] <- "N-9999"
  expect_error(procesar_catalogo(inventado, anterior), "vacío")

  retirado <- def_ejemplo()
  retirado$version$id <- "HMD-PAI-siguiente"
  retirado$preguntas$id[retirado$preguntas$id == "N-0001"] <- "N-0003"
  expect_error(procesar_catalogo(retirado, anterior), "retirado")

  expect_error(procesar_catalogo(def_ejemplo(), anterior), "mismo ID")
})
