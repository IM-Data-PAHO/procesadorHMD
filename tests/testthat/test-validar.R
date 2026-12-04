test_that("the example definition has no findings", {
  expect_equal(nrow(validar_definiciones(def_ejemplo())), 0)
})

test_that("validation findings are reported", {
  def <- def_ejemplo()
  def$preguntas$id[3] <- "N-0001"
  def$preguntas$nivel_3[1] <- ""
  def$preguntas$pregunta[2] <- "Texto con **negrita sin cerrar"
  def$preguntas$componente[2] <- "C09"
  def$glosario$variantes[[2]] <- "Inmunización de rutina"
  def$subcomponentes$nombre[1] <- ""
  expect_snapshot(resumen_validacion(validar_definiciones(def)))
})
