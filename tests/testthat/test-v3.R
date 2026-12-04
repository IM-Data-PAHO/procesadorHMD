test_that("the real V3 converts with the expected counts and no errors", {
  v3 <- buscar_v3()
  skip_if(length(v3) == 0, "No se encuentra el archivo de la V3")
  conv <- convertir_v3(v3[1], version = list(fecha = "2026-12-03"))
  def <- conv$definicion
  expect_equal(as.integer(table(factor(def$preguntas$nivel, levels = c("nacional", "subnacional", "local")))),
               c(106L, 66L, 22L))
  expect_equal(nrow(def$componentes), 13)
  expect_equal(nrow(def$glosario), 32)
  expect_equal(sum(validar_definiciones(def)$gravedad == "error"), 0)
  expect_false(any(grepl("Sanidad", unlist(def$preguntas[c("pregunta", paste0("nivel_", 1:5))]))))
  expect_equal(conv$mapeo$fila_v3[conv$mapeo$id_v4 == "S-0059"], 82)

  f <- withr::local_tempfile(fileext = ".xlsx")
  generar_catalogo(def, f)
  expect_identical(leer_catalogo(f), def)
  dir <- withr::local_tempdir()
  escribir_definiciones(def, dir)
  expect_identical(leer_definiciones(dir), def)
})

test_that("a correction that matches nothing stops the conversion", {
  v3 <- buscar_v3()
  skip_if(length(v3) == 0, "No se encuentra el archivo de la V3")
  corr <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("nivel,fila_v3,campo,buscar,reemplazar,motivo",
               "nacional,5,pregunta,texto inexistente,otro,prueba"), corr)
  expect_error(convertir_v3(v3[1], correcciones = corr), "no se encuentra «texto inexistente»")
})
