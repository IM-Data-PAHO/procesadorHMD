test_that("YAML round trip returns the same definition", {
  def <- def_ejemplo()
  dir <- withr::local_tempdir()
  escribir_definiciones(def, dir)
  expect_identical(leer_definiciones(dir), def)
})

test_that("YAML files are UTF-8 with LF line endings", {
  dir <- withr::local_tempdir()
  escribir_definiciones(def_ejemplo(), dir)
  bytes <- readBin(file.path(dir, "preguntas", "nacional.yaml"), "raw", 1e6)
  expect_false(any(bytes == as.raw(13)))
  texto <- rawToChar(bytes)
  Encoding(texto) <- "UTF-8"
  expect_match(texto, "Segunda línea", fixed = TRUE)
})

test_that("writing replaces previous files and keeps other folders", {
  dir <- withr::local_tempdir()
  def <- def_ejemplo()
  escribir_definiciones(def, dir)
  escribir_csv(data.frame(a = 1), file.path(dir, "mapeos", "v3_v4.csv"))
  def$traducciones <- list()
  escribir_definiciones(def, dir)
  expect_false(file.exists(file.path(dir, "traducciones", "en.yaml")))
  expect_true(file.exists(file.path(dir, "mapeos", "v3_v4.csv")))
  expect_identical(leer_definiciones(dir), def)
})

test_that("a question without five descriptors stops reading", {
  dir <- withr::local_tempdir()
  escribir_definiciones(def_ejemplo(), dir)
  archivo <- file.path(dir, "preguntas", "local.yaml")
  lineas <- readLines(archivo, encoding = "UTF-8")
  i <- grep("^    - Cinco$", lineas)
  writeLines(lineas[-i], archivo, useBytes = TRUE)
  expect_error(leer_definiciones(dir), "L-0001 debe tener 5 descriptores")
})
