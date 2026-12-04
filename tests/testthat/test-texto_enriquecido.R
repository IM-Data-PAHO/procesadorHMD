test_that("runs become text with markers", {
  expect_equal(segmentos_a_marcado(c("El ", "organigrama", " no"), c(FALSE, TRUE, FALSE)), "El **organigrama** no")
  expect_equal(segmentos_a_marcado(c("a", "b", "c"), c(TRUE, TRUE, FALSE)), "**ab**c")
  expect_equal(segmentos_a_marcado(c("a", " negrita ", "b"), c(FALSE, TRUE, FALSE)), "a **negrita** b")
  expect_equal(segmentos_a_marcado(c("a", "  ", "b"), c(FALSE, TRUE, FALSE)), "a  b")
  expect_equal(segmentos_a_marcado(c("", "x", ""), c(TRUE, FALSE, TRUE)), "x")
  expect_equal(segmentos_a_marcado(character(), logical()), "")
})

test_that("text with markers splits into segments", {
  s <- marcado_a_segmentos("**Todo** y a **b**")
  expect_equal(s$texto, c("Todo", " y a ", "b"))
  expect_equal(s$negrita, c(TRUE, FALSE, TRUE))
  expect_equal(nrow(marcado_a_segmentos("")), 0)
  expect_equal(quitar_marcas("a **b** c"), "a b c")
  expect_equal(marcas_balanceadas(c("a **b**", "a **b")), c(TRUE, FALSE))
})

test_that("the three forms of <b> are read correctly", {
  xml <- c(
    "<si><r><t>a </t></r><r><rPr><b/></rPr><t>b</t></r></si>",
    "<si><r><rPr><b val=\"1\"/></rPr><t>a</t></r><r><t> b</t></r></si>",
    "<si><r><rPr><b val=\"0\"/></rPr><t>a</t></r><r><rPr><b val=\"false\"/></rPr><t>b</t></r></si>",
    "<is><t>plano &amp; &lt;</t></is>"
  )
  expect_equal(xml_a_marcado(xml), c("a **b**", "**a** b", "ab", "plano & <"))
})

test_that("bold survives writing and reading with openxlsx2", {
  textos <- c("Uno **negrita** fin", "", "Dos < & >\nlínea 2", "Plano")
  wb <- openxlsx2::wb_workbook()$add_worksheet("H")
  wb$add_data("H", data.frame(t = marcado_a_texto_rico(textos)))
  f <- withr::local_tempfile(fileext = ".xlsx")
  wb$save(f)
  celdas <- leer_celdas(openxlsx2::wb_load(f), "H")
  expect_equal(celdas$texto[celdas$col == 1 & celdas$fila > 1], textos)
})
