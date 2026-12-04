def_ejemplo <- function() {
  preguntas <- data.frame(
    id = c("N-0001", "N-0002", "L-0001"),
    nivel = c("nacional", "nacional", "local"),
    componente = c("C01", "C02", ""),
    subcomponente = c("", "N-C02-S01", "L-S01"),
    orden = c(1L, 2L, 1L),
    pregunta = c(
      "Existe un marco legal **vigente** para el PAI.",
      "Pregunta con < & > y \"comillas\".\nSegunda línea:\n1. Primer punto\n2. Segundo punto",
      "**Si el establecimiento cuenta con refrigeradores domésticos,** las vacunas están ordenadas."
    ),
    nivel_1 = c("**No** existe un marco legal.", "Uno", "No cumple"),
    nivel_2 = c("Existe un marco legal **obsoleto**.", "Dos", "Cumple **parcialmente**"),
    nivel_3 = c("Está en desarrollo.", "Tres", "Tres"),
    nivel_4 = c("Existe y se aplica **en parte**.", "Cuatro", "Cuatro"),
    nivel_5 = c("Existe y se aplica **plenamente**.", "Cinco <5>", "Cinco"),
    evidencia_sugerida = c("", "Acta firmada", ""),
    documentos_referencia = c("https://iris.paho.org/handle/10665.2/51819 página 15", "", ""),
    reemplaza_a = c("", "N-0003", ""),
    nota_cambio = c("", "Reemplaza una pregunta de la V3.", "")
  )
  glosario <- tibble::tibble(
    id = c("T-001", "T-002"),
    termino = c("Inmunización de rutina", "Caso confirmado (polio)"),
    variantes = list(c("vacunación de rutina", "inmunización regular"), character()),
    grupo = c("", "Polio"),
    definicion = c("La vacunación de rutina es una de las estrategias.", "Enfermedad paralítica flácida aguda."),
    fuente = c("OPS", "")
  )
  registro <- data.frame(
    id = c("L-0001", "N-0001", "N-0002", "N-0003", "T-001", "T-002"),
    tipo = c("pregunta local", rep("pregunta nacional", 3), rep("término de glosario", 2)),
    estado = c("vigente", "vigente", "vigente", "retirado", "vigente", "vigente"),
    version_alta = "HMD-PAI-v4.0",
    version_baja = c("", "", "", "HMD-PAI-prueba", "", "")
  )
  textos_en <- data.frame(
    objeto = c("C01", "N-0001", "N-0001"),
    campo = c("nombre", "pregunta", "nivel_1"),
    texto = c("Political priority", "There is a **current** legal framework for the EPI.", "Old translation"),
    estado = c("revisada", "borrador", "desactualizada"),
    huella = c(procesadorHMD::huella("Prioridad política"),
               procesadorHMD::huella("Existe un marco legal **vigente** para el PAI."),
               "0000000000")
  )
  glosario_en <- tibble::tibble(
    id = "T-001", termino = "Routine immunization", variantes = list("routine vaccination"),
    definicion = "Routine vaccination is one of the strategies.", estado = "revisada",
    huella = procesadorHMD:::huella_glosario("Inmunización de rutina",
                                             "La vacunación de rutina es una de las estrategias.")
  )
  procesadorHMD::nueva_definicion(
    version = list(id = "HMD-PAI-prueba", nombre = "Definición de prueba", version_anterior = "V3",
                   estado = "borrador", fecha = "2026-12-03", idioma_fuente = "es",
                   idiomas = c("en", "pt"), notas = "Primera línea.\nSegunda línea."),
    componentes = data.frame(codigo = c("C01", "C02"), nombre = c("Prioridad política", "Planificación y programación"),
                             orden = 1:2),
    subcomponentes = data.frame(codigo = c("N-C02-S01", "L-S01"), nivel = c("nacional", "local"),
                                componente = c("C02", ""), nombre = c("Plan nacional", "Estrategia"), orden = 1:2),
    preguntas = preguntas,
    glosario = glosario,
    registro_ids = registro,
    notas_version = data.frame(objeto = "N-0002", campo = "pregunta", antes = "Texto **anterior**.",
                               despues = "Texto nuevo.", motivo = "Errata de la V3."),
    traducciones = list(en = list(textos = textos_en, glosario = glosario_en))
  )
}

buscar_v3 <- function() {
  dir_hm <- testthat::test_path("..", "..", "..")
  a <- list.files(dir_hm, pattern = "^VERSI.*03 HMD.*\\.xlsx$", full.names = TRUE)
  a[!grepl("~\\$", basename(a))]
}
