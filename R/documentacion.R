#' Layout of the answer workbook (`layout.yaml`)
#'
#' @description
#' `inst/esquema/layout.yaml` says where each field of the answer workbook
#' goes. [generar_libro_respuestas()] writes every field where the layout says,
#' and [leer_libro_respuestas()] looks for it in the same place, so one file
#' drives both. This page describes every key of the file. What each field
#' *means* is described in the data dictionary (see [esquema_diccionario]).
#'
#' The layout is checked every time it is loaded. [validar_layout()] runs the
#' same check on any file and lists every problem with its location, such as
#' `territorio > columnas > 3 > llena: debe ser generador, equipo, autores.`
#'
#' The article "Referencia del layout del libro" covers the same content with
#' worked examples.
#'
#' @section Editing the layout:
#' 1. Edit `inst/esquema/layout.yaml` in the package source.
#' 2. Run `validar_layout("inst/esquema/layout.yaml")` and fix every problem.
#' 3. Reload the package (`devtools::load_all()`) or reinstall it. Workbooks
#'    are not generated while the layout has problems.
#' 4. Generate a template, open it in Excel, and run the package tests
#'    (`devtools::test()`).
#'
#' The reader checks every label at the position the layout gives. A workbook
#' generated with one layout cannot be read with a layout that moved or
#' renamed its fields, so change the layout between Monitoreos, never during
#' one.
#'
#' @section What can change in the YAML alone:
#' * Labels (`etiqueta`), column widths (`ancho`) and every row and column
#'   position.
#' * Names of the fixed sheets (`hojas_fijas`).
#' * Texts of the dropdown lists and of the row types, keeping the numeric
#'   prefixes the reader relies on.
#' * The order of the columns of every table.
#' * Who fills each column of the territory sheets (`llena`), which columns are
#'   adaptable (`adaptable`) and which header fields are editable.
#' * Metadata fields: they can be added, removed or moved, except `editor`.
#' * Columns of "Preguntas nuevas", "Registro de cargas" and "Conflictos", the glossary
#'   fields shown in "Glosario", and the columns of the territory list in
#'   "Metadatos" (any of `nivel`, `codigo`, `nombre`, `tipo`,
#'   `codigo_superior`, with `nivel` and `codigo` required).
#'
#' Every field named in the layout must exist in the data dictionary.
#'
#' @section What requires changes in the package code:
#' * Adding or removing columns of the territory sheets' table, header fields
#'   of the territory sheets, facility fields, or columns of the answers table
#'   (`respuestas`). The reader fills those fields by name.
#' * Colors, sheet titles and the text of "Instrucciones".
#' * The number of maturity levels (five descriptors per question).
#'
#' [validar_layout()] reports these cases as "requiere cambios en el código".
#'
#' @section Value types:
#' * **row**: whole number from 1; Excel row number.
#' * **column**: whole number from 1; 1 is column A, 2 is B, and so on.
#' * **`ancho`**: Excel column width, in characters.
#' * **`etiqueta`**: text shown in the workbook. The reader compares it
#'   exactly, ignoring repeated spaces, so labels must be unique within their
#'   table or header block.
#' * **`campo`**: field name from the data dictionary. It does not appear in
#'   the workbook.
#' * **logical**: `true` or `false`; when absent, `false`.
#'
#' Quote any text that YAML would read as something else: `no`, `yes`, `on`,
#' `off`, `true`, `false` and `null` become logical values unless quoted (the
#' question-number field is written `campo: "no"`), and text containing `: `
#' or starting with a symbol needs quotes too.
#'
#' @section Top-level keys:
#' | Key | Content |
#' |---|---|
#' | `version` | Layout format version. This package reads version `1`. |
#' | `hojas_fijas` | Names of the sheets that every workbook has. |
#' | `listas` | Values of the dropdown lists. |
#' | `tipos_fila` | Texts of the "Tipo de fila" column. |
#' | `metadatos` | The "Metadatos" sheet. |
#' | `territorio` | The territory sheets (national, subnational and local). |
#' | `preguntas_nuevas` | The "Preguntas nuevas" sheet. |
#' | `glosario` | The "Glosario" sheet. |
#' | `registro_cargas` | The "Registro de cargas" sheet. |
#' | `conflictos` | The "Conflictos" sheet. |
#' | `respuestas` | Columns of the answers table returned by the reader. |
#'
#' Every key is required, and unknown keys are reported: a misspelled key is
#' an error, not a silently ignored setting.
#'
#' @section `hojas_fijas`:
#' Keys `instrucciones`, `metadatos`, `preguntas_nuevas`, `glosario`,
#' `registro_cargas`, `conflictos`, `referencia_nacional`,
#' `referencia_subnacional` and `referencia_local`, each with a sheet name of
#' at most 31 characters (the Excel limit). Names must be different. The three
#' reference sheets show the original question texts, locked and in gray. The
#' package does not read them. Every other sheet of a workbook is read as a
#' territory sheet.
#'
#' @section `listas`:
#' | Key | Used for | Rule |
#' |---|---|---|
#' | `puntaje` | Score | Six values starting with 0 to 5, in that order. The reader keeps the number. |
#' | `estado` | Question state | Two values starting with 1 (included) and 2 (excluded). |
#' | `operacion` | Upload operation | Two values starting with 1 (overwrite) and 2 (delete). |
#' | `riesgo` | Risk level | Any texts. |
#' | `nivel_territorio` | Level in the territory list | Exactly `[subnacional, local]`. |
#'
#' Values cannot contain commas, because Excel uses them to separate the items
#' of a list. The number at the start of each value is what the reader keeps,
#' so the texts can be reworded or translated without breaking older uploads.
#'
#' @section `tipos_fila`:
#' Keys `encabezado` (component and subcomponent title rows), `pregunta` and
#' `establecimiento`, each with the text shown in the "Tipo de fila" column.
#' Texts must be different. A question occupies one row.
#'
#' @section `metadatos`:
#' | Key | Type | Meaning |
#' |---|---|---|
#' | `col_etiqueta` | column | Column of the field labels. |
#' | `col_valor` | column | Column of the values. The column to its right holds the "required" note, so `col_etiqueta` cannot be there. |
#' | `fila_titulo` | row | Row of the sheet title. |
#' | `campos` | list | One element per metadata field (below). |
#' | `territorios` | group | The territory list (below). |
#'
#' Each element of `campos` has:
#' * `campo` (required): field name. `editor` must be present.
#' * `etiqueta` (required): label.
#' * `fila` (required): row, below `fila_titulo`, above the territory list,
#'   and different for each field.
#' * `editable`: `true` makes the value cell yellow and unlocked.
#' * `obligatorio`: `true` turns the empty cell red and adds the note
#'   "Obligatorio para cargar el libro."
#'
#' The generator fills `pais`, `nombre_pais`, `id_monitoreo` (country, year
#' and a short hash, empty on the vanilla workbook),
#' `version`, `id_adaptacion`, `idioma` and `fecha_generacion`; any other field
#' starts empty. The reader returns every field.
#'
#' `territorios` has `fila_titulo` (row of its title), `fila_encabezado` (row
#' of the table header, below the title), `filas_libres` (blank rows for
#' territories added during the Monitoreo) and `columnas`, a list of columns
#' with `campo`, `etiqueta` and `ancho`.
#'
#' @section `territorio`:
#' Applies to every territory sheet.
#'
#' | Key | Type | Meaning |
#' |---|---|---|
#' | `fila_titulo` | row | Row of the sheet title. |
#' | `col_etiqueta` | column | Column of the header labels and of the facility labels. |
#' | `col_valor` | column | Column of the header values and of the facility values. |
#' | `encabezado` | list | Header fields (below). |
#' | `fila_aviso` | row | Row of the warning about the sheet structure. Header fields go above it. |
#' | `fila_encabezado_tabla` | row | Row of the table header, below `fila_aviso`. |
#' | `establecimiento` | list | Fields of each facility block on local sheets (below). |
#' | `columnas` | list | Columns of the table (below). |
#'
#' `col_etiqueta` and `col_valor` are positions in the table too: facility
#' labels and values are written in those columns of the facility rows. They
#' cannot be the columns of `id_pregunta` or `tipo_fila`, which the reader uses
#' to recognize each row.
#'
#' Each element of `encabezado` has `campo`, `etiqueta`, `fila`, optionally
#' `editable` and optionally `niveles`, the levels whose sheets show the field
#' (any of `nacional`, `subnacional`, `local`; all levels when absent). The
#' fields are `nivel`, `codigo_territorio`, `nombre_territorio`,
#' `fecha_aplicacion`, `equipo` and `riesgo`.
#'
#' Each element of `establecimiento` has `campo` and `etiqueta`. The fields are
#' any of `codigo_territorio`, `nombre_territorio`, `tipo_territorio` and
#' `riesgo`, and the first must be `codigo_territorio`: the reader starts a new
#' facility at that row.
#'
#' Each element of `columnas` has:
#' * `campo`, `etiqueta` and `ancho` (required).
#' * `llena` (required): who fills the column. `generador` (gray and locked,
#'   written by the package), `equipo` (yellow and editable in question rows)
#'   or `autores` (gray and locked, for texts the tool authors maintain in the
#'   definition, such as the suggested evidence). Locked cells are gray;
#'   yellow cells are the editable ones.
#' * `adaptable`: `true` makes the cell editable on the question row. Question
#'   text, the five descriptors and the adaptation reason use it. At least
#'   one column must be adaptable.
#' * `lista`: name of a list in `listas`, for a dropdown in question rows.
#'   `puntaje`, `estado` and `operacion` must use the list of the same name.
#'
#' The table must have exactly these columns, in any order: `id_pregunta`,
#' `tipo_fila`, `no`, `componente`, `subcomponente`, `pregunta`, `nivel_1` to
#' `nivel_5`, `motivo_adaptacion`, `puntaje`, `estado`, `motivo_exclusion`,
#' `desafio_pai`, `desafio_ms`, `desafio_otros_sectores`, `desafio_ops`,
#' `recomendaciones`, `comentarios`, `evidencia_sugerida`,
#' `documentos_referencia`, `evidencia_respaldo`, `estado_adaptacion`,
#' `ultima_modificacion`, `editor_fila` and `operacion`.
#' `motivo_exclusion` is "Motivo de exclusión". `motivo_adaptacion` is "Motivo de la
#' adaptación", unlocked on the question row, empty when the text is the
#' original. `estado_adaptacion` is "Estado de adaptación" (`Propuesta`,
#' `Aprobada`, `Rechazada`). The generator and the consolidation write it on
#' the question row. "Preguntas nuevas" has the same status column. The
#' reader returns the label in `estado_adaptacion`.
#'
#' @section `preguntas_nuevas`, `glosario`, `registro_cargas` and `conflictos`:
#' Each has `fila_encabezado` (row of the table header) and `columnas` (list
#' with `campo`, `etiqueta` and `ancho`). "Preguntas nuevas" also has
#' `filas_libres`, and its header cannot be in row 1, which holds the title.
#' Its `nivel`, `componente` and `puntaje` columns get dropdowns when present.
#' It also has `estado_adaptacion`, gray and locked, with the same three
#' values as the question row.
#'
#' "Glosario" columns can be any of `termino`, `variantes`, `definicion`,
#' `fuente`, `grupo` and `id`. Its body is gray and locked. "Registro de
#' cargas" only has its header; consolidation adds a row per run. "Conflictos"
#' only has its header; consolidation adds one row per attempted value that
#' was not kept. Its columns are `codigo_territorio`, `nombre_territorio`,
#' `id_pregunta`, `campo`, `valor_conservado`, `valor_intentado` and `editor`.
#'
#' @section `respuestas`:
#' `columnas` lists the columns of the answers table returned by
#' [leer_libro_respuestas()], in output order. The order can change; the set
#' of columns cannot.
#'
#' @seealso [validar_layout()], [esquema_diccionario], [formato_definiciones],
#'   [generar_libro_respuestas()], [leer_libro_respuestas()].
#' @name esquema_layout
NULL

#' Data dictionary file (`diccionario.yaml`)
#'
#' @description
#' `inst/esquema/diccionario.yaml` describes every field used by the catalog,
#' the YAML definitions, the answer workbook and the answers table. It is the
#' reference for what a field means; the layout (see [esquema_layout]) only
#' says where a field goes. [diccionario_datos()] returns it as a table.
#'
#' @section Format:
#' The file has `version` (currently `1`) and `campos`, a list with one
#' element per field:
#'
#' | Key | Required | Content |
#' |---|---|---|
#' | `campo` | yes | Field name, unique in the dictionary. Quote it if YAML would read it as a logical value (for example `campo: "no"`). |
#' | `tipo` | yes | Kind of value: `código`, `texto`, `texto con negrita`, `entero`, `fecha`, `lista`, `lista de códigos` or `lista de textos`. |
#' | `valores` | no | Allowed values, as a list, when the field takes values from a fixed set. |
#' | `artefactos` | yes | Where the field appears: any of `catalogo` (Excel catalog), `yaml` (definition files), `libro` (answer workbook) and `respuestas` (answers table returned by the reader). |
#' | `descripcion` | yes | What the field means, in plain language. |
#'
#' Unknown keys, repeated fields and unknown artifacts stop the package from
#' loading the dictionary, with a message naming each problem.
#'
#' @section Rules:
#' * Every field named in `layout.yaml` must be in the dictionary;
#'   [validar_layout()] reports the ones that are not.
#' * A field keeps one name across every artifact. When a name means slightly
#'   different things in different tables (for example `estado`), the
#'   description says so.
#' * Add the field to the dictionary before using it in the layout.
#'
#' @seealso [diccionario_datos()], [esquema_layout].
#' @name esquema_diccionario
NULL

#' Definition files (`definiciones/`)
#'
#' @description
#' A tool version is a folder of YAML files. [leer_definiciones()] reads it,
#' [escribir_definiciones()] writes it, [validar_definiciones()] checks it, and
#' the Excel catalog ([generar_catalogo()], [leer_catalogo()]) shows the same
#' content for editing. The folder is the official source: the catalog and the
#' answer workbooks are generated from it.
#'
#' The article "Archivos de definiciones" covers the same content with
#' examples.
#'
#' @section Folder:
#' | File | Content |
#' |---|---|
#' | `version.yaml` | Identity of the version (required). |
#' | `componentes.yaml` | Components. |
#' | `subcomponentes.yaml` | Subcomponents. |
#' | `preguntas/nacional.yaml`, `subnacional.yaml`, `local.yaml` | Questions of each level. |
#' | `glosario/<idioma>.yaml` | Glossary in the source language (for example `glosario/es.yaml`). |
#' | `traducciones/<idioma>.yaml` | Translations into one language (for example `traducciones/en.yaml`). |
#' | `registro_ids.yaml` | Every ID ever issued, with its state. |
#' | `notas_version.yaml` | Release notes: changes against the previous version. |
#' | `mapeos/` | Links to older or external formats, used only by imports (see below). |
#'
#' Missing files count as empty, except `version.yaml`. [escribir_definiciones()]
#' rewrites every file except `mapeos/`, in a fixed order and format, so
#' comments added by hand are lost when the folder is written again (for
#' example after editing the catalog).
#'
#' @section Text conventions:
#' * Bold is written `**like this**` in question texts and descriptors; the
#'   catalog and the workbooks show it as Excel bold.
#' * Texts are normalized on reading: repeated spaces, spaces at line ends and
#'   before punctuation, and repeated blank lines are removed.
#' * Optional fields are left out of the files when empty.
#'
#' @section `version.yaml`:
#' | Field | Content |
#' |---|---|
#' | `id` | Version ID, for example `HMD-PAI-v4.0`. Required (rule V01). |
#' | `nombre` | Full name of the version. |
#' | `version_anterior` | The version this one comes from. |
#' | `estado` | Free text describing the state, for example `borrador`. |
#' | `fecha` | Date of the version, `YYYY-MM-DD`. |
#' | `idioma_fuente` | Language the authors write in, for example `es`. Names the glossary file. |
#' | `idiomas` | Target languages, as a list, for example `[en]`. The catalog gets a translation sheet for each. |
#' | `notas` | Free notes. |
#'
#' @section `componentes.yaml`:
#' A list with `codigo` (format `C00`, unique), `nombre` (required) and
#' `orden` (position among components).
#'
#' @section `subcomponentes.yaml`:
#' A list with `codigo` (unique; for example `N-C02-S01` or `L-S01`), `nivel`
#' (`nacional`, `subnacional` or `local`), `componente` (code of an existing
#' component; absent at the local level), `nombre` (a warning when empty) and
#' `orden` (position within the level).
#'
#' @section `preguntas/<nivel>.yaml`:
#' The level comes from the file name. Each question has:
#' * `id` (required): `N-0000`, `S-0000` or `L-0000` by level, unique, and
#'   active in the ID registry. IDs are permanent and never reused.
#' * `componente`: required at the national and subnational levels; must
#'   exist.
#' * `subcomponente`: optional; must exist and belong to the same level and
#'   component.
#' * `orden` (required): position within the level, a positive whole number,
#'   unique within the level.
#' * `pregunta` (required): question text.
#' * `descriptores` (required): exactly five texts, maturity levels 1 to 5.
#' * `evidencia_sugerida`, `documentos_referencia`: optional texts.
#' * `reemplaza_a`: optional; IDs of the questions this one replaces,
#'   separated by semicolons, each in the ID registry.
#' * `nota_cambio`: optional explanation of a change.
#'
#' @section `glosario/<idioma>.yaml`:
#' A list with `id` (for example `T-001`, unique, active in the registry),
#' `termino` (required), `variantes` (optional list of other forms of the
#' term), `grupo` (optional theme, for example `Polio`), `definicion` (a
#' warning when empty) and `fuente` (optional). A term or variant can appear
#' only once in the whole glossary, ignoring case and bold (rule G04), because
#' each form must lead to one definition.
#'
#' @section `traducciones/<idioma>.yaml`:
#' Two lists:
#' * `textos`: `objeto` (component or subcomponent code, or question ID),
#'   `campo` (`nombre`, `pregunta` or `nivel_1` to `nivel_5`), `texto`,
#'   `estado` and `huella`.
#' * `glosario`: `id`, `termino`, `variantes`, `definicion`, `estado` and
#'   `huella`.
#'
#' `estado` is `pendiente`, `borrador`, `revisada` or `desactualizada`.
#' `huella` is a short fingerprint of the source text the translation was made
#' from; when the source text changes, the catalog marks the translation as
#' `desactualizada`.
#'
#' @section `registro_ids.yaml`:
#' A list with `id`, `tipo` (`pregunta nacional`, `pregunta subnacional`,
#' `pregunta local` or `término de glosario`), `estado` (`vigente` or
#' `retirado`), `version_alta` (version that issued the ID) and `version_baja`
#' (version that retired it, when retired). Every existing question and term
#' must be `vigente` here (rule R03), and every `vigente` ID must exist (rule
#' R04). Retired IDs stay in the registry so they are never reused.
#'
#' @section `notas_version.yaml`:
#' A list with `objeto` (code or ID, or `(todos)`), `campo`, `antes`,
#' `despues` and `motivo`. For each new version, replace its content with the
#' changes against the previous version.
#'
#' @section `mapeos/`:
#' CSV files that link IDs of this version to an older or external format,
#' one file per format. [leer_definiciones()] does not read them; only imports
#' of data in that format use them. `mapeos/v3_v4.csv` links each V4 question
#' to its V3 position, with columns `id_v4`, `nivel`, `hoja_v3`, `fila_v3`,
#' `componente` and `no_v3`. Links between V4 versions do not go here: they go
#' through `reemplaza_a` and the ID registry. [procesar_catalogo()] assigns the
#' next ID to a catalog row whose ID is empty, retires questions that the new
#' version drops, and writes that map as a CSV for comparison.
#'
#' @section Validation rules:
#' [validar_definiciones()] reports each finding with a rule code. The first
#' letter names the table: `V` version, `C` components, `S` subcomponents, `P`
#' questions, `R` ID registry, `G` glossary, `T` translations.
#'
#' | Rule | Severity | Finding |
#' |---|---|---|
#' | V01 | error | The version has no ID. |
#' | C01, C02, C03 | error | Repeated component code; code not in `C00` format; component without name. |
#' | S01, S02, S03 | error | Repeated subcomponent code; invalid level; component does not exist. |
#' | S04 | warning | Subcomponent without name. |
#' | P01, P02, P03, P04 | error | Question without ID; repeated ID; ID not in its level's format; invalid level. |
#' | P05, P06 | error | Missing or unknown component; unknown subcomponent, or one from another level or component. |
#' | P07 | error | Order missing, not positive, or repeated within the level. |
#' | P08, P09 | error | Missing question text or descriptor; unclosed bold markers. |
#' | P10 | error | `reemplaza_a` names an ID that is not in the registry. |
#' | R01, R02 | error | Repeated ID in the registry; invalid state. |
#' | R03, R04 | error | Existing question or term not active in the registry; active ID that does not exist. |
#' | G01, G02, G04 | error | Repeated term ID; term without text; term or variant repeated in the glossary. |
#' | G03 | warning | Term without definition. |
#' | T01 | error | Invalid translation state. |
#' | T02, T03 | warning | Translation of a text or term that no longer exists. |
#'
#' @seealso [leer_definiciones()], [escribir_definiciones()],
#'   [validar_definiciones()], [esquema_diccionario].
#' @name formato_definiciones
NULL
