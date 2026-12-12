# HSMS Proofer (`proofer_app.R`)

*Read this in [English](#english) | Leer en [Español](#español)*

---

<a name="english"></a>
## English

**HSMS Proofer** (v0.1.0) is a modular Shiny web application designed to validate paleographic transcriptions prepared according to the conventions of the **Hispanic Seminary of Medieval Studies (HSMS)**. Following the guiding principle *"Proofer points; the editor decides"*, the application automatically detects technical, structural, paleographic, and editorial anomalies without modifying the original text.

### 1. Authors and Contributors

* **Authors:**
  * José Manuel Fradejas Rueda (Universidad de Valladolid)
  * Francisco Gago Jover (College of the Holy Cross)
* **Project:** [Old Spanish Textual Archive (OSTA)](https://oldspanishtextualarchive.org/) — Hispanic Seminary of Medieval Studies (HSMS).
* **Historical Background & Reference:** The name *Proofer* recalls the procedures for the generation, proofing, and correction of machine-readable transcriptions described by John J. Nitti (1978), *"Computers and the Old Spanish Dictionary"*, *Computers and the Humanities* 12: 43–52, and follows the [*HSMS Manual of Manuscript Transcription*](http://www.hispanicseminary.org/docs/HSMS-manual.pdf).

---

### 2. Internal Functioning and How to Run

#### Modular Architecture & Internal Functioning

Unlike single-file scripts, **HSMS Proofer** is structured into **six R files** that must reside in the same directory:

1. **`proofer_app.R` (Main Shiny Application & User Interface):**
   * Loads all auxiliary scripts via `source(..., encoding = "UTF-8")` and provides the graphical interface.
   * Accepts a plain-text transcription file (`.txt`), invokes `validate_file()`, and presents the results in an interactive, filterable `DT` data table alongside a diagnostic viewer.
   * Recreates the classic HSMS Proofer diagnostic style: clicking any row in the issues table displays the exact line and column number, the error code, the full line of text, a visual caret marker (`^`) pointing directly to the offending character/column, and a human-readable explanation.
   * Allows exporting the full validation report in both **TSV** (`_proofer_report.tsv`) and formatted diagnostic **TXT** (`_proofer_report.txt`).

2. **`validator_main.R` (Main Validation Assembler):**
   * Exposes the main `validate_file()` pipeline, which sequentially executes the core, balance, structural, and editorial validation modules.
   * Standardizes all issue tables (`standardize_issues()`) into a unified 5-column schema (`line`, `col`, `type`, `text`, `explanation`), sorts findings by line number, and provides helper functions (`make_caret_marker()`, `format_single_issue()`, `format_diagnostic_report()`) for report generation.

3. **`validator_core.R` (Core Technical & Global Balance Validator):**
   * **`check_file_technical()`:** Verifies that the filename follows the strict `TEXT.SIGLA.txt` convention (where `SIGLA` is uppercase alphanumeric), validates UTF-8 encoding, and flags any decomposed Unicode combining diacritical marks (`\p{M}`), requiring precomposed Unicode characters or standard HSMS notation instead.
   * **`check_balanced_pairs()`:** Tokenizes the file (`tokenize_balanced_chars()`) so that double delimiters (`<< >>` for superscripts and `(( ))`) are treated as single functional units before single delimiters (`< >` for abbreviations, `( )` for deletions, `[ ]` for insertions, and `{ }` for mnemonic tags). Uses a stack algorithm across the entire file to detect unmatched closings, mismatched closings, and unclosed openings.

4. **`validator_structure.R` (HSMS Structural & Mnemonic Validator):**
   * Defines the official catalog of **33 legal HSMS structural mnemonics** (`hsms_structural_tag_catalog()`: `BLNK`, `CB`, `CW`, `DIAG`, `HD`, `IN`, `ILL`, `MIN`, `RUB`, `SYMB`, `SG`, `AD`, `GL`, 19 language tags `ARB`..`JPN`, and `RMK`) and **32 functional characters** (`hsms_functional_character_catalog()`).
   * **`check_structure()`** validates:
     * **Angle Delimiters (`<...>` and `<<...>>`):** Ensures they open and close on the same physical line, are neither empty nor nested, and contain no internal spaces.
     * **Insertions `[...]`, Deletions `(...)`, Reconstructions `[*...]`, and Illegibility (`??`, `???`):** Validates proper formatting, scribal carets (`[^...]`, `(^...)`), non-original hand crosshatches (`[^2#texto]`), and ensures brackets/parentheses never enclose or cross structural mnemonics or textual containers.
     * **Mnemonics & Specific Tag Rules:** Detects unknown tags, lowercase mnemonics, missing or unexpected tag numbers (`{CBn.`, `{INn.}`), wrong delimiters (`.` vs. `:` for `{RMK:`), empty language/addition/symbol tags, consecutive `{BLNK.}` tags, `{DIAG. |seg1|seg2|}` pipe-segmented diagrams, backslash usage (restricted to `{HD.`), and `{RMK:` placement and initial identification block rules.
     * **Folio & Column Sequence:** Checks the presence of `[fol. Nr/Nv]` tags, verifies strict `r -> v` alternation and sequential folio numbering without gaps, validates that `{CBn.` column openings appear alone on their line, and confirms that every column closes with `}` before the next folio begins.

5. **`validator_editorial.R` (Editorial & Typographical Validator):**
   * **`check_editorial()`** runs 16 independent rules: verifies that ellipses (`...`) only appear inside brackets (`[...]`), flags unexpanded HTR provisional markers (grave accent `` ` `` for superscripts and `＜...＞` or `⊂...⊃` for abbreviations), checks spacing around paragraph/calderón signs (`%`, `%2`, `%3`, `¶`, `¶2`, `¶3`, and their bracketed forms), flags double calderones (`%%` / `¶¶`) for editorial review, detects double spaces, leading/trailing ASCII spaces, invisible characters (`NBSP U+00A0`, `TAB U+0009`, `ZWSP U+200B`), missing spaces between `}{`, hyphens before closing braces (`-}`), multiple consecutive blank lines, lines exceeding 150 characters, invalid illegibility sequences (`????`+), mnemonic continuation markers (` +}`) and their target continuation tags, vector equals signs (`=` in `{MIN` and `{DIAG`), and required `[^` insertion format inside `{AD.` and `{GL.`.

6. **`technical_fixers.R` (Auxiliary Technical Cleanup Functions):**
   * Provides standalone R functions (`make_backup()`, `remove_bom()`, `fix_line_endings()`, `convert_to_utf8()`, and `technical_cleanup()`) for optional manual technical preparation (creating a `.bak` backup before removing UTF-8 BOM, converting `CRLF`/`CR` to `LF`, or recoding from `latin1` to `UTF-8` without altering textual content).

#### How to Run the Application in RStudio

1. Ensure that **[R](https://cran.r-project.org/)** and **[RStudio](https://posit.co/download/rstudio-desktop/)** are installed on the system.
2. Verify that all six files (`proofer_app.R`, `validator_main.R`, `validator_core.R`, `validator_structure.R`, `validator_editorial.R`, and `technical_fixers.R`) are located in the **same folder**.
3. Double-click the executable file **`proofer_app.R`** to open it directly in **RStudio**.
4. Click the **`Run App`** button located in the top-right corner of the RStudio script editor.
5. The application is designed so that if any required R package (`shiny`, `DT`, `bslib`) is missing, it will be installed automatically before launching.

---

### 3. License

This application is distributed under the **MIT License**.

---
---

<a name="español"></a>
## Español

**HSMS Proofer** (v0.1.0) es una aplicación web modular desarrollada con Shiny para validar transcripciones paleográficas preparadas conforme a las normas del **Hispanic Seminary of Medieval Studies (HSMS)**. Bajo el principio rector *«Proofer señala; el editor decide»*, la herramienta detecta automáticamente anomalías técnicas, estructurales, paleográficas y editoriales sin modificar en ningún momento el texto original.

### 1. Personas que han participado en el desarrollo

* **Autores:**
  * José Manuel Fradejas Rueda (Universidad de Valladolid)
  * Francisco Gago Jover (College of the Holy Cross)
* **Proyecto:** [Old Spanish Textual Archive (OSTA)](https://oldspanishtextualarchive.org/) — Hispanic Seminary of Medieval Studies (HSMS).
* **Contexto histórico y referencia:** El nombre *Proofer* evoca los procedimientos de generación, corrección y validación de transcripciones legibles por máquina descritos por John J. Nitti (1978), *«Computers and the Old Spanish Dictionary»*, *Computers and the Humanities* 12: 43–52, y aplica las directrices del [*HSMS Manual of Manuscript Transcription*](http://www.hispanicseminary.org/docs/HSMS-manual.pdf).

---

### 2. Funcionamiento interno y ejecución desde RStudio

#### Arquitectura modular y funcionamiento interno

A diferencia de las herramientas contenidas en un único script, **HSMS Proofer** está compuesto por **seis ficheros R** que deben encontrarse en la misma carpeta:

1. **`proofer_app.R` (Aplicación ejecutable Shiny e interfaz de usuario):**
   * Carga los cinco módulos auxiliares mediante `source(..., encoding = "UTF-8")` y despliega la interfaz gráfica.
   * Recibe un fichero de transcripción en texto plano (`.txt`), ejecuta la función `validate_file()` y presenta los resultados en una tabla interactiva (`DT`) con filtros por columna y buscador global.
   * Recrea el formato diagnóstico clásico de Proofer: al seleccionar cualquier incidencia en la tabla, el panel inferior muestra la línea y columna exactas, el código de error, la línea completa del texto, un marcador visual (`^`) situado exactamente bajo el carácter afectado y la explicación detallada de la regla incumplida.
   * Permite exportar el informe completo de validación tanto en formato tabular **TSV** (`_proofer_report.tsv`) como en texto diagnóstico **TXT** (`_proofer_report.txt`).

2. **`validator_main.R` (Ensamblador principal del validador):**
   * Define la función pública `validate_file()`, encargada de ejecutar en orden los módulos de validación técnica, balanceo global, estructura y reglas editoriales.
   * Homogeneiza todas las tablas de incidencias (`standardize_issues()`) bajo una estructura común de 5 columnas (`line`, `col`, `type`, `text`, `explanation`), ordena los resultados por número de línea y proporciona las funciones de formateo del informe diagnóstico (`make_caret_marker()`, `format_single_issue()`, `format_diagnostic_report()`).

3. **`validator_core.R` (Núcleo técnico y balanceo global de delimitadores):**
   * **`check_file_technical()`:** Comprueba que el nombre del archivo cumpla el patrón obligatorio `TEXT.SIGLA.txt` (con `SIGLA` alfanumérica en mayúsculas), verifica la validez de la codificación UTF-8 y detecta la presencia de diacríticos Unicode combinantes (`\p{M}`), exigiendo el uso de caracteres precompuestos o la representación HSMS correspondiente.
   * **`check_balanced_pairs()`:** Tokeniza cada línea (`tokenize_balanced_chars()`) para tratar los signos dobles (`<< >>` de letras voladas y `(( ))`) como unidades funcionales antes de analizar los delimitadores simples (`< >` de abreviaturas, `( )` de supresiones, `[ ]` de inserciones y `{ }` de etiquetas mnemónicas). Mediante una pila (*stack*) global a lo largo de todo el documento, detecta cierres sin apertura previa, cierres que no coinciden con la última apertura activa y aperturas que quedan sin cerrar al final del fichero.

4. **`validator_structure.R` (Validador estructural y de etiquetas mnemónicas HSMS):**
   * Contiene el catálogo documentado de las **33 etiquetas estructurales legales del HSMS** (`hsms_structural_tag_catalog()`: `BLNK`, `CB`, `CW`, `DIAG`, `HD`, `IN`, `ILL`, `MIN`, `RUB`, `SYMB`, `SG`, `AD`, `GL`, 19 etiquetas de lengua `ARB`..`JPN` y `RMK`) y de los **32 caracteres funcionales** (`hsms_functional_character_catalog()`).
   * **`check_structure()`** verifica:
     * **Delimitadores angulares (`<...>` y `<<...>>`):** Comprueba que se abran y cierren dentro de la misma línea física, que no estén vacíos ni anidados y que no contengan espacios internos.
     * **Inserciones `[...]`, borrados `(...)`, reconstrucciones `[*...]` y marcas de ilegibilidad (`??`, `???`):** Valida su sintaxis, el uso del signo `^` para intervenciones del copista (`[^...]`, `(^...)`), el uso de `#` tras número arábigo para manos no originales (`[^2#texto]`) y garantiza que los corchetes y paréntesis no encierren ni crucen etiquetas mnemónicas o contenedores textuales.
     * **Etiquetas mnemónicas y reglas específicas:** Detecta etiquetas desconocidas o escritas en minúsculas, presencia indebida o ausencia de numeración obligatoria (`{CBn.`, `{INn.}`), delimitadores erróneos (`.` frente a `:` en `{RMK:`), etiquetas vacías de lengua, adición o símbolo (`{SYMB.}`), etiquetas `{BLNK.}` consecutivas, segmentos internos con barra vertical en diagramas (`{DIAG. |seg1|seg2|}`), uso de barra inversa `\` fuera de `{HD.` y formato y posición de los comentarios `{RMK:` (incluido el bloque inicial de identificación).
     * **Secuencia de folios y columnas:** Comprueba la existencia de indicadores `[fol. Nr/Nv]`, valida la alternancia estricta recto $\rightarrow$ verso (`r -> v`) y la numeración correlativa sin saltos, verifica que las aperturas de columna `{CBn.` aparezcan solas en su línea y confirma que toda columna se cierre con `}` antes del inicio del siguiente folio.

5. **`validator_editorial.R` (Validador editorial y tipográfico):**
   * **`check_editorial()`** ejecuta 16 reglas independientes: comprueba que los puntos suspensivos (`...`) aparezcan únicamente dentro de corchetes (`[...]`), detecta restos de marcas provisionales del flujo HTR (acento grave `` ` `` para letras voladas y `＜...＞` o `⊂...⊃` para abreviaturas), valida los espacios antes y después de calderones (`%`, `%2`, `%3`, `¶`, `¶2`, `¶3` y sus variantes entre corchetes), avisa de la presencia de calderones dobles (`%%` / `¶¶`), detecta espacios dobles, espacios al inicio o final de línea, espacios invisibles (`NBSP U+00A0`, `TAB U+0009`, `ZWSP U+200B`), ausencia de espacio entre llaves contiguas `}{`, guiones inmediatamente anteriores a cierre de llave (`-}`), más de una línea en blanco consecutiva, líneas que superan el máximo recomendado de 150 caracteres, secuencias inválidas de signos de interrogación (`????`+), formato y etiqueta de destino en continuaciones con `+` (` +}`), uso del signo `=` como vector (permitido solo en `{MIN` y `{DIAG`) y formato obligatorio de texto insertado (`[^`) tras `{AD.` y `{GL.`.

6. **`technical_fixers.R` (Herramientas técnicas auxiliares de limpieza):**
   * Proporciona funciones independientes de consola (`make_backup()`, `remove_bom()`, `fix_line_endings()`, `convert_to_utf8()` y `technical_cleanup()`) para realizar limpiezas técnicas opcionales previas (creando siempre una copia de seguridad `.bak` antes de eliminar marcas BOM UTF-8, convertir saltos `CRLF`/`CR` a `LF` o recodificar ficheros a UTF-8 sin alterar el contenido textual).

#### Cómo ejecutar la aplicación desde RStudio

1. Es necesario tener instalados **[R](https://cran.r-project.org/)** y **[RStudio](https://posit.co/download/rstudio-desktop/)** en el equipo.
2. Debe comprobarse que los seis ficheros (`proofer_app.R`, `validator_main.R`, `validator_core.R`, `validator_structure.R`, `validator_editorial.R` y `technical_fixers.R`) se encuentren guardados dentro de la **misma carpeta**.
3. Basta con hacer clic (o doble clic) sobre el fichero ejecutable **`proofer_app.R`** para que se abra directamente en **RStudio**.
4. A continuación, debe hacerse clic en el botón **`Run App`**, situado en la esquina superior derecha del editor de código de RStudio.
5. La aplicación está diseñada para que, en caso de que falte algún paquete necesario (`shiny`, `DT`, `bslib`), este se instale automáticamente antes de iniciarse.

---

### 3. Licencia

Esta aplicación se distribuye bajo la **Licencia MIT (MIT License)**.