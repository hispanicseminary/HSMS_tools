# HSMS Text Processor / HTR to HSMS (`HTR_to_HSMS.R`)

*Read this in [English](#english) | Leer en [Español](#español)*

---

<a name="english"></a>
## English

**HSMS Text Processor (HTR to HSMS)** (v0.1.0) is a Shiny web application designed to convert and normalize plain-text files produced by Handwritten Text Recognition (HTR) systems into the paleographic transcription conventions of the **Hispanic Seminary of Medieval Studies (HSMS)** by sequentially applying regular expressions and replacement rules.

### 1. Authors and Contributors

* **Author:** Francisco Gago Jover (College of the Holy Cross / Hispanic Seminary of Medieval Studies).
* **Project:** [Old Spanish Textual Archive (OSTA)](https://oldspanishtextualarchive.org/)

---

### 2. Internal Functioning and How to Run

#### How It Works Internally

The application accepts a plain-text file encoded in **UTF-8** (`.txt`) and processes it through an automated four-stage pipeline:

1. **UTF-8 Validation and Line-Ending Normalization:**
   * The binary file reader (`leer_archivo_utf8`) checks that the uploaded file is not empty, strips any UTF-8 Byte Order Mark (`BOM`, `\ufeff`), and validates strict UTF-8 encoding via `iconv`.
   * All line endings (whether Unix `LF`, classic Mac `CR`, or Windows `CRLF`) are unified into `CRLF` (`\r\n`) prior to rule execution (`normalizar_saltos_linea`).

2. **Sequential Execution of 83 Replacement Rules:**
   * The core engine (`procesar_texto`) iterates in strict order through **83 Perl-compatible regular expression rules** (`77` transcription conversion rules + `6` whitespace and line-break cleanup rules). The sequence is ordered from most specific to most general so that broad rules do not preempt specific paleographic expansions:
     * **Structural and Folio Tags:** Removes section divider lines (`--- ... ---`), isolates column breaks (`{CB...`), headers (`{HD...`), and folio markers (`[fol. ...]`) onto independent lines.
     * **Editorial & Paragraph Symbols:** Converts brackets and editorial symbols (`⊂`/`⊃` and full-width `＜`/`＞` to `<`/`>`, `((`/`))` to `≺`/`≻`, `%` to `¶`, `¶2`/`¶3` to `%2`/`%3`, and line-final `¬` to `-`).
     * **Superscript Letters & Paleographic Abbreviations:** Marks superscript letters (`([a-z])'` $\rightarrow$ `<<\1>>`, `ᷤ` $\rightarrow$ `<<s>>`, `ͦ` $\rightarrow$ `<<o>>`) and expands medieval abbreviations into HSMS angle-bracket notation (e.g., `cͥ` $\rightarrow$ `c<r><<i>>`, `qͥs` $\rightarrow$ `q<u><<i>>s`, `oẽ`/`õe`/`om̃e` $\rightarrow$ `o<mn>e`/`om<n>e`, `tiẽp` $\rightarrow$ `tie<n>p`, `q̃` $\rightarrow$ `q<ue>`, `m̃t` $\rightarrow$ `m<en>t`, `ꝰ` $\rightarrow$ `<os>`, Tironian `⁊` $\rightarrow$ `&`, `at̾` $\rightarrow$ `at<ur>`, `Qnͣ`/`qnͣd`/`qͣ`/`tͣ`, `ꝑa` $\rightarrow$ `p<ar>a`, `ꝑd` $\rightarrow$ `p<er>d`, `ꝑ` $\rightarrow$ `p<or>`, `ꝯ` $\rightarrow$ `c<on>`/`<os>`, `ꝓ` $\rightarrow$ `p<ro>`, `głi` $\rightarrow$ `gl<es>i`, `cłi` $\rightarrow$ `cl<er>i`, `cłp` $\rightarrow$ `c<u>lp`, `ẜ` $\rightarrow$ `s<er>`, `pła` $\rightarrow$ `pl<anet>a`, nasal tildes `ẽ`/`õ`/`ã`/`ĩ`/`ũ` $\rightarrow$ `<n>`, etc.).
     * **Unicode Diacritic Normalization:** Converts ASCII or decomposed combining sequences (`c'`, `n~`, combining tilde `\u0303`, combining cedilla, and vowels with combining grave `\u0300`, acute `\u0301`, or circumflex `\u0302` accents) into precomposed UTF-8 characters (`ç`, `Ç`, `ñ`, `Ñ`, `à..ù`, `á..ú`, `â..û`).
     * **Whitespace & Line-Break Normalization (Rules 78–83):** Replaces tab characters (`U+0009`) and zero-width spaces (`U+200B`) with standard spaces, collapses multiple consecutive spaces into a single space, removes trailing and leading spaces around line breaks, and collapses multiple consecutive blank lines.

3. **Match Counting, Preview, and Reporting:**
   * Before each rule's replacement (`gsub`), `gregexpr` counts the exact number of matches in the current state of the text.
   * The UI presents an alert box summarizing the total rules executed, how many rules matched, and the total number of replacements made, alongside three tabs:
     * **Resultado / Result:** A live preview of the converted text (up to 20,000 characters).
     * **Informe / Report:** A table detailing the number of matches recorded for each of the 83 rules.
     * **Reglas / Rules:** A complete reference table showing every rule's number, pattern, replacement string, and description.

4. **UTF-8 (`CRLF`) Export:**
   * The download button exports the processed text as `<original_name>_procesado.txt` in UTF-8 encoding with `CRLF` (`\r\n`) line endings.

#### How to Run the Application in RStudio

1. Ensure that **[R](https://cran.r-project.org/)** and **[RStudio](https://posit.co/download/rstudio-desktop/)** are installed on the system.
2. Double-click the `HTR_to_HSMS.R` file to open it directly in **RStudio**.
3. Click the **`Run App`** button located in the top-right corner of the RStudio script editor.
4. The application is designed so that if any required R package (`shiny`, `bslib`, `htmltools`) is missing, it will be installed automatically before launching.

---

### 3. License

This application is licensed under under a **Creative Commons Attribution-NonCommercial-ShareAlike 4.0 International License (CC BY-NC-SA 4.0)**.

---
---

<a name="español"></a>
## Español

**HSMS Text Processor (HTR to HSMS)** (v0.1.0) es una aplicación web desarrollada con Shiny para convertir y normalizar ficheros de texto plano procedentes de sistemas de reconocimiento de texto manuscrito (HTR, *Handwritten Text Recognition*) al sistema de transcripción paleográfica del **Hispanic Seminary of Medieval Studies (HSMS)**, mediante la aplicación secuencial de expresiones regulares y reglas de sustitución.

### 1. Personas que han participado en el desarrollo

* **Autor:** Francisco Gago Jover (College of the Holy Cross / Hispanic Seminary of Medieval Studies).
* **Proyecto:** [Old Spanish Textual Archive (OSTA)](https://oldspanishtextualarchive.org/)

---

### 2. Funcionamiento interno y ejecución desde RStudio

#### Funcionamiento interno de la aplicación

La aplicación recibe como entrada un fichero de texto plano codificado en **UTF-8** (`.txt`) y lo procesa a través de un flujo automatizado en cuatro fases:

1. **Validación UTF-8 y normalización de saltos de línea:**
   * La función de lectura binaria (`leer_archivo_utf8`) comprueba que el fichero no esté vacío, elimina la marca de orden de bytes (`BOM`, `\ufeff`) en caso de estar presente y verifica que el contenido sea UTF-8 válido mediante `iconv`.
   * Todos los saltos de línea (ya provengan de sistemas Windows `CRLF`, Linux `LF` o macOS `CR`) se unifican al formato `CRLF` (`\r\n`) antes de iniciar las sustituciones (`normalizar_saltos_linea`).

2. **Aplicación secuencial de 83 reglas de sustitución:**
   * El motor de procesamiento (`procesar_texto`) recorre de manera secuencial **83 reglas basadas en expresiones regulares compatibles con Perl** (`77` reglas de conversión paleográfica y `6` reglas de limpieza de espacios y saltos de línea). El orden está diseñado de lo más específico a lo más general para evitar que una regla general impida la aplicación posterior de una expansión específica:
     * **Etiquetas estructurales y de foliación:** Elimina líneas separadoras de sección (`--- ... ---`), añade saltos de línea en las etiquetas de columna (`{CB...`) y cabecera (`{HD...`), y sitúa las referencias de folio (`[fol. ...]`) en líneas independientes.
     * **Símbolos editoriales y de párrafo:** Convierte signos editoriales (`⊂`/`⊃` y signos `＜`/`＞` de ancho completo en `<`/`>`, `((`/`))` en `≺`/`≻`, `%` en `¶`, `¶2`/`¶3` en `%2`/`%3`, y el signo `¬` al final de renglón en `-`).
     * **Letras voladas y desarrollo de abreviaturas medievales:** Marca las letras voladas (`([a-z])'` $\rightarrow$ `<<\1>>`, `ᷤ` $\rightarrow$ `<<s>>`, `ͦ` $\rightarrow$ `<<o>>`) y expande los signos abreviativos al formato entre paréntesis angulares del HSMS (p. ej., `cͥ` $\rightarrow$ `c<r><<i>>`, `qͥs` $\rightarrow$ `q<u><<i>>s`, `oẽ`/`õe`/`om̃e` $\rightarrow$ `o<mn>e`/`om<n>e`, `tiẽp` $\rightarrow$ `tie<n>p`, `q̃` $\rightarrow$ `q<ue>`, `m̃t` $\rightarrow$ `m<en>t`, `ꝰ` $\rightarrow$ `<os>`, signo tironiano `⁊` $\rightarrow$ `&`, `at̾` $\rightarrow$ `at<ur>`, `Qnͣ`/`qnͣd`/`qͣ`/`tͣ`, `ꝑa` $\rightarrow$ `p<ar>a`, `ꝑd` $\rightarrow$ `p<er>d`, `ꝑ` $\rightarrow$ `p<or>`, `ꝯ` $\rightarrow$ `c<on>`/`<os>`, `ꝓ` $\rightarrow$ `p<ro>`, `głi` $\rightarrow$ `gl<es>i`, `cłi` $\rightarrow$ `cl<er>i`, `cłp` $\rightarrow$ `c<u>lp`, `ẜ` $\rightarrow$ `s<er>`, `pła` $\rightarrow$ `pl<anet>a`, vocales con virgulilla nasal `ẽ`/`õ`/`ã`/`ĩ`/`ũ` $\rightarrow$ `<n>`, etc.).
     * **Normalización de diacríticos Unicode:** Convierte secuencias ASCII o caracteres con diacríticos combinados (`c'`, `n~`, virgulilla combinada `\u0303`, cedilla combinada y vocales con acento grave `\u0300`, agudo `\u0301` o circunflejo `\u0302` compuesto) en caracteres UTF-8 precompuestos (`ç`, `Ç`, `ñ`, `Ñ`, `à..ù`, `á..ú`, `â..û`).
     * **Limpieza de espacios y saltos de línea (Reglas 78–83):** Convierte tabulaciones (`U+0009`) y espacios de ancho cero (`U+200B`) en espacios simples, reduce dos o más espacios consecutivos a uno solo, elimina espacios sobrantes antes y después de salto de línea, y reduce múltiples saltos de línea consecutivos a uno.

3. **Recuento de coincidencias, previsualización e informe:**
   * Antes de ejecutar cada reemplazo (`gsub`), la función `contar_coincidencias` registra mediante `gregexpr` el número exacto de apariciones del patrón en el texto.
   * La interfaz presenta un cuadro de resumen con el total de reglas ejecutadas, cuántas han tenido coincidencias y el número total de sustituciones realizadas, junto con tres pestañas de consulta:
     * **Resultado / Result:** Previsualización en pantalla del texto resultante (hasta 20.000 caracteres).
     * **Informe / Report:** Tabla detallada con el número de coincidencias registradas en cada una de las 83 reglas.
     * **Reglas / Rules:** Tabla de referencia completa con el número de regla, patrón, reemplazo y descripción.

4. **Exportación en formato UTF-8 (`CRLF`):**
   * El botón de descarga genera el fichero `<nombre_original>_procesado.txt` codificado en UTF-8 con finales de línea `CRLF` (`\r\n`).

#### Cómo ejecutar la aplicación desde RStudio

1. Es necesario tener instalados **[R](https://cran.r-project.org/)** y **[RStudio](https://posit.co/download/rstudio-desktop/)** en el equipo.
2. Basta con hacer clic (o doble clic) sobre el fichero `HTR_to_HSMS.R` para que se abra directamente en **RStudio**.
3. A continuación, debe hacerse clic en el botón **`Run App`**, situado en la esquina superior derecha del editor de código de RStudio.
4. La aplicación está diseñada para que, en caso de que falte algún paquete necesario (`shiny`, `bslib`, `htmltools`), este se instale automáticamente antes de iniciarse.

---

### 3. Licencia

Esta aplicación se distribuye bajo una licencia **Creative Commons Attribution-NonCommercial-ShareAlike 4.0 International License (CC BY-NC-SA 4.0)**