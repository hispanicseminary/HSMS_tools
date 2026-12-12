# HSMS Dictionary Auditor (`auditor_diccionario.R`)

*Read this in [English](#english) | Leer en [Español](#español)*

---

<a name="english"></a>
## English

**HSMS Dictionary Auditor** (v2.6.0) is a Shiny web application designed to audit and validate the morphological dictionary used in the *Analizador Corpus OSTA* (*Old Spanish Textual Archive*).

### 1. Authors and Contributors

* **Author:** Francisco Gago Jover (College of the Holy Cross / Hispanic Seminary of Medieval Studies).
* **Project:** [Old Spanish Textual Archive (OSTA)](https://oldspanishtextualarchive.org/)
* **How to cite:** Gago Jover, Francisco. *HSMS Dictionary Auditor*. Hispanic Seminary of Medieval Studies. Version 2.6.0. 2026.

---

### 2. Internal Functioning and How to Run

#### How It Works Internally

The application takes a plain-text dictionary file encoded in **UTF-8** (`.txt` or `.tsv`, up to 50 MB) where each valid entry consists of an inflected form in the first column followed by one or more `lemma` + `PoS tag` pairs (an odd number of columns $\ge 3$). 

Upon uploading a file, the application runs **19 validation rules** organized into **four independent auditing modules**:

1. **Module 1 – Formal Validation & Characters (`_formato.txt`):**
   * Verifies that the file is valid UTF-8.
   * Detects leading or trailing whitespace, multiple consecutive spaces, invisible Unicode characters (e.g., `U+200B`, `U+00A0`, `U+FEFF`), empty lines, and disallowed characters.
   * Verifies that every line has an odd number of columns ($\ge 3$: `form` + `lemma`/`PoS` pairs).

2. **Module 2 – EAGLES PoS Tags (`_etiquetas_pos.tsv`):**
   * Validates simple PoS tags against the official EAGLES tagset list.
   * For compound/agglutinated entries (separated by `+`), checks that the number of `+`-separated components matches between lemma and PoS tag, and validates 2- or 3-character EAGLES prefixes (including `/` alternatives).

3. **Module 3 – Lexical & Morphological Analysis (`_analisis_lexico_u<threshold>.tsv`):**
   * **Adjectives (`AQ0...`):** Checks gender and number suffix agreement (`-a`, `-as`, `-o/-or/-án/-ín/-ón/-ún/-és`, `-os/-ores/...`) and flags adjectival tags paired with infinitive verbal lemmas (`-ar`, `-er`, `-ir`).
   * **Common Nouns (`NC...`):** Audits masculine/feminine and singular/plural endings against the valid medieval/modern suffix patterns (`sufijos.txt`).
   * **Verbs (`VM...`, `VA...`, `VS...`):** Vectorized validation of verbal endings across 1st (`-ar`), 2nd (`-er`), and 3rd (`-ir`) conjugations (`verbosEAGLES.txt`), accounting for medieval graphical variations (e.g., `i/j/y`, presence/absence of written accents, `-aba/-aua/-ava` in the imperfect indicative, `-ad/-at`, `-ed/-et`, `-id/-it` in plural imperatives, and `-s-/-ss-` in the imperfect subjunctive), as well as participle mismatches (`-izado/-a` assigned to `-icar` lemmas).
   * **Form–Lemma Root Distance:** Normalizes medieval orthographic variants (e.g., `ff -> f`, `ss -> s`, `nn -> n`, `ph -> f`, `u/v -> b`, `j/y/x -> i`, `z/ç/c -> s`, diphthongizations `ue -> o`, `ie -> e`, Tironian notes, etc.) and calculates the Levenshtein distance (`stringdist`) between the first 5 characters of the form and lemma (excluding known irregular verbs and numerals). An interactive slider allows adjusting the sensitivity threshold (from `1` = very strict to `4` = extreme discrepancies only; `2` = recommended).

4. **Module 4 – Agglutinated Forms (`_aglutinados_sin_definir.tsv`):**
   * Inspects all entries containing `+` to verify that every individual component exists as an independent entry in Column 1 of the dictionary, and that its PoS tag (including `/` alternatives) matches the PoS categories defined for that standalone entry.

The interface displays an interactive summary, a 20,000-character preview for each module, a summary report table with match counts per rule, a reference table of all 19 rules, and four download buttons that export the audit files in UTF-8 with `CRLF` line endings.

#### How to Run the Application in RStudio

1. Ensure that **[R](https://cran.r-project.org/)** and **[RStudio](https://posit.co/download/rstudio-desktop/)** are installed on the system.
2. Double-click the `auditor_diccionario.R` file to open it directly in **RStudio**.
3. Click the **`Run App`** button located in the top-right corner of the RStudio script editor.
4. The application is designed so that if any required R package (`shiny`, `bslib`, `htmltools`, `stringi`, `stringdist`, `dplyr`, `readr`) is missing, it will be installed automatically before launching.

---

### 3. License

This application is licensed under a **Creative Commons Attribution-NonCommercial-ShareAlike 4.0 International License (CC BY-NC-SA 4.0)**.

---
---

<a name="español"></a>
## Español

**HSMS Dictionary Auditor** (v2.6.0) es una aplicación web desarrollada con Shiny para auditar y validar el diccionario morfológico utilizado en el *Analizador Corpus OSTA* (*Old Spanish Textual Archive*).

### 1. Personas que han participado en el desarrollo

* **Autor:** Francisco Gago Jover (College of the Holy Cross / Hispanic Seminary of Medieval Studies).
* **Proyecto:** [Old Spanish Textual Archive (OSTA)](https://oldspanishtextualarchive.org/)
* **Cómo citar:** Gago Jover, Francisco. *HSMS Dictionary Auditor*. Hispanic Seminary of Medieval Studies. Version 2.6.0. 2026.

---

### 2. Funcionamiento interno y ejecución desde RStudio

#### Funcionamiento interno de la aplicación

La aplicación recibe como entrada un fichero de diccionario en texto plano codificado en **UTF-8** (`.txt` o `.tsv`, de hasta 50 MB), en el cual cada línea válida contiene una forma flexionada en la primera columna seguida de uno o varios pares `lema` + `etiqueta PoS` (número impar de columnas $\ge 3$).

Al cargar el fichero, la aplicación ejecuta **19 reglas de auditoría** estructuradas en **cuatro módulos independientes**:

1. **Módulo 1 – Validación formal y de caracteres (`_formato.txt`):**
   * Verifica que la codificación del archivo sea UTF-8 válido.
   * Detecta espacios en blanco al inicio o al final de línea, dos o más espacios consecutivos, espacios invisibles Unicode (`U+200B`, `U+00A0`, `U+FEFF`, etc.), líneas vacías y caracteres no permitidos.
   * Comprueba que todas las líneas presenten un número impar de columnas ($\ge 3$: `forma` + pares `lema`/`PoS`).

2. **Módulo 2 – Etiquetas PoS EAGLES (`_etiquetas_pos.tsv`):**
   * Valida las etiquetas PoS simples contrastándolas con el listado oficial de etiquetas EAGLES.
   * En las formas compuestas o aglutinadas (separadas mediante `+`), verifica que coincida el número de componentes entre el lema y la etiqueta PoS, y que los prefijos de 2 o 3 caracteres (incluidas las alternativas separadas por `/`) sean válidos.

3. **Módulo 3 – Análisis léxico y morfológico (`_analisis_lexico_u<umbral>.tsv`):**
   * **Adjetivos (`AQ0...`):** Comprueba la concordancia de terminaciones de género y número (`-a`, `-as`, `-o/-or/-án/-ín/-ón/-ún/-és`, `-os/-ores/...`) y detecta etiquetas adjetivales asignadas por error a lemas verbales en infinitivo (`-ar`, `-er`, `-ir`).
   * **Sustantivos comunes (`NC...`):** Audita las terminaciones masculinas/femeninas y singulares/plurales conforme a los patrones de sufijación válidos (`sufijos.txt`).
   * **Verbos (`VM...`, `VA...`, `VS...`):** Realiza una validación vectorizada de las desinencias verbales para la 1.ª (`-ar`), 2.ª (`-er`) y 3.ª (`-ir`) conjugación (`verbosEAGLES.txt`), contemplando variantes gráficas medievales (alternancia `i/j/y`, presencia o ausencia de tilde, imperfectos de indicativo en `-aba/-aua/-ava`, imperativos plurales en `-ad/-at`, `-ed/-et`, `-id/-it`, e imperfectos de subjuntivo con `-s-` o `-ss-`), así como participios en `-izado/-a` asignados a lemas en `-icar`.
   * **Distancia en la raíz forma–lema:** Normaliza la grafía medieval (p. ej., `ff -> f`, `ss -> s`, `nn -> n`, `ph -> f`, `u/v -> b`, `j/y/x -> i`, `z/ç/c -> s`, diptongaciones `ue -> o`, `ie -> e`, signos tironianos, etc.) y calcula la distancia de Levenshtein (`stringdist`) entre los primeros 5 caracteres de la forma y del lema (excluyendo verbos irregulares conocidos y numerales). Un control deslizante permite ajustar en tiempo real el umbral de sensibilidad (`1` = muy estricto; `2` = recomendado; `3-4` = solo discrepancias extremas).

4. **Módulo 4 – Formas aglutinadas (`_aglutinados_sin_definir.tsv`):**
   * Revisa todas las entradas con `+` para confirmar que cada uno de sus componentes exista como entrada independiente en la columna 1 del diccionario y que su categoría PoS (incluidas las alternativas tras `/`) se corresponda con las etiquetas definidas en dicha entrada independiente.

La interfaz proporciona un resumen del procesamiento, una previsualización en pantalla de los cuatro módulos (limitada a 20.000 caracteres), una tabla de informe con el recuento de coincidencias por regla, la tabla de referencia con las 19 reglas y cuatro botones de descarga que exportan los ficheros resultantes en formato UTF-8 con saltos de línea `CRLF`.

#### Cómo ejecutar la aplicación desde RStudio

1. Es necesario tener instalados **[R](https://cran.r-project.org/)** y **[RStudio](https://posit.co/download/rstudio-desktop/)** en el equipo.
2. Basta con hacer clic (o doble clic) sobre el fichero `auditor_diccionario.R` para que se abra directamente en **RStudio**.
3. A continuación, debe hacerse clic en el botón **`Run App`**, situado en la esquina superior derecha del editor de código de RStudio.
4. La aplicación está diseñada para que, en caso de que falte algún paquete necesario (`shiny`, `bslib`, `htmltools`, `stringi`, `stringdist`, `dplyr`, `readr`), este se instale automáticamente antes de iniciarse.

---

### 3. Licencia

Esta aplicación se distribuye bajo una licencia **Creative Commons Attribution-NonCommercial-ShareAlike 4.0 International License (CC BY-NC-SA 4.0)**.