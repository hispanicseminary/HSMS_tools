# HSMS Digital Tools / Herramientas digitales del HSMS

*Read this in [English](#english) | Leer en [Español](#español)*

---

<a name="english"></a>

This repository hosts a suite of five **Shiny** web applications developed in **R** for the acquisition, post-processing, evaluation, paleographic validation, and lexicographical auditing of medieval and Golden Age Spanish texts within the framework of the **Hispanic Seminary of Medieval Studies (HSMS)** and the **[Old Spanish Textual Archive (OSTA)](https://oldspanishtextualarchive.org/)**.

---

### Overview of Included Applications

| Application | Main Script(s) | Version | Purpose | License |
| :--- | :--- | :---: | :--- | :--- |
| **[1. IIIF Manifest Downloader](#1-iiif-manifest-downloader-en)** | `iiifdownloader.R` | `1.3.0` | Inspects IIIF manifests (v1/v2/v3) and downloads manuscript images at maximum resolution as a ZIP archive or compiled PDF. | CC BY-NC-SA 4.0 |
| **[2. HSMS CER-WER Analyzer](#2-hsms-transcription-comparator-en)** | `cer_wer.R` | `1.0.0` | Compares AI/HTR transcriptions against a Ground Truth reference, highlighting character-level diffs and computing CER and WER. | CC BY-NC-SA 4.0 |
| **[3. HSMS Text Processor (HTR to HSMS)](#3-hsms-text-processor-en)** | `HTR_to_HSMS.R` | `0.1.0` | Converts raw HTR plain-text output into HSMS paleographic transcription conventions via 83 sequential regex rules. | CC BY-NC-SA 4.0 |
| **[4. HSMS Proofer](#4-hsms-proofer-en)** | `proofer_app.R` *(+ 5 modules)* | `0.1.0` | Validates HSMS transcriptions for technical, structural, paleographic, and editorial compliance without altering the text. | MIT License |
| **[5. HSMS Dictionary Auditor](#5-hsms-dictionary-auditor-en)** | `auditor_diccionario.R` | `2.6.0` | Audits lexicographical and EAGLES morphosyntactic (PoS) dictionary files across four specialized validation modules. | CC BY-NC-SA 4.0 |

---

### 1. Authors and Contributors

* **Francisco Gago Jover** (College of the Holy Cross / Hispanic Seminary of Medieval Studies) — Author of `iiifdownloader.R`, `cer_wer.R`, `HTR_to_HSMS.R`, `auditor_diccionario.R`, and co-author of `HSMS Proofer`.
* **José Manuel Fradejas Rueda** (Universidad de Valladolid) — Co-author of `HSMS Proofer` (`proofer_app.R`, `validator_main.R`, `validator_core.R`, `validator_structure.R`, `validator_editorial.R`, and `technical_fixers.R`).
* **Project:** [Old Spanish Textual Archive (OSTA)](https://oldspanishtextualarchive.org/) — Hispanic Seminary of Medieval Studies (HSMS).

---

### 2. Internal Functioning and Editorial Workflow

The five applications cover the complete digital philology workflow—from manuscript facsimile retrieval to final linguistic annotation:

1. **Image Acquisition (`iiifdownloader.R`)** $\rightarrow$ Downloads high-resolution facsimile images from IIIF repositories.
2. **HTR / AI Evaluation (`cer_wer.R`)** $\rightarrow$ Evaluates automatic transcriptions against Ground Truth reference texts (CER / WER).
3. **Paleographic Conversion (`HTR_to_HSMS.R`)** $\rightarrow$ Converts provisional HTR symbols and abbreviations into standard HSMS notation.
4. **Formal & Structural Validation (`proofer_app.R`)** $\rightarrow$ Verifies strict compliance with the *HSMS Manual of Manuscript Transcription*.
5. **Lexicographical & PoS Auditing (`auditor_diccionario.R`)** $\rightarrow$ Audits EAGLES morphosyntactic tags, lemmas, and agglutinated forms.

<a name="1-iiif-manifest-downloader-en"></a>
#### 1. IIIF Manifest Downloader (`iiifdownloader.R`)
* **Functioning:** Loads a IIIF manifest from a remote URL (with browser-like HTTP/2 headers, automatic retries, and OS `curl` fallback) or from a local `.json`/`.txt` file. Automatically detects IIIF Presentation API (v2/v3) and Image API (v1/v2/v3), builds maximum-resolution image URLs, and downloads either the complete manuscript or a user-defined page range (e.g., `1-20, 25`) into a local folder as a **ZIP** bundle (with `attribution.txt`) or a single multi-page **PDF**.
* **Required R packages:** `shiny`, `bslib`, `jsonlite`, `httr2`, `zip`, `magick`, `rstudioapi`.

<a name="2-hsms-transcription-comparator-en"></a>
#### 2. HSMS CER-WER Analyzer (`cer_wer.R`)
* **Functioning:** Compares a reference text (*Ground Truth*, A) against an AI-generated transcription (*Hypothesis*, B). On the R server, it computes exact **Character Error Rate (CER)**, **Word Error Rate (WER)**, character accuracy, and Levenshtein edit operations (substitutions, insertions, deletions) via `utils::adist`. In the browser, a custom JavaScript engine aligns lines using Longest Common Subsequence (LCS) and highlights character-level insertions (`<ins>`) and deletions (`<del>`) in side-by-side or unified views, exporting a standalone **HTML** report.
* **Required R packages:** `shiny`, `bslib`.

<a name="3-hsms-text-processor-en"></a>
#### 3. HSMS Text Processor / HTR to HSMS (`HTR_to_HSMS.R`)
* **Functioning:** Validates UTF-8 encoding, strips BOM, normalizes line breaks, and sequentially executes **83 Perl-compatible regular expression rules** (77 paleographic and Unicode normalization rules + 6 whitespace cleanup rules). It isolates structural tags (`{CB`, `{HD`, `[fol.]`), converts editorial brackets and paragraph markers, expands medieval abbreviations and superscript letters into HSMS angle-bracket notation (`<...>`, `<<...>>`), normalizes combining diacritics into precomposed UTF-8 characters, provides a rule-by-rule match report, and exports a clean UTF-8 (`CRLF`) `.txt` file.
* **Required R packages:** `shiny`, `bslib`, `htmltools`.

<a name="4-hsms-proofer-en"></a>
#### 4. HSMS Proofer (`proofer_app.R` + 5 auxiliary modules)
* **Functioning:** A non-destructive validation suite (*"Proofer points; the editor decides"*) composed of six scripts (`proofer_app.R`, `validator_main.R`, `validator_core.R`, `validator_structure.R`, `validator_editorial.R`, and `technical_fixers.R`). It verifies the `TEXT.SIGLA.txt` naming convention, UTF-8 validity, absence of combining diacritics, global stack-based balancing of `<< >>`, `(( ))`, `< >`, `( )`, `[ ]`, and `{ }`, adherence to the 33 legal HSMS structural mnemonics, strict `[fol. Nr/Nv]` `r -> v` sequence and `{CBn.` column closures, and 16 editorial/typographical rules. Findings are displayed in an interactive `DT` table with a classic caret (`^`) diagnostic viewer and exported as **TSV** or **TXT** reports.
* **Required R packages:** `shiny`, `DT`, `bslib`.

<a name="5-hsms-dictionary-auditor-en"></a>
#### 5. HSMS Dictionary Auditor (`auditor_diccionario.R`)
* **Functioning:** Audits UTF-8 tab-delimited dictionary files (`medieval_form | PoS_1 | lemma_1 | ...`) across **19 rules** grouped into four independent modules: (1) Line format, allowed characters, and odd column count (`>= 3`); (2) EAGLES morphosyntactic tag structure and lemma/form congruence; (3) Cross-entry lexical consistency and configurable Levenshtein stem-distance threshold (0–5); and (4) Verification of agglutinated form components (`+`). Exports four separate UTF-8 reports (`.txt` and `.tsv`).
* **Required R packages:** `shiny`, `bslib`, `stringi`, `stringdist`, `htmltools`.

---

### How to Run the Applications in RStudio

1. Ensure that **[R](https://cran.r-project.org/)** and **[RStudio](https://posit.co/download/rstudio-desktop/)** are installed on the system.
2. Download or clone this repository to your local computer.
   * *Note for **HSMS Proofer**:* Ensure that `proofer_app.R` and its five companion files (`validator_main.R`, `validator_core.R`, `validator_structure.R`, `validator_editorial.R`, and `technical_fixers.R`) remain together in the same folder.
3. Double-click the `.R` file of the desired application (`iiifdownloader.R`, `cer_wer.R`, `HTR_to_HSMS.R`, `proofer_app.R`, or `auditor_diccionario.R`) to open it directly in **RStudio**.
4. Click the **`Run App`** button located in the top-right corner of the RStudio script editor.
5. The applications are designed so that if any required R package is missing on the system, it will be installed automatically before launching.

---

### 3. Licenses

Each application in this repository is governed by its respective license:

* **`iiifdownloader.R` (IIIF Manifest Downloader):** Creative Commons Attribution-NonCommercial-ShareAlike 4.0 International (**CC BY-NC-SA 4.0**).
* **`cer_wer.R` (HSMS Transcription Comparator):** Creative Commons Attribution-NonCommercial-ShareAlike 4.0 International (**CC BY-NC-SA 4.0**).
* **`HTR_to_HSMS.R` (HSMS Text Processor):** Creative Commons Attribution-NonCommercial-ShareAlike 4.0 International (**CC BY-NC-SA 4.0**).
* **`HSMS Proofer` (proofer_app.R and modules):** **MIT License**.
* **`auditor_diccionario.R` (HSMS Dictionary Auditor):** Creative Commons Attribution-NonCommercial-ShareAlike 4.0 International (**CC BY-NC-SA 4.0**).

---
---

# HSMS Digital Tools / Herramientas digitales del HSMS

*Read this in [English](#english) | Leer en [Español](#español)*

---
<a name="español"></a>

Este repositorio reúne un conjunto de cinco aplicaciones web desarrolladas con **Shiny** en **R** para la descarga de facsímiles, el postprocesamiento de transcripciones automáticas (HTR), la evaluación de tasas de error, la validación paleográfica y la auditoría lexicográfica y morfosintáctica de textos medievales y del Siglo de Oro, en el marco del **Hispanic Seminary of Medieval Studies (HSMS)** y del **[Old Spanish Textual Archive (OSTA)](https://oldspanishtextualarchive.org/)**.

---

### Resumen de las aplicaciones incluidas

| Aplicación | Fichero(s) principal(es) | Versión | Finalidad | Licencia |
| :--- | :--- | :---: | :--- | :--- |
| **[1. Descargador manifiestos IIIF](#1-iiif-manifest-downloader-es)** | `iiifdownloader.R` | `1.3.0` | Inspecciona manifiestos IIIF (v1/v2/v3) y descarga las imágenes en máxima resolución en formato ZIP o PDF. | CC BY-NC-SA 4.0 |
| **[2. Analizador CER-WER](#2-hsms-transcription-comparator-es)** | `cer_wer.R` | `1.0.0` | Compara transcripciones generadas con IA/HTR frente a un texto de referencia (*Ground Truth*) y calcula CER y WER. | CC BY-NC-SA 4.0 |
| **[3. Procesador de textos (HTR to HSMS)](#3-hsms-text-processor-es)** | `HTR_to_HSMS.R` | `0.1.0` | Convierte textos procedentes de HTR al sistema de transcripción paleográfica del HSMS mediante 83 reglas secuenciales. | CC BY-NC-SA 4.0 |
| **[4. HSMS Proofer](#4-hsms-proofer-es)** | `proofer_app.R` *(+ 5 módulos)* | `0.1.0` | Valida aspectos técnicos, estructurales, paleográficos y editoriales de transcripciones HSMS sin modificar el texto. | Licencia MIT |
| **[5. Auditor de diccionarios HSMS](#5-hsms-dictionary-auditor-es)** | `auditor_diccionario.R` | `2.6.0` | Audita diccionarios lexicográficos y etiquetas morfosintácticas EAGLES (PoS) mediante cuatro módulos especializados. | CC BY-NC-SA 4.0 |

---

### 1. Personas que han participado en el desarrollo

* **Francisco Gago Jover** (College of the Holy Cross / Hispanic Seminary of Medieval Studies) — Autor de `iiifdownloader.R`, `cer_wer.R`, `HTR_to_HSMS.R`, `auditor_diccionario.R` y coautor de `HSMS Proofer`.
* **José Manuel Fradejas Rueda** (Universidad de Valladolid) — Coautor de `HSMS Proofer` (`proofer_app.R`, `validator_main.R`, `validator_core.R`, `validator_structure.R`, `validator_editorial.R` y `technical_fixers.R`).
* **Proyecto:** [Old Spanish Textual Archive (OSTA)](https://oldspanishtextualarchive.org/) — Hispanic Seminary of Medieval Studies (HSMS).

---

### 2. Funcionamiento interno y flujo de trabajo editorial

Las cinco herramientas cubren de principio a fin el flujo de trabajo filológico digital, desde la obtención de las imágenes del códice o impreso hasta la anotación morfosintáctica final:

1. **Obtención de imágenes (`iiifdownloader.R`)** $\rightarrow$ Descarga los facsímiles en máxima resolución a partir de manifiestos IIIF.
2. **Evaluación de HTR / IA (`cer_wer.R`)** $\rightarrow$ Evalúa la calidad de las transcripciones automáticas frente a un texto de referencia (CER / WER).
3. **Conversión paleográfica (`HTR_to_HSMS.R`)** $\rightarrow$ Convierte las marcas provisionales de HTR y desarrolla las abreviaturas al formato HSMS.
4. **Validación formal y estructural (`proofer_app.R`)** $\rightarrow$ Comprueba el cumplimiento estricto del *HSMS Manual of Manuscript Transcription*.
5. **Auditoría lexicográfica y morfosintáctica (`auditor_diccionario.R`)** $\rightarrow$ Audita las etiquetas EAGLES (PoS), los lemas y las formas aglutinadas.

<a name="1-iiif-manifest-downloader-es"></a>
#### 1. Descargador manifiestos IIIF (`iiifdownloader.R`)
* **Funcionamiento:** Carga un manifiesto IIIF desde una URL remota (simulando cabeceras de navegador con soporte HTTP/2, reintentos automáticos y respaldo mediante `curl` del sistema) o desde un fichero `.json`/`.txt` local. Detecta automáticamente la versión de IIIF Presentation API (v2/v3) e Image API (v1/v2/v3), construye las URL de máxima resolución y descarga todas las imágenes o un rango específico (p. ej., `1-20, 25`) en una carpeta local como archivo **ZIP** (con `attribution.txt`) o como documento **PDF** multipágina.
* **Paquetes necesarios:** `shiny`, `bslib`, `jsonlite`, `httr2`, `zip`, `magick`, `rstudioapi`.

<a name="2-hsms-transcription-comparator-es"></a>
#### 2. Analizador CER-WER (`cer_wer.R`)
* **Funcionamiento:** Compara un texto de referencia (*Ground Truth*, A) con una transcripción generada mediante IA (*Hypothesis*, B). En el servidor R calcula mediante `utils::adist` la distancia de edición de Levenshtein (desglosada en sustituciones, inserciones y borrados), el **CER (*Character Error Rate*)**, el **WER (*Word Error Rate*)** y el porcentaje de precisión. En el navegador, un motor JavaScript alinea las líneas mediante el algoritmo LCS (*Longest Common Subsequence*) y resalta carácter por carácter las diferencias en vista lado a lado o unificada, permitiendo exportar un informe **HTML** autónomo.
* **Paquetes necesarios:** `shiny`, `bslib`.

<a name="3-hsms-text-processor-es"></a>
#### 3. Procesador de textos / HTR to HSMS (`HTR_to_HSMS.R`)
* **Funcionamiento:** Verifica la codificación UTF-8, elimina marcas BOM, unifica los saltos de línea y aplica secuencialmente **83 reglas de expresiones regulares compatibles con Perl** (77 reglas de conversión paleográfica y normalización Unicode + 6 reglas de limpieza de espacios). Aísla etiquetas estructurales (`{CB`, `{HD`, `[fol.]`), convierte signos editoriales y calderones, desarrolla abreviaturas medievales y letras voladas al formato HSMS (`<...>`, `<<...>>`), normaliza diacríticos combinados a caracteres UTF-8 precompuestos, genera un informe detallado de coincidencias por regla y exporta el fichero `.txt` resultante en UTF-8 (`CRLF`).
* **Paquetes necesarios:** `shiny`, `bslib`, `htmltools`.

<a name="4-hsms-proofer-es"></a>
#### 4. HSMS Proofer (`proofer_app.R` + 5 módulos auxiliares)
* **Funcionamiento:** Herramienta modular de validación no destructiva (*«Proofer señala; el editor decide»*) compuesta por seis ficheros R (`proofer_app.R`, `validator_main.R`, `validator_core.R`, `validator_structure.R`, `validator_editorial.R` y `technical_fixers.R`). Verifica el formato de nombre `TEXT.SIGLA.txt`, la validez UTF-8, la ausencia de marcas Unicode combinantes, el balanceo global mediante pila (*stack*) de `<< >>`, `(( ))`, `< >`, `( )`, `[ ]` y `{ }`, el cumplimiento del catálogo de 33 etiquetas estructurales legales del HSMS, la secuencia correlativa de folios `[fol. Nr/Nv]` (`r -> v`), el cierre de columnas `{CBn.` y 16 reglas editoriales y tipográficas. Presenta los resultados en una tabla interactiva `DT` con visor diagnóstico clásico (marcador `^` bajo la columna exacta del error) y permite exportar informes en **TSV** y **TXT**.
* **Paquetes necesarios:** `shiny`, `DT`, `bslib`.

<a name="5-hsms-dictionary-auditor-es"></a>
#### 5. Auditor de diccionarios HSMS (`auditor_diccionario.R`)
* **Funcionamiento:** Audita diccionarios tabulados en UTF-8 (`forma_medieval | PoS_1 | lema_1 | ...`) aplicando **19 reglas** distribuidas en cuatro módulos independientes: (1) Formato de línea, caracteres permitidos y número impar de columnas (`>= 3`); (2) Estructura morfosintáctica EAGLES y congruencia entre forma y lema; (3) Coherencia léxica cruzada entre entradas y distancia de Levenshtein entre raíces con umbral configurable (0–5); y (4) Verificación de componentes en formas aglutinadas (`+`). Permite previsualizar y descargar cuatro informes independientes en UTF-8 (`.txt` y `.tsv`).
* **Paquetes necesarios:** `shiny`, `bslib`, `stringi`, `stringdist`, `htmltools`.

---

### Cómo ejecutar las aplicaciones desde RStudio

1. Es necesario tener instalados **[R](https://cran.r-project.org/)** y **[RStudio](https://posit.co/download/rstudio-desktop/)** en el equipo.
2. Descargue o clone este repositorio en su ordenador.
   * *Nota importante para **HSMS Proofer**:* Los seis ficheros que componen la aplicación (`proofer_app.R`, `validator_main.R`, `validator_core.R`, `validator_structure.R`, `validator_editorial.R` y `technical_fixers.R`) deben permanecer guardados dentro de la **misma carpeta**.
3. Basta con hacer clic (o doble clic) sobre el fichero `.R` de la aplicación que se desee utilizar (`iiifdownloader.R`, `cer_wer.R`, `HTR_to_HSMS.R`, `proofer_app.R` o `auditor_diccionario.R`) para que se abra directamente en **RStudio**.
4. A continuación, debe hacerse clic en el botón **`Run App`**, situado en la esquina superior derecha del editor de código de RStudio.
5. Las aplicaciones están diseñadas para que, en caso de que falte algún paquete de R necesario en el equipo, este se instale automáticamente antes de iniciarse.

---

### 3. Licencias

Cada aplicación incluida en este repositorio se distribuye bajo su correspondiente licencia:

* **`iiifdownloader.R` (Descargador manifiestos IIIF):** Creative Commons Attribution-NonCommercial-ShareAlike 4.0 International (**CC BY-NC-SA 4.0**).
* **`cer_wer.R` (HSMS Transcription Comparator):** Creative Commons Attribution-NonCommercial-ShareAlike 4.0 International (**CC BY-NC-SA 4.0**).
* **`HTR_to_HSMS.R` (HSMS Text Processor):** Creative Commons Attribution-NonCommercial-ShareAlike 4.0 International (**CC BY-NC-SA 4.0**).
* **`HSMS Proofer` (proofer_app.R y módulos):** **Licencia MIT (MIT License)**.
* **`auditor_diccionario.R` (HSMS Dictionary Auditor):** Creative Commons Attribution-NonCommercial-ShareAlike 4.0 International (**CC BY-NC-SA 4.0**).