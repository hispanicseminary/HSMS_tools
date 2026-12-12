# HSMS CER-WER Analyzer / Analizador CER-WER (`cer_wer.R`)

*Read this in [English](#english) | Leer en [Español](#español)*

---

<a name="english"></a>
## English

**HSMS CER-WER Analyzer / Analizador CER-WER** (v1.0.0) is a Shiny web application designed to compare AI-assisted transcriptions against a reference text (*Ground Truth*), highlighting character-by-character differences and computing standard transcription evaluation metrics (**CER** and **WER**).

### 1. Authors and Contributors

* **Author:** Francisco Gago Jover (College of the Holy Cross / Hispanic Seminary of Medieval Studies).
* **Project:** [Old Spanish Textual Archive (OSTA)](https://oldspanishtextualarchive.org/)
* **Acknowledgments & Inspiration:**
  * [*CER Simulator*](https://vibe-cer-simulator.vercel.app/) — Created with AI by Jan Odstrčilík as part of the DH Vibe Coding Advent Calendar, DigiLab of the Institute for Medieval Research, Austrian Academy of Sciences (2025).
  * [*diff · comparador de textos*](https://diff.wordkers.com/) — Created by [Wordkers](https://wordkers.com/) (Karb and Sil) under a CC BY 4.0 license.

---

### 2. Internal Functioning and How to Run

#### How It Works Internally

The application receives two texts encoded in **UTF-8**: a reference text (*Ground Truth*, Text A) and an AI-generated hypothesis transcription (Text B). Users can either upload `.txt` files or paste and edit the texts directly in the *Textos / Input Texts* tab (which also includes built-in sample texts, a button to swap both texts, and a clear button).

Internally, the application combines an R server-side statistical engine with a client-side JavaScript visual comparison engine:

1. **Text Normalization & Comparison Options:**
   * Before computing metrics or rendering differences, both texts can be optionally normalized to **ignore extra whitespace** (collapsing multiple spaces/tabs and trimming line edges) and/or **ignore letter case** (`Aa`).
   * The visual output can be toggled between **Side-by-side** and **Unified** views, with an option to display **Changes only** (collapsing identical lines into summary dividers).

2. **Line and Character Alignment (JavaScript LCS Engine):**
   * The R server sends the text pair and active options to a custom JavaScript handler (`renderDiff`).
   * Lines are aligned using a dynamic programming **Longest Common Subsequence (LCS)** algorithm (`diffLines` / `lcsOps`, with a safety cap of $4 \times 10^6$ matrix cells) after stripping common leading and trailing lines.
   * For lines identified as modified, a second character-level LCS algorithm (`diffChars`) isolates exact character insertions (`<ins>`) and deletions (`<del>`), rendering them dynamically in the browser.

3. **CER and WER Metric Computation (R Server Engine):**
   * **Character Error Rate (CER) & Edit Breakdown:** Using R's `adist(..., counts = TRUE)`, the application computes the exact Levenshtein edit distance at the character level, breaking down the total edits into **Substitutions**, **Insertions**, and **Deletions**. CER is calculated as:
     $$\text{CER} = \frac{\text{Substitutions} + \text{Insertions} + \text{Deletions}}{\text{Reference Characters}} \times 100$$
     Character accuracy is derived as $\max(0, 100 - \text{CER})$.
   * **Word Error Rate (WER):** Both texts are tokenized into words by whitespace. Each unique word in the combined vocabulary is mapped to a single UTF-8 character code via `intToUtf8(match(...))`, allowing `adist()` to compute the exact word-level Levenshtein distance and derive the WER percentage relative to the number of reference words.

4. **Reporting and Export:**
   * The interface displays four top summary cards (CER %, WER %, Character Edits, and Character Accuracy %), the interactive diff viewer, and a complete 13-row breakdown table in the *Informe / Report* tab.
   * Users can export a standalone, self-contained **HTML report** (`comparacion_hsms_<timestamp>.html`) encoded in UTF-8 that embeds the CSS stylesheet, summary metrics, and full color-coded comparison.

#### How to Run the Application in RStudio

1. Ensure that **[R](https://cran.r-project.org/)** and **[RStudio](https://posit.co/download/rstudio-desktop/)** are installed on the system.
2. Double-click the `cer_wer.R` file to open it directly in **RStudio**.
3. Click the **`Run App`** button located in the top-right corner of the RStudio script editor.
4. The application is designed so that if any required R package (`shiny`, `bslib`) is missing, it will be installed automatically before launching.

---

### 3. License

This application is licensed under under a **Creative Commons Attribution-NonCommercial-ShareAlike 4.0 International License (CC BY-NC-SA 4.0)**.

---
---

<a name="español"></a>
## Español

**HSMS CER-WER Analyzer / Analizador CER-WER** (v1.0.0) es una aplicación web desarrollada con Shiny para comparar transcripciones generadas con ayuda de Inteligencia Artificial frente a un texto de referencia (*Ground Truth*), resaltando las diferencias carácter por carácter y calculando métricas estándar de evaluación (**CER** y **WER**).

### 1. Personas que han participado en el desarrollo

* **Autor:** Francisco Gago Jover (College of the Holy Cross / Hispanic Seminary of Medieval Studies).
* **Proyecto:** [Old Spanish Textual Archive (OSTA)](https://oldspanishtextualarchive.org/)
* **Agradecimientos e inspiración:**
  * [*CER Simulator*](https://vibe-cer-simulator.vercel.app/) — Creado con IA por Jan Odstrčilík como parte del DH Vibe Coding Advent Calendar, DigiLab del Institute for Medieval Research, Austrian Academy of Sciences (2025).
  * [*diff · comparador de textos*](https://diff.wordkers.com/) — Creado por [Wordkers](https://wordkers.com/) (Karb y Sil) bajo licencia CC BY 4.0.

---

### 2. Funcionamiento interno y ejecución desde RStudio

#### Funcionamiento interno de la aplicación

La aplicación recibe dos textos codificados en **UTF-8**: un texto de referencia (*Ground Truth*, Texto A) y una transcripción generada por IA (Texto B). Es posible cargar ambos textos mediante ficheros `.txt` o bien introducirlos y editarlos directamente en la pestaña *Textos / Input Texts* (la cual incluye también textos de prueba predefinidos, un botón para intercambiar ambos textos y un botón de limpieza).

Internamente, la aplicación combina un motor estadístico en el servidor R con un motor de comparación visual en JavaScript ejecutado en el navegador:

1. **Normalización y opciones de visualización:**
   * Antes de calcular las métricas o generar la comparación visual, los textos pueden normalizarse opcionalmente para **ignorar espacios extra** (unificando múltiples espacios o tabulaciones y recortando los márgenes de línea) y/o **ignorar mayúsculas y minúsculas** (`Aa`).
   * La vista de comparación puede alternarse entre **Lado a lado** (*Side by side*) y **Unificado** (*Unified*), e incluye la opción **Solo cambios** (*Changes only*), que oculta las líneas idénticas agrupándolas en un indicador resumido.

2. **Alineación de líneas y caracteres (Motor LCS en JavaScript):**
   * El servidor de Shiny envía los textos y los parámetros activos a un manejador personalizado de JavaScript (`renderDiff`).
   * Las líneas se alinean mediante programación dinámica aplicando el algoritmo de **Subsecuencia Común Más Larga (LCS, *Longest Common Subsequence*)** (`diffLines` / `lcsOps`, con un límite de seguridad de $4 \times 10^6$ celdas) tras descartar los prefijos y sufijos de líneas idénticas.
   * En aquellas líneas que presentan modificaciones, se ejecuta un segundo algoritmo LCS a nivel de carácter (`diffChars`) que identifica las inserciones (`<ins>`) y los borrados (`<del>`) exactos para resaltarlos visualmente.

3. **Cálculo de métricas CER y WER (Motor en R):**
   * **Tasa de error de caracteres (CER) y desglose de ediciones:** Mediante la función `adist(..., counts = TRUE)` de R, se calcula la distancia de edición de Levenshtein entre el texto de referencia y la hipótesis, desglosando el total de operaciones en **Sustituciones**, **Inserciones** y **Borrados**. El CER se obtiene mediante la fórmula:
     $$\text{CER} = \frac{\text{Sustituciones} + \text{Inserciones} + \text{Borrados}}{\text{Caracteres en Referencia}} \times 100$$
     La precisión de caracteres se calcula como $\max(0, 100 - \text{CER})$.
   * **Tasa de error de palabras (WER):** Ambos textos se tokenizan por palabras. Cada palabra única del vocabulario conjunto se codifica como un carácter UTF-8 individual mediante `intToUtf8(match(...))`, lo que permite aplicar `adist()` a nivel léxico para obtener la distancia de Levenshtein entre secuencias de palabras y calcular el porcentaje de WER respecto al total de palabras de la referencia.

4. **Informes y exportación:**
   * La interfaz muestra cuatro tarjetas superiores de resumen (CER %, WER %, total de ediciones de caracteres y porcentaje de precisión), el visor interactivo de diferencias y una tabla detallada con 13 métricas en la pestaña *Informe / Report*.
   * Permite descargar un **informe autónomo en formato HTML** (`comparacion_hsms_<timestamp>.html`) codificado en UTF-8, que integra las hojas de estilo CSS, el resumen de métricas y la visualización completa de las diferencias.

#### Cómo ejecutar la aplicación desde RStudio

1. Es necesario tener instalados **[R](https://cran.r-project.org/)** y **[RStudio](https://posit.co/download/rstudio-desktop/)** en el equipo.
2. Basta con hacer clic (o doble clic) sobre el fichero `cer_wer.R` para que se abra directamente en **RStudio**.
3. A continuación, debe hacerse clic en el botón **`Run App`**, situado en la esquina superior derecha del editor de código de RStudio.
4. La aplicación está diseñada para que, en caso de que falte algún paquete necesario (`shiny`, `bslib`), este se instale automáticamente antes de iniciarse.

---

### 3. Licencia

Esta aplicación se distribuye bajo una licencia **Creative Commons Attribution-NonCommercial-ShareAlike 4.0 International License (CC BY-NC-SA 4.0)**