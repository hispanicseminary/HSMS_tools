# IIIF Manifest Downloader / Descargador manifiestos IIIF (`iiifdownloader.R`)

*Read this in [English](#english) | Leer en [Español](#español)*

---

<a name="english"></a>
## English

**Descargador manifiestos IIIF (IIIF Manifest Downloader)** (v1.3.0) is a Shiny web application designed to inspect IIIF manifests and download all associated manuscript or document images (or a custom subset/range of them) at maximum resolution, saving the result locally either as a compressed **ZIP** archive or as a single compiled **PDF** document.

### 1. Authors and Contributors

* **Author:** Francisco Gago Jover (College of the Holy Cross / Hispanic Seminary of Medieval Studies).
* **Project:** [Old Spanish Textual Archive (OSTA)](https://oldspanishtextualarchive.org/)
* **How to cite:** Gago Jover, Francisco. *Descargador manifiestos iiif*. Hispanic Seminary of Medieval Studies. Version 1.3.0. 2026.

---

### 2. Internal Functioning and How to Run

#### How It Works Internally

The application processes International Image Interoperability Framework (IIIF) manifests through a four-stage workflow:

1. **Manifest Acquisition (Remote URL or Local JSON/TXT File):**
   * Users can load a IIIF manifest either by entering its **direct URL** or by uploading a **local `.json` / `.txt` file** saved from a web browser (useful when repositories such as BnF Gallica restrict direct automated requests with HTTP 403 errors).
   * Remote HTTP requests are handled via `httr2` (`iiif_request`), configured with standard browser headers (`User-Agent`, `Accept`, `Accept-Language`, and dynamic `Referer`), HTTP/2 support, a 60-second timeout, and automatic exponential backoff retries on transient errors (`429`, `500`, `502`, `503`, `504`).
   * If `httr2` fails, `fetch_url_bytes` automatically falls back to invoking the operating system's native `curl` binary via `system2`.

2. **IIIF Presentation & Image API Parsing (v1, v2, and v3):**
   * The JSON parser (`parse_manifest_json_text`) strips any UTF-8 BOM, parses the manifest via `jsonlite::fromJSON`, and inspects `@context` (`get_iiif_version`) to detect whether the manifest follows **IIIF Presentation API v2** or **v3**.
   * It extracts the document title (`label`, sanitized for safe filenames), attribution metadata (`attribution` in v2 or `requiredStatement` in v3), and traverses all canvases (`sequences[[1]]$canvases` in v2; `items` in v3) via `find_images_v2` or `find_images_v3`.
   * For each image service, it detects the **IIIF Image API version** (`1`, `2`, or `3`) and constructs the corresponding maximum-resolution URL (`build_image_urls`):
     * **Image API v1:** `<base_url>/full/full/0/native.jpg`
     * **Image API v2:** `<base_url>/full/full/0/default.jpg`
     * **Image API v3:** `<base_url>/full/max/0/default.jpg`
     * *(Falls back to the direct resource ID URL if no image service is declared).*
   * Each image is assigned a sequential, sanitized filename (`0001_<canvas_label>.jpg`).

3. **Manifest Preview & Custom Range Selection:**
   * Clicking *Comprobar manifiesto* inspects the manifest and reports the total number of detected images, the IIIF version, and the work's title.
   * Users can choose to download **all images** or specify a **custom selection/range** (e.g., `1-20` or `1-5, 8, 10-12`), which is parsed, validated, and deduplicated by `parse_image_selection`.

4. **Sequential Download, Packaging (ZIP / PDF), and Local Saving:**
   * Images are downloaded sequentially with a polite `0.35s` delay between requests (`download_image_bytes`) while updating an on-screen progress bar.
   * **ZIP Output (`zip::zipr`):** Saves all downloaded `.jpg` files inside an `images/` folder alongside an `attribution.txt` file, and packages them into `<label>-<full|imgs_range>.zip`.
   * **PDF Output (`magick`):** Reads each downloaded image into memory via `magick::image_read`, appends the pages sequentially, and compiles them into a single multi-page PDF (`<label>-<full|imgs_range>.pdf`) via `magick::image_write`.
   * The final file is copied directly into the user's chosen local destination folder (defaulting to `~/Downloads`, with an interactive folder picker powered by `rstudioapi::selectDirectory` when running inside RStudio).

#### How to Run the Application in RStudio

1. Ensure that **[R](https://cran.r-project.org/)** and **[RStudio](https://posit.co/download/rstudio-desktop/)** are installed on the system.
2. Double-click the `iiifdownloader.R` file to open it directly in **RStudio**.
3. Click the **`Run App`** button located in the top-right corner of the RStudio script editor.
4. The application is designed so that if any required R package (`shiny`, `bslib`, `jsonlite`, `httr2`, `zip`, `magick`, `rstudioapi`) is missing, it will be installed automatically before launching.

---

### 3. License

This application is licensed under a **Creative Commons Attribution-NonCommercial-ShareAlike 4.0 International License (CC BY-NC-SA 4.0)**.

---
---

<a name="español"></a>
## Español

**Descargador manifiestos IIIF** (v1.3.0) es una aplicación web desarrollada con Shiny que permite inspeccionar manifiestos IIIF y descargar todas las imágenes asociadas a un manuscrito o documento (o un subconjunto específico de ellas) en su máxima resolución, guardando el resultado localmente como un archivo comprimido **ZIP** o como un único documento **PDF**.

### 1. Personas que han participado en el desarrollo

* **Autor:** Francisco Gago Jover (College of the Holy Cross / Hispanic Seminary of Medieval Studies).
* **Proyecto:** [Old Spanish Textual Archive (OSTA)](https://oldspanishtextualarchive.org/)
* **Cómo citar:** Gago Jover, Francisco. *Descargador manifiestos iiif*. Hispanic Seminary of Medieval Studies. Version 1.3.0. 2026.

---

### 2. Funcionamiento interno y ejecución desde RStudio

#### Funcionamiento interno de la aplicación

La aplicación procesa manifiestos bajo el estándar *International Image Interoperability Framework* (IIIF) a través de cuatro etapas:

1. **Obtención del manifiesto (URL remota o fichero JSON/TXT local):**
   * Permite cargar el manifiesto IIIF introduciendo directamente su **URL** o bien seleccionando un **fichero local (`.json` o `.txt`)** previamente guardado desde el navegador (opción especialmente útil cuando servidores como Gallica de la BnF bloquean las peticiones directas con un error HTTP 403).
   * Las peticiones HTTP se gestionan mediante el paquete `httr2` (`iiif_request`), simulando un navegador estándar (cabeceras `User-Agent`, `Accept`, `Accept-Language` y `Referer` dinámico), con soporte HTTP/2, tiempo de espera de 60 segundos y hasta 3 reintentos automáticos ante errores transitorios (`429`, `500`, `502`, `503`, `504`).
   * Si la descarga mediante `httr2` falla, la función `fetch_url_bytes` recurre automáticamente como respaldo al comando `curl` del sistema operativo a través de `system2`.

2. **Análisis del estándar IIIF (Presentation API v2/v3 e Image API v1/v2/v3):**
   * El analizador (`parse_manifest_json_text`) elimina cualquier marca BOM UTF-8, interpreta el JSON con `jsonlite::fromJSON` y examina el campo `@context` (`get_iiif_version`) para determinar si el manifiesto corresponde a la **versión 2** o a la **versión 3** de IIIF.
   * Extrae el título del documento (`label`, depurado mediante `sanitize_filename` para generar nombres de archivo seguros), los metadatos de atribución (`attribution` en v2 o `requiredStatement` en v3) y recorre todos los lienzos (*canvases*) mediante `find_images_v2` o `find_images_v3`.
   * Para cada imagen, identifica la versión de la **IIIF Image API** (`1`, `2` o `3`) y construye automáticamente la URL de máxima resolución (`build_image_urls`):
     * **Image API v1:** `<base_url>/full/full/0/native.jpg`
     * **Image API v2:** `<base_url>/full/full/0/default.jpg`
     * **Image API v3:** `<base_url>/full/max/0/default.jpg`
     * *(En caso de no existir un servicio de imagen declarado, emplea la URL directa del recurso).*
   * A cada imagen se le asigna un nombre de archivo numerado secuencialmente (`0001_<etiqueta_lienzo>.jpg`).

3. **Previsualización y selección de rangos de imágenes:**
   * El botón *Comprobar manifiesto* inspecciona el documento e informa en pantalla del número total de imágenes detectadas, la versión de IIIF y el título de la obra.
   * Es posible optar por descargar **todas las imágenes** o definir un **rango o selección específica** (p. ej., `1-20` o `1-5, 8, 10-12`), que es validado y depurado de duplicados mediante la función `parse_image_selection`.

4. **Descarga secuencial, empaquetado (ZIP / PDF) y guardado local:**
   * Las imágenes se descargan secuencialmente aplicando una pausa de `0,35` segundos entre peticiones (`download_image_bytes`) para no saturar el servidor remoto, mostrando el avance detallado en una barra de progreso.
   * **Formato ZIP (`zip::zipr`):** Almacena todas las imágenes `.jpg` dentro de una subcarpeta `images/` junto con el fichero `attribution.txt` y las empaqueta en el archivo `<etiqueta>-<full|imgs_rango>.zip`.
   * **Formato PDF (`magick`):** Lee cada imagen descargada mediante `magick::image_read`, concatena las páginas en orden y genera un único documento PDF multipágina (`<etiqueta>-<full|imgs_rango>.pdf`) mediante `magick::image_write`.
   * El archivo resultante se guarda directamente en la carpeta local indicada por el usuario (por defecto `~/Downloads`, contando además con un selector visual de carpetas mediante `rstudioapi::selectDirectory` cuando se ejecuta desde RStudio).

#### Cómo ejecutar la aplicación desde RStudio

1. Es necesario tener instalados **[R](https://cran.r-project.org/)** y **[RStudio](https://posit.co/download/rstudio-desktop/)** en el equipo.
2. Basta con hacer clic (o doble clic) sobre el fichero `iiifdownloader.R` para que se abra directamente en **RStudio**.
3. A continuación, debe hacerse clic en el botón **`Run App`**, situado en la esquina superior derecha del editor de código de RStudio.
4. La aplicación está diseñada para que, en caso de que falte algún paquete necesario (`shiny`, `bslib`, `jsonlite`, `httr2`, `zip`, `magick`, `rstudioapi`), este se instale automáticamente antes de iniciarse.

---

### 3. Licencia

Esta aplicación se distribuye bajo una licencia **Creative Commons Attribution-NonCommercial-ShareAlike 4.0 International License (CC BY-NC-SA 4.0)**.