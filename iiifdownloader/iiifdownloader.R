# =========================================================
# Descargador manifiestos IIIF
# =========================================================
paquetes <- c("shiny", "bslib", "jsonlite", "httr2", "zip", "magick", "rstudioapi")
nuevos <- paquetes[!(paquetes %in% installed.packages()[, "Package"])]
if (length(nuevos)) install.packages(nuevos)

library(shiny)
library(bslib)
library(jsonlite)
library(httr2)
library(zip)
library(magick)

APP_VERSION <- "1.3.0"

# ============================================================
# FUNCIONES AUXILIARES IIIF v1 / v2 / v3
# ============================================================

# Limpia códigos de formato ANSI en mensajes de error de R/httr2
clean_error_msg <- function(msg) {
  gsub("\033\\[[0-9;]*[a-zA-Z]", "", msg)
}

# Configura la petición simulando un navegador estándar
iiif_request <- function(url, accept_header = "*/*") {
  parsed <- httr2::url_parse(url)
  origin <- paste0(parsed$scheme, "://", parsed$hostname)

  request(url) |>
    req_user_agent(
      "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/124.0.0.0 Safari/537.36"
    ) |>
    req_headers(
      "Accept" = accept_header,
      "Accept-Language" = "es-ES,es;q=0.9,fr;q=0.8,en;q=0.7",
      "Cache-Control" = "no-cache",
      "Referer" = paste0(origin, "/")
    ) |>
    req_options(http_version = 2L) |>
    req_retry(
      max_tries = 3,
      is_transient = function(resp) resp_status(resp) %in% c(429, 500, 502, 503, 504),
      backoff = function(i) i * 2
    ) |>
    req_timeout(60)
}

# Descarga bytes desde una URL con respaldo mediante el comando 'curl' del sistema
fetch_url_bytes <- function(url, accept_header = "*/*") {
  res <- tryCatch({
    resp <- iiif_request(url, accept_header = accept_header) |>
      req_perform()
    resp_check_status(resp)
    resp_body_raw(resp)
  }, error = function(e) {
    NULL
  })

  if (!is.null(res) && length(res) > 0) {
    return(res)
  }

  # Respaldo con el binario curl del sistema operativo
  tmp <- tempfile("iiif_dl_")
  on.exit(unlink(tmp), add = TRUE)

  parsed <- httr2::url_parse(url)
  origin <- paste0(parsed$scheme, "://", parsed$hostname, "/")
  ua <- "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/124.0.0.0 Safari/537.36"

  status <- suppressWarnings(
    system2(
      "curl",
      args = c(
        "-s", "-S", "-L", "--fail",
        "-A", shQuote(ua),
        "-H", shQuote(paste0("Accept: ", accept_header)),
        "-H", shQuote("Accept-Language: es-ES,es;q=0.9,fr;q=0.8,en;q=0.7"),
        "-e", shQuote(origin),
        "-o", shQuote(tmp),
        shQuote(url)
      ),
      stdout = FALSE,
      stderr = FALSE
    )
  )

  if (identical(status, 0L) && file.exists(tmp) && file.info(tmp)$size > 0) {
    return(readBin(tmp, what = "raw", n = file.info(tmp)$size))
  }

  resp <- iiif_request(url, accept_header = accept_header) |>
    req_perform()
  resp_check_status(resp)
  resp_body_raw(resp)
}

get_iiif_version <- function(data) {
  ctx <- data[["@context"]]
  if (is.list(ctx)) ctx <- unlist(ctx)
  if (is.character(ctx) && length(ctx) > 0) {
    ctx <- ctx[length(ctx)]
    if (endsWith(ctx, "2/context.json")) return(2L)
    if (endsWith(ctx, "3/context.json")) return(3L)
  }
  stop("El contexto (@context) de IIIF no es compatible o no es válido.")
}

extract_label_v3 <- function(label_obj) {
  if (is.null(label_obj)) return("descarga-iiif")
  if (is.character(label_obj)) {
    vals <- label_obj[!is.na(label_obj) & nzchar(label_obj)]
    if (length(vals) > 0) return(vals[1])
  }
  if (is.list(label_obj)) {
    vals <- unlist(label_obj, use.names = FALSE)
    vals <- vals[!is.na(vals) & nzchar(vals)]
    if (length(vals) > 0) return(as.character(vals[1]))
  }
  "descarga-iiif"
}

extract_attribution_v3 <- function(data) {
  rs <- data[["requiredStatement"]]
  if (is.null(rs) || is.null(rs$label) || is.null(rs$value)) return("")
  lbl <- paste(unlist(rs$label, use.names = FALSE), collapse = " ")
  val <- paste(unlist(rs$value, use.names = FALSE), collapse = " ")
  trimws(paste(lbl, val))
}

sanitize_filename <- function(name) {
  name <- gsub("[/\\\\:*?\"<>|]", "_", name)
  trimws(name)
}

find_images_v2 <- function(data) {
  canvases <- data[["sequences"]][[1]][["canvases"]]
  out <- list()
  idx_global <- 0L

  for (canvas in canvases) {
    images <- canvas[["images"]]
    n_imgs <- length(images)
    canvas_label <- if (!is.null(canvas[["label"]])) extract_label_v3(canvas[["label"]]) else "pagina"

    for (i in seq_along(images)) {
      img <- images[[i]]
      res <- img[["resource"]]
      res_id <- res[["@id"]] %||% res[["id"]]
      svc <- res[["service"]]

      if (is.list(svc) && !is.null(names(svc))) {
        img_url <- svc[["@id"]] %||% svc[["id"]]
        svc_ctx <- as.character(svc[["@context"]] %||% "")
      } else if (is.list(svc) && length(svc) >= 1) {
        img_url <- svc[[1]][["@id"]] %||% svc[[1]][["id"]]
        svc_ctx <- as.character(svc[[1]][["@context"]] %||% "")
      } else {
        img_url <- NULL
        svc_ctx <- ""
      }

      api_ver <- if (grepl("image/1/", svc_ctx, fixed = TRUE)) 1L else 2L

      if ((!is.null(img_url) && nzchar(img_url)) || (!is.null(res_id) && nzchar(res_id))) {
        idx_global <- idx_global + 1L
        suffix <- if (n_imgs > 1) paste0("_", i - 1L) else ""
        fname <- sprintf(
          "%04d_%s.jpg",
          idx_global,
          sanitize_filename(paste0(canvas_label, suffix))
        )
        out[[idx_global]] <- list(
          filename = fname,
          base_url = img_url,
          direct_url = res_id,
          api_version = api_ver
        )
      }
    }
  }
  out
}

find_images_v3 <- function(data) {
  canvases <- data[["items"]]
  out <- list()
  idx_global <- 0L

  for (canvas in canvases) {
    canvas_label <- extract_label_v3(canvas[["label"]])
    ann_pages <- canvas[["items"]]
    for (page in ann_pages) {
      images <- page[["items"]]
      n_imgs <- length(images)
      for (i in seq_along(images)) {
        item <- images[[i]]
        body <- item[["body"]]
        if (!is.null(body) && identical(body[["type"]], "Image")) {
          body_id <- body[["id"]] %||% body[["@id"]]
          svc_raw <- body[["service"]]
          svc <- if (is.list(svc_raw) && !is.null(names(svc_raw))) svc_raw else svc_raw[[1]]
          img_url <- svc[["id"]] %||% svc[["@id"]]
          svc_type <- svc[["type"]] %||% svc[["@type"]] %||% ""
          svc_prof <- svc[["profile"]]
          if (is.list(svc_prof) || length(svc_prof) > 1) svc_prof <- unlist(svc_prof)[1]
          svc_prof <- as.character(svc_prof %||% "")
          
          is_v3 <- identical(svc_type, "ImageService3") ||
            grepl("image/3/", svc_prof, fixed = TRUE) ||
            svc_prof %in% c("level0", "level1", "level2")
          api_ver <- if (is_v3) 3L else 2L
          
          idx_global <- idx_global + 1L
          suffix <- if (n_imgs > 1) paste0("_", i - 1L) else ""
          fname <- sprintf(
            "%04d_%s.jpg",
            idx_global,
            sanitize_filename(paste0(canvas_label, suffix))
          )
          out[[idx_global]] <- list(
            filename = fname,
            base_url = img_url,
            direct_url = body_id,
            api_version = api_ver
          )
        }
      }
    }
  }
  out
}

# Procesa el texto JSON de un manifiesto (ya provenga de URL o de fichero local)
parse_manifest_json_text <- function(raw_json) {
  if (!is.character(raw_json) || length(raw_json) != 1L || !nzchar(trimws(raw_json))) {
    stop("El manifiesto no contiene un texto JSON válido.")
  }

  raw_json <- sub("^\ufeff", "", raw_json)
  data <- jsonlite::fromJSON(raw_json, simplifyVector = FALSE)
  
  iiif_ver <- get_iiif_version(data)
  if (iiif_ver == 2L) {
    raw_label <- extract_label_v3(data[["label"]])
    decoded_label <- tryCatch(utils::URLdecode(as.character(raw_label)[1]), error = function(e) raw_label)
    label <- sanitize_filename(decoded_label)
    attr_text <- paste(unlist(data[["attribution"]], use.names = FALSE), collapse = " ")
    items <- find_images_v2(data)
  } else {
    label <- sanitize_filename(extract_label_v3(data[["label"]]))
    attr_text <- extract_attribution_v3(data)
    items <- find_images_v3(data)
  }
  
  if (length(items) == 0) {
    stop("No se encontraron imágenes en el manifiesto.")
  }
  
  list(
    version = iiif_ver,
    label = if (length(label) == 1L && !is.na(label) && nzchar(label)) label else "descarga-iiif",
    attribution = if (length(attr_text) == 1L && !is.na(attr_text)) attr_text else "",
    items = items,
    image_count = length(items)
  )
}

parse_manifest_from_url <- function(manifest_url) {
  raw_bytes <- fetch_url_bytes(
    manifest_url,
    accept_header = "application/ld+json, application/json, text/plain, */*;q=0.8"
  )
  raw_json <- rawToChar(raw_bytes)
  Encoding(raw_json) <- "UTF-8"
  parse_manifest_json_text(raw_json)
}

parse_manifest_from_file <- function(filepath) {
  tamano <- file.info(filepath)$size
  if (is.na(tamano) || tamano == 0) {
    stop("El fichero JSON seleccionado está vacío.")
  }
  raw_bytes <- readBin(filepath, what = "raw", n = tamano)
  raw_json <- rawToChar(raw_bytes)
  Encoding(raw_json) <- "UTF-8"
  parse_manifest_json_text(raw_json)
}

# Convierte una cadena como "1-10, 15, 20-25" en un vector de índices válidos
parse_image_selection <- function(range_str, max_images) {
  texto <- trimws(range_str)
  if (!nzchar(texto)) return(NULL)
  
  partes <- unlist(strsplit(texto, "[,;]+"))
  indices <- integer(0)
  
  for (p in partes) {
    p <- trimws(p)
    if (!nzchar(p)) next
    
    if (grepl("^[0-9]+\\s*-\\s*[0-9]+$", p)) {
      nums <- as.integer(unlist(strsplit(p, "\\s*-\\s*")))
      if (any(is.na(nums)) || nums[1] < 1L || nums[2] < nums[1]) return(NULL)
      indices <- c(indices, seq.int(nums[1], nums[2]))
    } else if (grepl("^[0-9]+$", p)) {
      num <- as.integer(p)
      if (is.na(num) || num < 1L) return(NULL)
      indices <- c(indices, num)
    } else {
      return(NULL)
    }
  }
  
  indices <- unique(indices)
  indices <- indices[indices >= 1L & indices <= max_images]
  if (length(indices) == 0L) return(NULL)
  indices
}

build_image_urls <- function(items) {
  lapply(items, function(it) {
    if (!is.null(it$base_url) && nzchar(it$base_url)) {
      if (identical(it$api_version, 1L)) {
        it$url <- paste0(it$base_url, "/full/full/0/native.jpg")
      } else if (identical(it$api_version, 3L)) {
        it$url <- paste0(it$base_url, "/full/max/0/default.jpg")
      } else {
        it$url <- paste0(it$base_url, "/full/full/0/default.jpg")
      }
    } else {
      it$url <- it$direct_url
    }
    it
  })
}

download_image_bytes <- function(url) {
  Sys.sleep(0.35)
  fetch_url_bytes(
    url,
    accept_header = "image/avif,image/webp,image/apng,image/*,*/*;q=0.8"
  )
}

default_download_dir <- function() {
  dl <- path.expand("~/Downloads")
  if (dir.exists(dl)) return(dl)
  getwd()
}


# ============================================================
# INTERFAZ DE USUARIO
# ============================================================

ui <- navbarPage(

  theme = bs_theme(
    version = 5,
    bootswatch = "sandstone"
  ),

  title = tagList(
    tags$img(
      src = "https://oldspanishtextualarchive.org/css/hsms.png",
      height = "80px",
      style = "margin-right: 15px; margin-top: -5px;"
    ),
    "Descargador manifiestos IIIF"
  ),

  # ==========================================================
  # PESTAÑA DE DESCARGA
  # ==========================================================

  tabPanel(
    "Descarga",

    sidebarLayout(

      sidebarPanel(
        radioButtons(
          inputId = "sourceMode",
          label = "Origen del manifiesto IIIF:",
          choices = c(
            "URL del manifiesto" = "url",
            "Fichero local (.json / .txt)" = "file"
          ),
          selected = "url"
        ),

        conditionalPanel(
          condition = "input.sourceMode == 'url'",
          textInput(
            inputId = "url",
            label = "URL del manifiesto IIIF:",
            value = "",
            width = "100%"
          )
        ),

        conditionalPanel(
          condition = "input.sourceMode == 'file'",
          fileInput(
            inputId = "manifestFile",
            label = "Seleccionar fichero de manifiesto:",
            accept = c(".json", ".txt", "application/json", "text/plain"),
            buttonLabel = "Seleccionar...",
            placeholder = "Ningún fichero seleccionado"
          )
        ),

        actionButton(
          inputId = "preview_btn",
          label = "Comprobar manifiesto",
          class = "btn-secondary w-100"
        ),

        hr(),

        selectInput(
          inputId = "selectionMode",
          label = "Imágenes a descargar:",
          choices = c(
            "Todas las imágenes" = "all",
            "Rango o selección específica" = "custom"
          ),
          selected = "all"
        ),

        conditionalPanel(
          condition = "input.selectionMode == 'custom'",
          textInput(
            inputId = "imageRange",
            label = "Rango o números de imagen:",
            value = "",
            placeholder = "Ej.: 1-20 o 1-5, 8, 10-12"
          ),
          helpText(
            "Indique intervalos con guion (1-20) o números sueltos separados por comas (1, 3, 5-10)."
          )
        ),

        selectInput(
          inputId = "outputFormat",
          label = "Formato de salida:",
          choices = c(
            "Archivo comprimido (ZIP)" = "zip",
            "Documento (PDF)" = "pdf"
          ),
          selected = "zip"
        ),

        hr(),

        textInput(
          inputId = "targetDir",
          label = "Guardar en la carpeta:",
          value = default_download_dir(),
          width = "100%"
        ),

        actionButton(
          inputId = "browse_btn",
          label = "Seleccionar carpeta...",
          class = "btn-outline-secondary w-100"
        ),

        hr(),

        actionButton(
          inputId = "prepare_btn",
          label = "Descargar",
          class = "btn-primary w-100 mb-2"
        ),

        actionButton(
          inputId = "clear_msgs_btn",
          label = "Limpiar mensajes",
          class = "btn-outline-danger w-100"
        ),

        hr(),

        tags$p(
          tags$strong("Proceso:")
        ),

        tags$ol(
          tags$li("Lectura y validación del manifiesto IIIF (desde URL o fichero JSON local)."),
          tags$li("Selección de todas las imágenes o del rango indicado."),
          tags$li("Descarga secuencial en máxima resolución (compatible con API v1, v2 y v3)."),
          tags$li("Guardado en formato ZIP o PDF en la carpeta seleccionada.")
        )
      ),

      mainPanel(
        div(
          class = "alert alert-info",
          tags$strong("Consejo para manifiestos grandes y servidores como Gallica (BnF): "),
          "Para manifiestos muy extensos (más de 200 imágenes), se recomienda generar un archivo ",
          tags$strong("ZIP"),
          " o descargar por rangos (por ejemplo, de 50 en 50 imágenes). ",
          "Si un servidor bloquea el acceso directo a la URL del manifiesto con un error 403, puede guardar el manifiesto JSON desde su navegador y cargarlo con la opción ",
          tags$strong("«Fichero local (.json / .txt)»"),
          "."
        ),

        uiOutput("preview_ui"),
        uiOutput("status_ui")
      )
    )
  ),

  # ==========================================================
  # PESTAÑA ACERCA DE
  # ==========================================================

  tabPanel(
    "Acerca de",

    fluidPage(
      br(),

      h2("Descargador manifiestos IIIF"),

      p(
        paste("Versión:", APP_VERSION)
      ),

      hr(),

      h3("Autores"),

      p(
        HTML(
          "Francisco Gago Jover, College of the Holy Cross / Hispanic Seminary of Medieval Studies"
        )
      ),

      hr(),

      h3("Descripción"),

      p(
        paste(
          "Esta aplicación permite descargar todas las imágenes",
          "(o un subconjunto específico de ellas) asociadas a un",
          "manifiesto IIIF en formato comprimido ZIP o como un",
          "único documento PDF."
        )
      ),

      hr(),

      h3("Funcionamiento"),

      tags$ul(
        tags$li(
          "Permite cargar el manifiesto IIIF tanto a partir de su URL como desde un fichero JSON/TXT guardado en el ordenador."
        ),
        tags$li(
          "Detecta automáticamente la versión del estándar IIIF (Image API v1, v2 o v3) y extrae las referencias de las imágenes en máxima resolución."
        ),
        tags$li(
          "Permite descargar el manifiesto completo o especificar un rango concreto de imágenes (por ejemplo, 1-25 o 1, 5, 10-15)."
        ),
        tags$li(
          "Guarda automáticamente el archivo resultante (ZIP o PDF) en la carpeta local seleccionada."
        )
      ),

      hr(),
      h3("Cómo citar"),
      
      p(
        paste(
          "Gago Jover, Francisco. Descargador manifiestos iiif. Hispanic Seminary of Medieval Studies. Version 1.3.0. 2026."
        )
      ),
      
      hr(),
      h3("Licencia"),
      
      p(
        paste(
          "This work is licensed under a Creative Commons Attribution-NonCommercial-ShareAlike 4.0 International License."
        )
      ),
	  hr(),
      h3("Proyecto"),

      p(
        tags$a(
          href = "https://oldspanishtextualarchive.org/",
          target = "_blank",
          rel = "noopener noreferrer",
          "Old Spanish Textual Archive"
        )
      )
    )
  )
)


# ============================================================
# LÓGICA DEL SERVIDOR
# ============================================================

server <- function(input, output, session) {

  preview_rv <- reactiveValues(
    status = NULL, # "ok" o "error"
    message = NULL,
    info = NULL,
    source_key = NULL
  )

  job_rv <- reactiveValues(
    status_type = NULL, # "info", "success", "error"
    message = NULL
  )

  # Limpiar mensajes automáticamente cuando el usuario cambia la URL, el archivo o el modo de entrada
  observeEvent(list(input$url, input$manifestFile, input$sourceMode), {
    preview_rv$status <- NULL
    preview_rv$message <- NULL
    preview_rv$info <- NULL
    preview_rv$source_key <- NULL
    job_rv$status_type <- NULL
    job_rv$message <- NULL
  }, ignoreInit = TRUE)

  # Botón para limpiar manualmente todos los mensajes
  observeEvent(input$clear_msgs_btn, {
    preview_rv$status <- NULL
    preview_rv$message <- NULL
    job_rv$status_type <- NULL
    job_rv$message <- NULL
  })

  # Botón (×) para cerrar individualmente el mensaje de previsualización
  observeEvent(input$close_preview_msg, {
    preview_rv$status <- NULL
    preview_rv$message <- NULL
  })

  # Botón (×) para cerrar individualmente el mensaje de estado/descarga
  observeEvent(input$close_status_msg, {
    job_rv$status_type <- NULL
    job_rv$message <- NULL
  })

  # Función auxiliar para obtener el manifiesto según el modo seleccionado
  load_current_manifest <- function() {
    if (identical(input$sourceMode, "file")) {
      if (is.null(input$manifestFile) || !nzchar(input$manifestFile$datapath)) {
        stop("Por favor, seleccione primero un fichero de manifiesto (.json o .txt).")
      }
      parse_manifest_from_file(input$manifestFile$datapath)
    } else {
      manifest_url <- trimws(input$url)
      if (!nzchar(manifest_url)) {
        stop("Por favor, introduzca primero la URL de un manifiesto.")
      }
      parse_manifest_from_url(manifest_url)
    }
  }

  current_source_key <- function() {
    if (identical(input$sourceMode, "file")) {
      if (is.null(input$manifestFile)) return("")
      paste0("file:", input$manifestFile$datapath)
    } else {
      paste0("url:", trimws(input$url))
    }
  }

  # Selector de carpetas mediante la API de RStudio (con aviso alternativo)
  observeEvent(input$browse_btn, {
    start_dir <- if (dir.exists(input$targetDir)) input$targetDir else default_download_dir()
    selected <- NULL

    if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
      selected <- tryCatch(
        rstudioapi::selectDirectory(
          caption = "Seleccionar carpeta de descarga",
          path = start_dir
        ),
        error = function(e) NULL
      )
    }

    if (!is.null(selected) && length(selected) == 1 && nzchar(selected)) {
      updateTextInput(session, "targetDir", value = selected)
    } else {
      showNotification(
        "El selector de carpetas no está disponible fuera de RStudio; escriba o pegue la ruta de la carpeta directamente.",
        type = "message"
      )
    }
  })

  # Previsualizar manifiesto y contar imágenes
  observeEvent(input$preview_btn, {
    job_rv$status_type <- NULL
    job_rv$message <- NULL

    withProgress(message = "Inspeccionando manifiesto IIIF...", value = 0.5, {
      tryCatch({
        info <- load_current_manifest()
        preview_rv$status <- "ok"
        preview_rv$info <- info
        preview_rv$source_key <- current_source_key()
        preview_rv$message <- sprintf(
          "Manifiesto encontrado: %d %s detectada%s (IIIF v%d — «%s»).",
          info$image_count,
          if (info$image_count == 1) "imagen" else "imágenes",
          if (info$image_count == 1) "" else "s",
          info$version,
          info$label
        )
      }, error = function(e) {
        preview_rv$status <- "error"
        preview_rv$info <- NULL
        preview_rv$source_key <- NULL
        preview_rv$message <- paste(
          "Error en la previsualización:",
          clean_error_msg(conditionMessage(e))
        )
      })
    })
  })

  output$preview_ui <- renderUI({
    if (is.null(preview_rv$message)) {
      return(
        div(
          class = "alert alert-secondary",
          "Introduzca una URL o seleccione un fichero JSON de manifiesto IIIF y pulse «Comprobar manifiesto» o «Descargar»."
        )
      )
    }

    close_btn <- actionLink(
      inputId = "close_preview_msg",
      label = HTML("&times;"),
      style = "float: right; font-size: 1.5rem; font-weight: bold; line-height: 1; text-decoration: none; color: inherit;"
    )

    if (identical(preview_rv$status, "error")) {
      div(
        class = "alert alert-danger",
        close_btn,
        h4(HTML("&#9888; No se ha podido leer el manifiesto.")),
        p(preview_rv$message, style = "margin-bottom: 0;")
      )
    } else {
      div(
        class = "alert alert-success",
        close_btn,
        h4(HTML("&#10004; Manifiesto leído correctamente.")),
        p(preview_rv$message, style = "margin-bottom: 0;")
      )
    }
  })

  # Descargar archivo ZIP o PDF y guardar en la carpeta seleccionada
  observeEvent(input$prepare_btn, {
    job_rv$status_type <- "info"
    job_rv$message <- "Obteniendo el manifiesto y preparando los archivos..."

    out_fmt <- input$outputFormat
    target_dir <- trimws(input$targetDir)
    sel_mode <- input$selectionMode
    range_str <- input$imageRange

    if (!nzchar(target_dir) || !dir.exists(target_dir)) {
      job_rv$status_type <- "error"
      job_rv$message <- "Por favor, seleccione o introduzca una ruta de carpeta existente y válida para guardar la descarga."
      return()
    }

    withProgress(message = "Procesando manifiesto IIIF...", value = 0, {
      tryCatch({
        incProgress(0.05, detail = "Leyendo JSON del manifiesto...")
        src_key <- current_source_key()

        info <- if (!is.null(preview_rv$info) && identical(preview_rv$source_key, src_key) && nzchar(src_key)) {
          preview_rv$info
        } else {
          load_current_manifest()
        }

        preview_rv$status <- "ok"
        preview_rv$info <- info
        preview_rv$source_key <- src_key
        preview_rv$message <- sprintf(
          "Manifiesto encontrado: %d %s detectada%s (IIIF v%d — «%s»).",
          info$image_count,
          if (info$image_count == 1) "imagen" else "imágenes",
          if (info$image_count == 1) "" else "s",
          info$version,
          info$label
        )

        # Filtrar imágenes si el usuario eligió un rango específico
        selected_items <- info$items
        file_suffix <- "full"

        if (identical(sel_mode, "custom")) {
          idx <- parse_image_selection(range_str, info$image_count)
          if (is.null(idx)) {
            stop(
              sprintf(
                "El rango de imágenes no es válido. Introduzca números entre 1 y %d (por ejemplo: 1-10 o 1, 3, 5-8).",
                info$image_count
              )
            )
          }
          selected_items <- info$items[idx]
          file_suffix <- paste0("imgs_", sanitize_filename(gsub("\\s+", "", range_str)))
        }

        label <- info$label
        attr_text <- info$attribution
        items <- build_image_urls(selected_items)
        n_items <- length(items)

        work_dir <- tempfile("iiif_job_")
        dir.create(work_dir, recursive = TRUE)

        if (out_fmt == "zip") {
          img_dir <- file.path(work_dir, "images")
          dir.create(img_dir)

          for (i in seq_along(items)) {
            incProgress(
              0.05 + 0.70 * (i / n_items),
              detail = sprintf("Descargando imagen %d de %d...", i, n_items)
            )
            raw_bytes <- download_image_bytes(items[[i]]$url)
            writeBin(raw_bytes, file.path(img_dir, items[[i]]$filename))
          }

          writeLines(attr_text, file.path(work_dir, "attribution.txt"), useBytes = TRUE)

          incProgress(0.85, detail = "Creando archivo ZIP...")
          zip_path <- file.path(work_dir, paste0(label, "-", file_suffix, ".zip"))
          files_to_zip <- c(
            list.files(img_dir, full.names = TRUE),
            file.path(work_dir, "attribution.txt")
          )
          zip::zipr(zipfile = zip_path, files = files_to_zip, root = work_dir)

          incProgress(0.95, detail = "Guardando en la carpeta seleccionada...")
          dest_path <- file.path(target_dir, basename(zip_path))
          file.copy(zip_path, dest_path, overwrite = TRUE)

          incProgress(1.0, detail = "¡Completado!")
          job_rv$status_type <- "success"
          job_rv$message <- sprintf(
            "¡Listo! (%d %s empaquetada%s en ZIP) — guardado en: %s",
            n_items,
            if (n_items == 1) "imagen" else "imágenes",
            if (n_items == 1) "" else "s",
            dest_path
          )

        } else {
          pdf_path <- file.path(work_dir, paste0(label, "-", file_suffix, ".pdf"))
          pdf_pages <- magick::image_blank(1, 1)

          for (i in seq_along(items)) {
            incProgress(
              0.05 + 0.85 * (i / n_items),
              detail = sprintf("Descargando y procesando página %d de %d...", i, n_items)
            )
            raw_bytes <- download_image_bytes(items[[i]]$url)
            img_obj <- magick::image_read(raw_bytes)
            if (i == 1L) {
              pdf_pages <- img_obj
            } else {
              pdf_pages <- c(pdf_pages, img_obj)
            }
          }

          incProgress(0.92, detail = "Generando archivo PDF...")
          magick::image_write(pdf_pages, path = pdf_path, format = "pdf")

          incProgress(0.97, detail = "Guardando en la carpeta seleccionada...")
          dest_path <- file.path(target_dir, basename(pdf_path))
          file.copy(pdf_path, dest_path, overwrite = TRUE)

          incProgress(1.0, detail = "¡Completado!")
          job_rv$status_type <- "success"
          job_rv$message <- sprintf(
            "¡Listo! (%d %s compilada%s en PDF) — guardado en: %s",
            n_items,
            if (n_items == 1) "página" else "páginas",
            if (n_items == 1) "" else "s",
            dest_path
          )
        }
      }, error = function(e) {
        job_rv$status_type <- "error"
        job_rv$message <- paste("Error:", clean_error_msg(conditionMessage(e)))
      })
    })
  })

  output$status_ui <- renderUI({
    req(job_rv$message)

    cls <- switch(
      job_rv$status_type %||% "info",
      "success" = "alert alert-success",
      "error" = "alert alert-danger",
      "alert alert-info"
    )

    close_btn <- actionLink(
      inputId = "close_status_msg",
      label = HTML("&times;"),
      style = "float: right; font-size: 1.5rem; font-weight: bold; line-height: 1; text-decoration: none; color: inherit;"
    )

    div(
      class = cls,
      close_btn,
      div(style = "padding-right: 25px;", job_rv$message)
    )
  })
}

shinyApp(ui = ui, server = server)