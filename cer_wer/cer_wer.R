paquetes <- c("shiny", "bslib")
nuevos <- paquetes[!(paquetes %in% installed.packages()[, "Package"])]
if (length(nuevos)) install.packages(nuevos)

library(shiny)
library(bslib)

APP_VERSION <- "1.0.0"

# ============================================================
# FUNCIONES AUXILIARES (MÉTRICAS CER / WER Y TABLA DE INFORME)
# ============================================================
calc_metrics <- function(gt, hyp, ignore_case = FALSE, ignore_ws = FALSE) {
  norm <- function(s) {
    s <- gsub("\r\n?", "\n", as.character(s))
    if (ignore_ws) s <- trimws(gsub("[ \t]+", " ", s))
    if (ignore_case) s <- tolower(s)
    s
  }
  gt_n <- norm(gt)
  hyp_n <- norm(hyp)

  # 1. CER (Character Error Rate) y desglose de operaciones Levenshtein
  n_chars <- nchar(gt_n)
  n_chars_hyp <- nchar(hyp_n)
  if (n_chars == 0) {
    cer <- if (n_chars_hyp == 0) 0 else 100
    char_dist <- n_chars_hyp
    ins_c <- n_chars_hyp; del_c <- 0; sub_c <- 0
  } else {
    d_char <- adist(gt_n, hyp_n, counts = TRUE)
    char_dist <- as.numeric(d_char)
    cnt <- attr(d_char, "counts")
    ins_c <- as.integer(cnt[, , "ins"])
    del_c <- as.integer(cnt[, , "del"])
    sub_c <- as.integer(cnt[, , "sub"])
    cer <- round((char_dist / n_chars) * 100, 2)
  }

  # 2. WER (Word Error Rate)
  gt_words <- unlist(strsplit(gt_n, "\\s+"))
  gt_words <- gt_words[gt_words != ""]
  hyp_words <- unlist(strsplit(hyp_n, "\\s+"))
  hyp_words <- hyp_words[hyp_words != ""]

  n_words <- length(gt_words)
  n_words_hyp <- length(hyp_words)
  if (n_words == 0) {
    wer <- if (n_words_hyp == 0) 0 else 100
    word_dist <- n_words_hyp
  } else {
    vocab <- unique(c(gt_words, hyp_words))
    gt_int <- intToUtf8(match(gt_words, vocab))
    hyp_int <- intToUtf8(match(hyp_words, vocab))
    word_dist <- as.numeric(adist(gt_int, hyp_int))
    wer <- round((word_dist / n_words) * 100, 2)
  }

  # 3. Recuento de líneas
  gt_lines <- unlist(strsplit(gt_n, "\n", fixed = TRUE))
  hyp_lines <- unlist(strsplit(hyp_n, "\n", fixed = TRUE))

  list(
    cer = cer,
    acc_char = max(0, round(100 - cer, 2)),
    wer = wer,
    acc_word = max(0, round(100 - wer, 2)),
    char_dist = char_dist,
    ins_c = ins_c,
    del_c = del_c,
    sub_c = sub_c,
    n_chars = n_chars,
    n_chars_hyp = n_chars_hyp,
    word_dist = word_dist,
    n_words = n_words,
    n_words_hyp = n_words_hyp,
    n_lines_gt = length(gt_lines),
    n_lines_hyp = length(hyp_lines)
  )
}

# ============================================================
# ESTILOS CSS Y MOTOR JAVASCRIPT (ADAPTADOS DE diff.txt Y diff.js)
# ============================================================
diff_css <- "
  :root {
    --panel: #ffffff; --ink: #241d14; --soft: #857b68;
    --line: #dfd7ca; --accent: #325d88;
    --del-bg: #f9eae7; --del-strong: #f0c2b8; --del-ink: #8a2f22;
    --ins-bg: #e7f3e9; --ins-strong: #b7dfbe; --ins-ink: #2c6f3a;
  }
  .diff-box {
    border: 1px solid var(--line); border-radius: 6px; background: var(--panel);
    font: 13.5px/1.6 ui-monospace, SFMono-Regular, Menlo, Consolas, monospace;
    overflow: auto; max-height: 62vh;
  }
  .row-diff { display: grid; grid-template-columns: 44px 1fr; align-items: stretch; border-bottom: 1px solid #f2efe9; }
  .row-diff.side { grid-template-columns: 44px 1fr 44px 1fr; }
  .gut {
    padding: 2px 6px; text-align: right; color: var(--soft); background: #f8f5f0;
    border-right: 1px solid var(--line); user-select: none; font-size: 12px;
  }
  .cell { padding: 2px 10px; white-space: pre-wrap; word-break: break-word; }
  .cell.empty { background: repeating-linear-gradient(45deg, transparent, transparent 6px, #eee 6px, #eee 7px); }
  .del .cell.text { background: var(--del-bg); }
  .ins .cell.text { background: var(--ins-bg); }
  .row-diff.uni .cell.text::before { content: attr(data-mark); display: inline-block; width: 1.4em; color: var(--soft); font-weight: bold; }
  ins { background: var(--ins-strong); color: var(--ins-ink); text-decoration: none; border-radius: 2px; font-weight: 700; padding: 0 1px; }
  del { background: var(--del-strong); color: var(--del-ink); text-decoration: line-through; border-radius: 2px; font-weight: 700; padding: 0 1px; }
  .skip { padding: 4px 12px; color: var(--soft); text-align: center; background: #f8f5f0; font-size: 12px; }
  .metric-card { background: #f8f5f0; border: 1px solid var(--line); border-radius: 6px; padding: 10px 12px; text-align: center; }
  .metric-val { font-size: 21px; font-weight: 700; color: #325d88; }
  .metric-lbl { font-size: 11px; text-transform: uppercase; color: #6c757d; font-weight: 600; }
"

diff_js <- "
const LCS_CAP = 4000000;
function toLines(text) { return String(text == null ? '' : text).replace(/\\r\\n?/g, '\\n').split('\\n'); }

function diffLines(aText, bText, opts) {
  opts = opts || {};
  const A = toLines(aText), B = toLines(bText);
  const norm = s => {
    let t = s;
    if (opts.ignoreWhitespace) t = t.replace(/\\s+/g, ' ').trim();
    if (opts.ignoreCase) t = t.toLowerCase();
    return t;
  };
  const ka = A.map(norm), kb = B.map(norm);
  const ops = [];
  let ai = 0, bi = 0, aEnd = A.length, bEnd = B.length;
  while (ai < aEnd && bi < bEnd && ka[ai] === kb[bi]) {
    ops.push({ type: 'eq', a: ai + 1, b: bi + 1, text: A[ai] }); ai++; bi++;
  }
  const tail = [];
  while (aEnd > ai && bEnd > bi && ka[aEnd - 1] === kb[bEnd - 1]) {
    aEnd--; bEnd--; tail.push({ type: 'eq', a: aEnd + 1, b: bEnd + 1, text: A[aEnd] });
  }
  tail.reverse();
  lcsOps(ka.slice(ai, aEnd), kb.slice(bi, bEnd), A, B, ai, bi, ops);
  return ops.concat(tail);
}

function lcsOps(midA, midB, A, B, offA, offB, ops) {
  const n = midA.length, m = midB.length;
  if (n === 0 && m === 0) return;
  if (n === 0) { for (let j = 0; j < m; j++) ops.push({ type: 'ins', b: offB + j + 1, text: B[offB + j] }); return; }
  if (m === 0) { for (let i = 0; i < n; i++) ops.push({ type: 'del', a: offA + i + 1, text: A[offA + i] }); return; }
  if (n * m > LCS_CAP) {
    for (let i = 0; i < n; i++) ops.push({ type: 'del', a: offA + i + 1, text: A[offA + i] });
    for (let j = 0; j < m; j++) ops.push({ type: 'ins', b: offB + j + 1, text: B[offB + j] });
    return;
  }
  const dp = new Array(n + 1);
  for (let i = 0; i <= n; i++) dp[i] = new Int32Array(m + 1);
  for (let i = n - 1; i >= 0; i--)
    for (let j = m - 1; j >= 0; j--)
      dp[i][j] = midA[i] === midB[j] ? dp[i + 1][j + 1] + 1 : Math.max(dp[i + 1][j], dp[i][j + 1]);
  let i = 0, j = 0;
  while (i < n && j < m) {
    if (midA[i] === midB[j]) { ops.push({ type: 'eq', a: offA + i + 1, b: offB + j + 1, text: A[offA + i] }); i++; j++; }
    else if (dp[i + 1][j] >= dp[i][j + 1]) { ops.push({ type: 'del', a: offA + i + 1, text: A[offA + i] }); i++; }
    else { ops.push({ type: 'ins', b: offB + j + 1, text: B[offB + j] }); j++; }
  }
  while (i < n) { ops.push({ type: 'del', a: offA + i + 1, text: A[offA + i] }); i++; }
  while (j < m) { ops.push({ type: 'ins', b: offB + j + 1, text: B[offB + j] }); j++; }
}

function diffChars(aLine, bLine, opts) {
  opts = opts || {};
  const split = s => Array.from(String(s));
  const A = split(aLine), B = split(bLine);
  const norm = c => opts.ignoreCase ? c.toLowerCase() : c;
  const kA = A.map(norm), kB = B.map(norm);
  const n = A.length, m = B.length;
  const out = [];
  if (n * m > LCS_CAP) {
    if (aLine) out.push({ type: 'del', text: aLine });
    if (bLine) out.push({ type: 'ins', text: bLine });
    return out;
  }
  const dp = [];
  for (let i = 0; i <= n; i++) dp[i] = new Int32Array(m + 1);
  for (let i = n - 1; i >= 0; i--)
    for (let j = m - 1; j >= 0; j--)
      dp[i][j] = kA[i] === kB[j] ? dp[i + 1][j + 1] + 1 : Math.max(dp[i + 1][j], dp[i][j + 1]);
  let i = 0, j = 0;
  const push = (type, text) => {
    const last = out[out.length - 1];
    if (last && last.type === type) last.text += text; else out.push({ type, text });
  };
  while (i < n && j < m) {
    if (kA[i] === kB[j]) { push('eq', A[i]); i++; j++; }
    else if (dp[i + 1][j] >= dp[i][j + 1]) { push('del', A[i]); i++; }
    else { push('ins', B[j]); j++; }
  }
  while (i < n) { push('del', A[i]); i++; }
  while (j < m) { push('ins', B[j]); j++; }
  return out;
}

const esc = s => String(s).replace(/&/g,'&amp;').replace(/</g,'&lt;').replace(/>/g,'&gt;');

function charHtml(a, b, which, opts) {
  const parts = diffChars(a, b, opts);
  return parts.map(p => {
    const t = esc(p.text);
    if (p.type === 'eq') return t;
    if (p.type === 'del') return which === 'a' ? `<del>${t}</del>` : '';
    return which === 'b' ? `<ins>${t}</ins>` : '';
  }).join('');
}

function buildRows(ops) {
  const rows = [];
  let i = 0;
  while (i < ops.length) {
    const o = ops[i];
    if (o.type === 'eq') { rows.push({type:'eq', a:o.text, b:o.text, aNo:o.a, bNo:o.b}); i++; continue; }
    const dels = [], inss = [];
    while (i < ops.length && ops[i].type === 'del') { dels.push(ops[i]); i++; }
    while (i < ops.length && ops[i].type === 'ins') { inss.push(ops[i]); i++; }
    const n = Math.max(dels.length, inss.length);
    for (let k = 0; k < n; k++) {
      const d = dels[k], s = inss[k];
      if (d && s) rows.push({type:'chg', a:d.text, b:s.text, aNo:d.a, bNo:s.b});
      else if (d) rows.push({type:'del', a:d.text, b:null, aNo:d.a, bNo:null});
      else rows.push({type:'ins', a:null, b:s.text, aNo:null, bNo:s.b});
    }
  }
  return rows;
}

function uniRow(mark, aNo, bNo, text, cls) {
  return `<div class='row-diff uni ${cls}'><div class='gut'>${aNo||bNo||''}</div>`
    + `<div class='cell text ${cls}' data-mark='${mark}'>${text}</div></div>`;
}

Shiny.addCustomMessageHandler('renderDiff', function(msg) {
  const opts = { ignoreWhitespace: msg.ws, ignoreCase: msg.icase };
  const ops = diffLines(msg.a, msg.b, opts);
  const rows = buildRows(ops);
  const side = msg.view === 'side';
  let html = '', skipping = 0;
  const flushSkip = () => {
    if (skipping) {
      html += `<div class='skip'>··· ${skipping} línea${skipping===1?'':'s'} igual${skipping===1?'':'es'} / identical line${skipping===1?'':'s'} ···</div>`;
      skipping = 0;
    }
  };
  for (const r of rows) {
    if (msg.only && r.type === 'eq') { skipping++; continue; }
    flushSkip();
    if (side) {
      const aTxt = r.type === 'chg' ? charHtml(r.a, r.b, 'a', opts) : (r.a==null ? '' : esc(r.a));
      const bTxt = r.type === 'chg' ? charHtml(r.a, r.b, 'b', opts) : (r.b==null ? '' : esc(r.b));
      const aCls = r.type==='del'||r.type==='chg' ? 'del' : '';
      const bCls = r.type==='ins'||r.type==='chg' ? 'ins' : '';
      html += `<div class='row-diff side ${r.type}'>`
        + `<div class='gut a'>${r.aNo??''}</div>`
        + `<div class='cell a ${r.a==null?'empty':'text'} ${aCls}'>${aTxt}</div>`
        + `<div class='gut b'>${r.bNo??''}</div>`
        + `<div class='cell b ${r.b==null?'empty':'text'} ${bCls}'>${bTxt}</div>`
        + `</div>`;
    } else {
      if (r.type === 'eq') html += uniRow(' ', r.aNo, r.bNo, esc(r.a), '');
      else if (r.type === 'chg') {
        html += uniRow('−', r.aNo, '', charHtml(r.a, r.b, 'a', opts), 'del');
        html += uniRow('+', '', r.bNo, charHtml(r.a, r.b, 'b', opts), 'ins');
      } else if (r.type === 'del') html += uniRow('−', r.aNo, '', esc(r.a), 'del');
      else html += uniRow('+', '', r.bNo, esc(r.b), 'ins');
    }
  }
  flushSkip();
  const finalHtml = html || '<div class=\"p-3 text-center text-muted\">✓ No hay diferencias / No differences found.</div>';
  const el = document.getElementById('diff_output');
  if (el) el.innerHTML = finalHtml;
  Shiny.setInputValue('rendered_diff_html', finalHtml);
});
"

EX_GT <- paste(
  "Hoy hemos comido en el restaurante de la esquina.",
  "La transcripción del manuscrito antiguo requiere mucha precisión.",
  "El modelo número 1 reconoce bien los nombres propios como Darío.",
  sep = "\n"
)
EX_IA <- paste(
  "Hoy hemos comida en el restaurante de la esquina.",
  "La transcripcion del manuscrito antiguo requiere mucha presición.",
  "El modelo numero uno reconoce bien los nombres propios como Dario.",
  sep = "\n"
)

# ============================================================
# INTERFAZ DE USUARIO
# ============================================================
ui <- shiny::navbarPage(
  theme = bslib::bs_theme(
    version = 5,
    bootswatch = "sandstone"
  ),
  title = shiny::tagList(
    shiny::tags$img(
      src = "https://oldspanishtextualarchive.org/css/hsms.png",
      height = "80px",
      style = "margin-right: 15px; margin-top: -5px;"
    ),
    "HSMS analizador CER-WER"
  ),
  header = shiny::tags$head(
    shiny::tags$style(shiny::HTML(diff_css)),
    shiny::tags$script(shiny::HTML(diff_js))
  ),

  # ==========================================================
  # PESTAÑA DE PROCESAMIENTO / COMPARACIÓN
  # ==========================================================
  shiny::tabPanel(
    "Procesamiento / Processing",
    shiny::sidebarLayout(
      shiny::sidebarPanel(
        shiny::fileInput(
          inputId = "fileA",
          label = "1. Referencia (Ground Truth) / Reference file (A)",
          accept = c(".txt", "text/plain")
        ),
        shiny::fileInput(
          inputId = "fileB",
          label = "2. Transcripción IA / AI Transcription file (B)",
          accept = c(".txt", "text/plain")
        ),
        shiny::helpText(
          shiny::HTML(
            paste0(
              "Los ficheros deben ser texto plano codificado en UTF-8.",
              "<br/>",
              "Files must be UTF-8 plain text."
            )
          )
        ),
        shiny::hr(),
        shiny::tags$p(shiny::tags$strong("Opciones / Options:")),
        shiny::radioButtons(
          inputId = "view",
          label = "Vista / View:",
          choices = c(
            "Lado a lado / Side by side" = "side",
            "Unificado / Unified" = "uni"
          ),
          selected = "side"
        ),
        shiny::checkboxInput(
          inputId = "ws",
          label = "Ignorar espacios extra / Ignore extra whitespace",
          value = FALSE
        ),
        shiny::checkboxInput(
          inputId = "icase",
          label = "Ignorar mayúsculas / Ignore case (Aa)",
          value = FALSE
        ),
        shiny::checkboxInput(
          inputId = "only",
          label = "Solo cambios / Changes only",
          value = FALSE
        ),
        shiny::div(
          class = "d-flex gap-2 flex-wrap mb-2",
          shiny::actionButton("swap", "⇄ Intercambiar / Swap", class = "btn-sm btn-secondary"),
          shiny::actionButton("example", "Ejemplo / Example", class = "btn-sm btn-outline-secondary"),
          shiny::actionButton("clear", "Limpiar / Clear", class = "btn-sm btn-outline-danger")
        ),
        shiny::hr(),
        shiny::downloadButton(
          outputId = "download",
          label = "Descargar resultado / Download result (HTML)",
          class = "btn-primary w-100"
        ),
        shiny::hr(),
        shiny::tags$p(
          shiny::tags$strong("Proceso / Process:")
        ),
        shiny::tags$ol(
          shiny::tags$li("Lectura y validación de los ficheros UTF-8 (Ground Truth e Hipótesis IA)."),
          shiny::tags$li("Alineación de líneas mediante Subsecuencia Común Más Larga (LCS)."),
          shiny::tags$li("Comparación carácter por carácter dentro de cada línea modificada."),
          shiny::tags$li("Cálculo de tasas de error CER (Character Error Rate) y WER (Word Error Rate).")
        )
      ),
      shiny::mainPanel(
        shiny::uiOutput("summary"),
        shiny::tabsetPanel(
          shiny::tabPanel(
            "Resultado / Result",
            shiny::br(),
            shiny::div(id = "diff_output", class = "diff-box")
          ),
          shiny::tabPanel(
            "Textos / Input Texts",
            shiny::br(),
            shiny::fluidRow(
              shiny::column(
                width = 6,
                shiny::tags$strong("Referencia (Ground Truth - A):"),
                shiny::textAreaInput("srcA", label = NULL, value = EX_GT, rows = 14, width = "100%")
              ),
              shiny::column(
                width = 6,
                shiny::tags$strong("Transcripción IA / AI Transcription (B):"),
                shiny::textAreaInput("srcB", label = NULL, value = EX_IA, rows = 14, width = "100%")
              )
            )
          ),
          shiny::tabPanel(
            "Informe / Report",
            shiny::br(),
            shiny::tableOutput("report")
          )
        )
      )
    )
  ),

  # ==========================================================
  # PESTAÑA ACERCA DE
  # ==========================================================
  shiny::tabPanel(
    "Acerca de / About",
    shiny::fluidPage(
      shiny::br(),
      shiny::h2("HSMS Transcription Comparator"),
      shiny::p(
        paste("Versión / Version:", APP_VERSION)
      ),
      shiny::hr(),

      shiny::h3("Authors"),
      shiny::p(
        shiny::HTML(
          "Francisco Gago Jover, College of the Holy Cross / Hispanic Seminary of Medieval Studies"
        )
      ),

      shiny::h3("Descripción / Description"),
      shiny::p(
        paste(
          "Esta aplicación compara transcripciones generadas con ayuda de",
          "Inteligencia Artificial frente a un texto de referencia (Ground Truth),",
          "resaltando las diferencias carácter por carácter y calculando métricas",
          "de evaluación (CER y WER)."
        )
      ),
      shiny::p(
        paste(
          "This application compares AI-assisted transcriptions against a",
          "reference text (Ground Truth), highlighting character-by-character",
          "differences and computing evaluation metrics (CER and WER)."
        )
      ),
      shiny::hr(),
      shiny::h3("Funcionamiento / How it works"),
      shiny::tags$ul(
        shiny::tags$li(
          paste(
            "Carga y valida dos ficheros de texto codificados en UTF-8",
            "(o permite editarlos directamente en la pestaña 'Textos')."
          )
        ),
        shiny::tags$li(
          paste(
            "Alinea las líneas mediante el algoritmo LCS (Longest Common Subsequence)",
            "y compara carácter por carácter las líneas modificadas."
          )
        ),
        shiny::tags$li(
          paste(
            "Calcula la distancia de edición de Levenshtein, el CER (Character Error Rate)",
            "y el WER (Word Error Rate)."
          )
        ),
        shiny::tags$li(
          paste(
            "Genera un informe descargable en formato HTML autónomo",
            "con el resaltado visual de inserciones y borrados."
          )
        )
      ),
      shiny::tags$ul(
        shiny::tags$li(
          "Uploads and validates two UTF-8 plain-text files (or allows direct editing in the 'Input Texts' tab)."
        ),
        shiny::tags$li(
          paste(
            "Aligns lines using the LCS (Longest Common Subsequence) algorithm",
            "and performs character-by-character comparison on modified lines."
          )
        ),
        shiny::tags$li(
          paste(
            "Computes Levenshtein edit distance, CER (Character Error Rate),",
            "and WER (Word Error Rate)."
          )
        ),
        shiny::tags$li(
          paste(
            "Generates a standalone downloadable HTML report",
            "with visual highlighting of insertions and deletions."
          )
        )
      ),
      shiny::hr(),
      shiny::h3("Codificación / Encoding"),
      shiny::p(
        paste(
          "Los ficheros de entrada deben estar codificados en UTF-8.",
          "El informe resultante también se genera en UTF-8."
        )
      ),
      shiny::p(
        paste(
          "Input files must use UTF-8 encoding.",
          "The resulting report is also generated in UTF-8."
        )
      ),
      shiny::hr(),
      shiny::h3("Agradecimientos / Acknowledgments"),
      shiny::p(
        "Esta aplicación se ha inspirado en los siguientes proyectos / This application was inspired by the following projects:"
      ),
      shiny::tags$ol(
        shiny::tags$li(
          shiny::tags$a(
            href = "https://vibe-cer-simulator.vercel.app/",
            target = "_blank",
            rel = "noopener noreferrer",
            "CER Simulator"
          ),
          shiny::HTML(
            paste(
              " — Un simulador de CER / A CER simulator.",
              "Created with AI by Jan Odstrčilík as part of the DH Vibe Coding Advent Calendar,",
              "DigiLab of the Institute for Medieval Research, Austrian Academy of Sciences, 2025."
            )
          )
        ),
        shiny::tags$li(
          shiny::tags$a(
            href = "https://diff.wordkers.com/",
            target = "_blank",
            rel = "noopener noreferrer",
            "diff · comparador de textos"
          ),
          shiny::HTML(
            paste0(
              " — Una herramienta para comparar dos textos, lado a lado o unificado, con las diferencias marcadas",
              " / A tool for comparing two texts, side-by-side or unified, with marked differences, ",
              "creado por / created by ",
              "<a href='https://wordkers.com/' target='_blank' rel='noopener noreferrer'>Wordkers</a> ",
              "(Karb and Sil) bajo licencia / under license ",
              "<a href='https://creativecommons.org/licenses/by/4.0/' target='_blank' rel='noopener noreferrer'>CC BY 4.0</a>."
            )
          )
        )
      ),
      shiny::hr(),
      shiny::h3("Licencia / License"),
      shiny::p(
        "This work is licensed under a Creative Commons Attribution-NonCommercial-ShareAlike 4.0 International License."
      ),

      shiny::hr(),
      shiny::h3("Proyecto / Project"),
      shiny::p(
        shiny::tags$a(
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
# SERVIDOR
# ============================================================
server <- function(input, output, session) {

  shiny::observeEvent(input$fileA, {
    shiny::req(input$fileA)
    txt <- paste(readLines(input$fileA$datapath, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    shiny::updateTextAreaInput(session, "srcA", value = txt)
  })

  shiny::observeEvent(input$fileB, {
    shiny::req(input$fileB)
    txt <- paste(readLines(input$fileB$datapath, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    shiny::updateTextAreaInput(session, "srcB", value = txt)
  })

  shiny::observeEvent(input$swap, {
    a <- input$srcA
    shiny::updateTextAreaInput(session, "srcA", value = input$srcB)
    shiny::updateTextAreaInput(session, "srcB", value = a)
  })

  shiny::observeEvent(input$example, {
    shiny::updateTextAreaInput(session, "srcA", value = EX_GT)
    shiny::updateTextAreaInput(session, "srcB", value = EX_IA)
  })

  shiny::observeEvent(input$clear, {
    shiny::updateTextAreaInput(session, "srcA", value = "")
    shiny::updateTextAreaInput(session, "srcB", value = "")
  })

  shiny::observe({
    session$sendCustomMessage("renderDiff", list(
      a = input$srcA,
      b = input$srcB,
      view = input$view,
      ws = input$ws,
      icase = input$icase,
      only = input$only
    ))
  })

  metrics_data <- shiny::reactive({
    calc_metrics(input$srcA, input$srcB, input$icase, input$ws)
  })

  output$summary <- shiny::renderUI({
    m <- metrics_data()
    shiny::div(
      class = "row g-2 mb-3",
      shiny::div(
        class = "col-6 col-md-3",
        shiny::div(
          class = "metric-card",
          shiny::div(class = "metric-val", paste0(m$cer, "%")),
          shiny::div(class = "metric-lbl", "CER (Character Error Rate)")
        )
      ),
      shiny::div(
        class = "col-6 col-md-3",
        shiny::div(
          class = "metric-card",
          shiny::div(class = "metric-val", paste0(m$wer, "%")),
          shiny::div(class = "metric-lbl", "WER (Word Error Rate)")
        )
      ),
      shiny::div(
        class = "col-6 col-md-3",
        shiny::div(
          class = "metric-card",
          shiny::div(class = "metric-val", m$char_dist),
          shiny::div(class = "metric-lbl", "Ediciones / Char Edits")
        )
      ),
      shiny::div(
        class = "col-6 col-md-3",
        shiny::div(
          class = "metric-card",
          shiny::div(class = "metric-val", paste0(m$acc_char, "%")),
          shiny::div(class = "metric-lbl", "Precisión / Char Accuracy")
        )
      )
    )
  })

  output$report <- shiny::renderTable({
    m <- metrics_data()
    data.frame(
      "Métrica / Metric" = c(
        "Caracteres en Referencia (Ground Truth) / Reference Characters",
        "Caracteres en Transcripción IA / AI Transcription Characters",
        "Distancia de Levenshtein (Caracteres) / Character Edit Distance",
        "  - Sustituciones / Substitutions",
        "  - Inserciones / Insertions",
        "  - Borrados / Deletions",
        "CER (Character Error Rate)",
        "Precisión de caracteres / Character Accuracy",
        "Palabras en Referencia / Reference Words",
        "Palabras en Transcripción IA / AI Transcription Words",
        "Distancia de Levenshtein (Palabras) / Word Edit Distance",
        "WER (Word Error Rate)",
        "Líneas (Referencia / IA) / Lines (Reference / AI)"
      ),
      "Valor / Value" = c(
        as.character(m$n_chars),
        as.character(m$n_chars_hyp),
        as.character(m$char_dist),
        as.character(m$sub_c),
        as.character(m$ins_c),
        as.character(m$del_c),
        paste0(m$cer, "%"),
        paste0(m$acc_char, "%"),
        as.character(m$n_words),
        as.character(m$n_words_hyp),
        as.character(m$word_dist),
        paste0(m$wer, "%"),
        paste0(m$n_lines_gt, " / ", m$n_lines_hyp)
      ),
      check.names = FALSE
    )
  }, striped = TRUE, bordered = TRUE, hover = TRUE, width = "100%")

  output$download <- shiny::downloadHandler(
    filename = function() {
      paste0("comparacion_hsms_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".html")
    },
    content = function(file) {
      m <- metrics_data()
      diff_html <- input$rendered_diff_html
      if (is.null(diff_html)) diff_html <- ""

      doc <- paste0(
        "<!doctype html><html lang='es'><head><meta charset='utf-8'>",
        "<title>HSMS Transcription Comparison Report</title>",
        "<style>",
        "body{font:13.5px/1.6 system-ui,-apple-system,sans-serif;margin:24px;color:#241d14}",
        "h2{margin-bottom:4px} .meta{color:#666;margin-bottom:16px;font-size:13px}",
        diff_css,
        ".diff-box{max-height:none;overflow:visible}",
        "</style></head><body>",
        "<h2>HSMS Transcription Comparator - Informe / Report</h2>",
        "<div class='meta'>",
        "<b>CER:</b> ", m$cer, "% &nbsp;|&nbsp; ",
        "<b>WER:</b> ", m$wer, "% &nbsp;|&nbsp; ",
        "<b>Ediciones (S/I/D):</b> ", m$char_dist, " (", m$sub_c, "/", m$ins_c, "/", m$del_c, ") &nbsp;|&nbsp; ",
        "<b>Precisión caracteres:</b> ", m$acc_char, "%",
        "</div>",
        "<div class='diff-box'>", diff_html, "</div>",
        "</body></html>"
      )
      writeLines(doc, con = file, useBytes = TRUE)
    }
  )
}

shiny::shinyApp(ui = ui, server = server)