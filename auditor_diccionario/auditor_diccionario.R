paquetes <- c("shiny", "bslib", "htmltools", "stringi", "stringdist", "dplyr", "readr")
nuevos <- paquetes[!(paquetes %in% installed.packages()[, "Package"])]
if (length(nuevos)) install.packages(nuevos)

library(shiny)
library(bslib)
library(htmltools)
library(stringi)
library(stringdist)
library(dplyr)
library(readr)

APP_VERSION <- "2.6.0"

# Aumentar límite de subida a 50 MB para ficheros grandes como diccionario.txt (8,6 MB)
options(shiny.maxRequestSize = 50 * 1024^2)

# Expresión regular de caracteres NO permitidos
PATRON_CHARS_NO_PERMITIDOS <- paste0(
  "[^",
  "\\p{L}\\p{M}0-9",
  "_+",
  "\\u002E\\u002F\\u0026\\u214B\\uFF06",
  "\\x{1F670}\\x{1F671}\\x{1F672}\\x{1F673}\\x{1F675}",
  " \\t\\r\\n",
  "]"
)

# Función para eliminar tildes/diéresis en vocales (permite formas acentuadas y sin acentuar
# en sustantivos, adjetivos y verbos sin alterar la 'ñ' ni la 'ç')
quitar_acentos <- function(x) {
  chartr("áéíóúüÁÉÍÓÚÜ", "aeiouuAEIOUU", x)
}

# ============================================================
# 1. EXPRESIONES REGULARES DE SUSTANTIVOS Y ADJETIVOS (sufijos.txt)
#    - Soportan formas acentuadas y sin acentuar (tras quitar_acentos)
#    - Cualquier 'i' en la terminación puede aparecer como 'i', 'j' o 'y'
# ============================================================

# Adjetivos (AQ)
REGEX_AQ0FS0 <- "a$"
REGEX_AQ0FP0 <- "as$"
REGEX_AQ0MS0 <- "(o|or|an|[ijy]n|on|un|es)$"
REGEX_AQ0MP0 <- "(os|ores|anes|[ijy]nes|ones|unes|eses)$"

# Sustantivos Femeninos (NCFS000 / NCFP000)
REGEX_NCFS000 <- "([aeijyu]|[ijy]on|dad|tad|tud|dat|tat|tut|[lrnzçdt]|[ijy]s|tos|mano|nao|pro|seo)$"
REGEX_NCFS000_PLURAL_ERR <- "(as|os|[ijy]ones|dades|tades|tudes|dates|tates|tutes|ces|zes|çes|les|res|nes)$"
REGEX_NCFP000 <- "(as|es|[ijy]s|manos|naos)$"

# Sustantivos Masculinos (NCMS000 / NCMP000)
REGEX_NCMS000 <- "([oeijyu]|[lrnzçdtjxs]|ma|ta|[ijy]sta|d[ijy]a|profeta|proffeta|propheta|patr[ijy]arca|papa|monarca|planeta|cometa|poeta)$"
REGEX_NCMS000_ERR <- "(os|as|ores|ones|m[ijy]entos|am[ijy]entos|[cçsx][ijy]on|dad|tad|tud|dat|tat|tut|umbre)$"
REGEX_NCMP000 <- "(os|es|[ouijy]s|mas|tas|[ijy]stas|d[ijy]as|profetas|proffetas|prophetas|patr[ijy]arcas|papas|monarcas|planetas|cometas|poetas)$"

# ============================================================
# 2. TABLA DE TERMINACIONES VERBALES POR CONJUGACIÓN (verbosEAGLES.txt)
#    - Soporta VM, VA y VS (se normaliza ^V[MAS] -> VM)
#    - Soporta formas con tilde y sin tilde
#    - Cualquier 'i' en la terminación puede ser 'i', 'j' o 'y' ([ijy])
#    - Imperfecto de indicativo (V*II...) de 1ª conj. con 'b', 'u' o 'v' (a[buv]a...)
#    - Imperativo 2ª pl. (V*M02P0) terminado en 'd' o 't' (-ad/-at, -ed/-et, -id/-it)
#    - Imperfecto de subjuntivo (V*SI...) con '-s-' o '-ss-'
# ============================================================

TABLA_VERBOS_EAGLES <- data.frame(
  tag_vm = c(
    "VMG0000",
    "VMIC1P0", "VMIC1S0", "VMIC2P0", "VMIC2S0", "VMIC3P0", "VMIC3S0",
    "VMIF1P0", "VMIF1S0", "VMIF2P0", "VMIF2S0", "VMIF3P0", "VMIF3S0",
    "VMII1P0", "VMII1S0", "VMII2P0", "VMII2S0", "VMII3P0", "VMII3S0",
    "VMIP1P0", "VMIP1S0", "VMIP2P0", "VMIP2S0", "VMIP3P0", "VMIP3S0",
    "VMIS1P0", "VMIS1S0", "VMIS2P0", "VMIS2S0", "VMIS3P0", "VMIS3S0",
    "VMM01P0", "VMM02P0", "VMM02S0", "VMM03P0", "VMM03S0",
    "VMN0000",
    "VMP00PF", "VMP00PM", "VMP00SF", "VMP00SM",
    "VMPP0PC", "VMPP0SC",
    "VMPS0PF", "VMPS0PM", "VMPS0SF", "VMPS0SM",
    "VMSF1P0", "VMSF1S0", "VMSF2P0", "VMSF2S0", "VMSF3P0", "VMSF3S0",
    "VMSI1P0", "VMSI1S0", "VMSI2P0", "VMSI2S0", "VMSI3P0", "VMSI3S0",
    "VMSP1P0", "VMSP1S0", "VMSP2P0", "VMSP2S0", "VMSP3P0", "VMSP3S0"
  ),
  regex_ar = c(
    "ando$",
    "ar[ijy]amos$", "ar[ijy]a$", "ar[ijy]a[ijy]s$", "ar[ijy]as$", "ar[ijy]an$", "ar[ijy]a$",
    "aremos$", "are$", "are[ijy]s$", "aras$", "aran$", "ara$",
    "a[buv]amos$", "a[buv]a$", "a[buv]a[ijy]s$", "a[buv]as$", "a[buv]an$", "a[buv]a$",
    "amos$", "o$", "a[ijy]s$", "as$", "an$", "a$",
    "amos$", "e$", "aste[ijy]s$", "aste$", "aron$", "o$",
    "emos$", "a[dt]$", "a$", "en$", "e$",
    "ar$",
    "adas$", "ados$", "ada$", "ado$",
    "antes$", "ante$",
    "adas$", "ados$", "ada$", "ado$",
    "aremos$", "are$", "are[ijy]s$", "ares$", "aren$", "are$",
    "(aramos|assemos|asemos)$", "(ara|asse|ase)$", "(ara[ijy]s|asse[ijy]s|ase[ijy]s)$",
    "(aras|asses|ases)$", "(aran|assen|asen)$", "(ara|asse|ase)$",
    "emos$", "e$", "e[ijy]s$", "es$", "en$", "e$"
  ),
  regex_er = c(
    "[ijy]endo$",
    "er[ijy]amos$", "er[ijy]a$", "er[ijy]a[ijy]s$", "er[ijy]as$", "er[ijy]an$", "er[ijy]a$",
    "eremos$", "ere$", "ere[ijy]s$", "eras$", "eran$", "era$",
    "[ijy]amos$", "[ijy]a$", "[ijy]a[ijy]s$", "[ijy]as$", "[ijy]an$", "[ijy]a$",
    "emos$", "o$", "e[ijy]s$", "es$", "en$", "e$",
    "[ijy]mos$", "[ijy]$", "[ijy]ste[ijy]s$", "[ijy]ste$", "[ijy]eron$", "[ijy]o$",
    "amos$", "e[dt]$", "e$", "an$", "a$",
    "er$",
    "[ijy]das$", "[ijy]dos$", "[ijy]da$", "[ijy]do$",
    "[ijy]entes$", "[ijy]ente$",
    "[ijy]das$", "[ijy]dos$", "[ijy]da$", "[ijy]do$",
    "[ijy]eremos$", "[ijy]ere$", "[ijy]ere[ijy]s$", "[ijy]eres$", "[ijy]eren$", "[ijy]ere$",
    "([ijy]eramos|[ijy]essemos|[ijy]esemos)$", "([ijy]era|[ijy]esse|[ijy]ese)$", "([ijy]era[ijy]s|[ijy]esse[ijy]s|[ijy]ese[ijy]s)$",
    "([ijy]eras|[ijy]esses|[ijy]eses)$", "([ijy]eran|[ijy]essen|[ijy]esen)$", "([ijy]era|[ijy]esse|[ijy]ese)$",
    "amos$", "a$", "a[ijy]s$", "as$", "an$", "a$"
  ),
  regex_ir = c(
    "[ijy]endo$",
    "[ijy]r[ijy]amos$", "[ijy]r[ijy]a$", "[ijy]r[ijy]a[ijy]s$", "[ijy]r[ijy]as$", "[ijy]r[ijy]an$", "[ijy]r[ijy]a$",
    "[ijy]remos$", "[ijy]re$", "[ijy]re[ijy]s$", "[ijy]ras$", "[ijy]ran$", "[ijy]ra$",
    "[ijy]amos$", "[ijy]a$", "[ijy]a[ijy]s$", "[ijy]as$", "[ijy]an$", "[ijy]a$",
    "[ijy]mos$", "o$", "[ijy]s$", "es$", "en$", "e$",
    "[ijy]mos$", "[ijy]$", "[ijy]ste[ijy]s$", "[ijy]ste$", "[ijy]eron$", "[ijy]o$",
    "amos$", "[ijy][dt]$", "e$", "an$", "a$",
    "[ijy]r$",
    "[ijy]das$", "[ijy]dos$", "[ijy]da$", "[ijy]do$",
    "[ijy]entes$", "[ijy]ente$",
    "[ijy]das$", "[ijy]dos$", "[ijy]da$", "[ijy]do$",
    "[ijy]eremos$", "[ijy]ere$", "[ijy]ere[ijy]s$", "[ijy]eres$", "[ijy]eren$", "[ijy]ere$",
    "([ijy]eramos|[ijy]essemos|[ijy]esemos)$", "([ijy]era|[ijy]esse|[ijy]ese)$", "([ijy]era[ijy]s|[ijy]esse[ijy]s|[ijy]ese[ijy]s)$",
    "([ijy]eras|[ijy]esses|[ijy]eses)$", "([ijy]eran|[ijy]essen|[ijy]esen)$", "([ijy]era|[ijy]esse|[ijy]ese)$",
    "amos$", "a$", "a[ijy]s$", "as$", "an$", "a$"
  ),
  desc_ar = c(
    "-ando",
    "-aríamos", "-aría", "-aríais", "-arías", "-arían", "-aría",
    "-aremos", "-aré", "-aréis", "-arás", "-arán", "-ará",
    "-ábamos/-áuamos/-ávamos", "-aba/-aua/-ava", "-abais/-auais/-avais", "-abas/-auas/-avas", "-aban/-auan/-avan", "-aba/-aua/-ava",
    "-amos", "-o", "-áis", "-as", "-an", "-a",
    "-amos", "-é", "-asteis", "-aste", "-aron", "-ó",
    "-emos", "-ad/-at", "-a", "-en", "-e",
    "-ar",
    "-adas", "-ados", "-ada", "-ado",
    "-antes", "-ante",
    "-adas", "-ados", "-ada", "-ado",
    "-áremos", "-are", "-areis", "-ares", "-aren", "-are",
    "-áramos/-ásemos/-ássemos", "-ara/-ase/-asse", "-arais/-aseis/-asseis",
    "-aras/-ases/-asses", "-aran/-asen/-assen", "-ara/-ase/-asse",
    "-emos", "-e", "-éis", "-es", "-en", "-e"
  ),
  desc_er = c(
    "-iendo",
    "-eríamos", "-ería", "-eríais", "-erías", "-erían", "-ería",
    "-eremos", "-eré", "-eréis", "-erás", "-erán", "-erá",
    "-íamos", "-ía", "-íais", "-ías", "-ían", "-ía",
    "-emos", "-o", "-éis", "-es", "-en", "-e",
    "-imos", "-í", "-isteis", "-iste", "-ieron", "-ió",
    "-amos", "-ed/-et", "-e", "-an", "-a",
    "-er",
    "-idas", "-idos", "-ida", "-ido",
    "-ientes", "-iente",
    "-idas", "-idos", "-ida", "-ido",
    "-iéremos", "-iere", "-iereis", "-ieres", "-ieren", "-iere",
    "-iéramos/-iésemos/-iéssemos", "-iera/-iese/-iesse", "-ierais/-ieseis/-iesseis",
    "-ieras/-ieses/-iesses", "-ieran/-iesen/-iessen", "-iera/-iese/-iesse",
    "-amos", "-a", "-áis", "-as", "-an", "-a"
  ),
  desc_ir = c(
    "-iendo",
    "-iríamos", "-iría", "-iríais", "-irías", "-irían", "-iría",
    "-iremos", "-iré", "-iréis", "-irás", "-irán", "-irá",
    "-íamos", "-ía", "-íais", "-ías", "-ían", "-ía",
    "-imos", "-o", "-ís", "-es", "-en", "-e",
    "-imos", "-í", "-isteis", "-iste", "-ieron", "-ió",
    "-amos", "-id/-it", "-e", "-an", "-a",
    "-ir",
    "-idas", "-idos", "-ida", "-ido",
    "-ientes", "-iente",
    "-idas", "-idos", "-ida", "-ido",
    "-iéremos", "-iere", "-iereis", "-ieres", "-ieren", "-iere",
    "-iéramos/-iésemos/-iéssemos", "-iera/-iese/-iesse", "-ierais/-ieseis/-iesseis",
    "-ieras/-ieses/-iesses", "-ieran/-iesen/-iessen", "-iera/-iese/-iesse",
    "-amos", "-a", "-áis", "-as", "-an", "-a"
  ),
  stringsAsFactors = FALSE
)

# Función vectorizada para auditar las terminaciones verbales según verbosEAGLES.txt
validar_terminaciones_verbales <- function(forma_sin_tilde, lema_sin_tilde, pos_vec) {
  n <- length(pos_vec)
  motivo_verbo <- rep(NA_character_, n)
  
  # Identificar etiquetas verbales simples que comienzan por VM, VA o VS
  es_verbo <- grepl("^V[MAS]", pos_vec) & !stri_detect_fixed(pos_vec, "+")
  if (!any(es_verbo)) return(motivo_verbo)
  
  # Convertir VA... y VS... a su equivalente VM... para cruzar con TABLA_VERBOS_EAGLES
  pos_vm <- sub("^V[MAS]", "VM", pos_vec)
  idx_tabla <- match(pos_vm, TABLA_VERBOS_EAGLES$tag_vm)
  
  # Determinar la conjugación del lema (-ar, -er, -ir/-jr/-yr, sin tildes)
  conj_ar <- es_verbo & !is.na(idx_tabla) & grepl("ar$", lema_sin_tilde)
  conj_er <- es_verbo & !is.na(idx_tabla) & grepl("er$", lema_sin_tilde)
  conj_ir <- es_verbo & !is.na(idx_tabla) & grepl("ir$", lema_sin_tilde)
  
  # 1ª conjugación (-ar)
  if (any(conj_ar)) {
    idxs_ar <- which(conj_ar)
    for (t_idx in unique(idx_tabla[idxs_ar])) {
      sub_i <- idxs_ar[idx_tabla[idxs_ar] == t_idx]
      pat <- TABLA_VERBOS_EAGLES$regex_ar[t_idx]
      falla <- !stri_detect_regex(forma_sin_tilde[sub_i], pat)
      if (any(falla)) {
        bad_i <- sub_i[falla]
        motivo_verbo[bad_i] <- paste0(
          "Incongruencia verbal (conj. -ar): etiqueta ", pos_vec[bad_i],
          " en forma que no termina en ", TABLA_VERBOS_EAGLES$desc_ar[t_idx], "."
        )
      }
    }
  }
  
  # 2ª conjugación (-er)
  if (any(conj_er)) {
    idxs_er <- which(conj_er)
    for (t_idx in unique(idx_tabla[idxs_er])) {
      sub_i <- idxs_er[idx_tabla[idxs_er] == t_idx]
      pat <- TABLA_VERBOS_EAGLES$regex_er[t_idx]
      falla <- !stri_detect_regex(forma_sin_tilde[sub_i], pat)
      if (any(falla)) {
        bad_i <- sub_i[falla]
        motivo_verbo[bad_i] <- paste0(
          "Incongruencia verbal (conj. -er): etiqueta ", pos_vec[bad_i],
          " en forma que no termina en ", TABLA_VERBOS_EAGLES$desc_er[t_idx], "."
        )
      }
    }
  }
  
  # 3ª conjugación (-ir)
  if (any(conj_ir)) {
    idxs_ir <- which(conj_ir)
    for (t_idx in unique(idx_tabla[idxs_ir])) {
      sub_i <- idxs_ir[idx_tabla[idxs_ir] == t_idx]
      pat <- TABLA_VERBOS_EAGLES$regex_ir[t_idx]
      falla <- !stri_detect_regex(forma_sin_tilde[sub_i], pat)
      if (any(falla)) {
        bad_i <- sub_i[falla]
        motivo_verbo[bad_i] <- paste0(
          "Incongruencia verbal (conj. -ir): etiqueta ", pos_vec[bad_i],
          " en forma que no termina en ", TABLA_VERBOS_EAGLES$desc_ir[t_idx], "."
        )
      }
    }
  }
  
  # Si el lema de un verbo etiquetado con V[MAS]... no termina en -ar/-er/-ir:
  conj_desconocida <- es_verbo & !is.na(idx_tabla) & !(conj_ar | conj_er | conj_ir)
  if (any(conj_desconocida)) {
    idxs_unk <- which(conj_desconocida)
    for (t_idx in unique(idx_tabla[idxs_unk])) {
      sub_i <- idxs_unk[idx_tabla[idxs_unk] == t_idx]
      pat_all <- paste(
        TABLA_VERBOS_EAGLES$regex_ar[t_idx],
        TABLA_VERBOS_EAGLES$regex_er[t_idx],
        TABLA_VERBOS_EAGLES$regex_ir[t_idx],
        sep = "|"
      )
      falla <- !stri_detect_regex(forma_sin_tilde[sub_i], pat_all)
      if (any(falla)) {
        bad_i <- sub_i[falla]
        motivo_verbo[bad_i] <- paste0(
          "Incongruencia verbal: etiqueta ", pos_vec[bad_i],
          " en forma cuya terminación no coincide con ninguna conjugación (-ar/-er/-ir)."
        )
      }
    }
  }
  
  motivo_verbo
}

# ============================================================
# LISTADO ACTUALIZADO DE ETIQUETAS EAGLES
# ============================================================

ETIQUETAS_EAGLES_SIMPLES <- c(
  "AQ0CN0", "AQ0CP0", "AQ0CS0", "AQ0FP0", "AQ0FS0", "AQ0MP0", "AQ0MS0",
  "CC", "CS",
  "DA0FP0", "DA0FS0", "DA0MP0", "DA0MS0", "DA0NS0",
  "DD0CP0", "DD0CS0", "DD0FP0", "DD0FS0", "DD0MP0", "DD0MS0", "DD0SP0", "DD2FS0", "DD2MS0",
  "DE0CN0", "DE0CP0", "DE0CS0", "DE0FP0", "DE0FS0", "DE0MP0", "DE0MS0",
  "DI0CP0", "DI0CS0", "DI0FP0", "DI0FS0", "DI0MP0", "DI0MS0",
  "DP1CPS", "DP1CSS", "DP1FPP", "DP1FSP", "DP1MPP", "DP1MSP",
  "DP2CPS", "DP2CSS", "DP2FPP", "DP2FSP", "DP2MPP", "DP2MSP",
  "DP3CP0", "DP3CS0",
  "DT0CN0", "DT0CP0", "DT0CS0", "DT0FP0", "DT0FS0", "DT0MP0", "DT0MS0",
  "Fs", "I",
  "NCCN000", "NCCP000", "NCCS000", "NCFN000", "NCFP000", "NCFS000",
  "NCMN000", "NCMP000", "NCMS000", "NCEX000",
  "NP00000", "NP000G0", "NP000P0",
  "P0000000", "P01CP000", "P02CP000", "P03CN000",
  "PD0CP000", "PD0CS000", "PD0FP000", "PD0FS000", "PD0MP000", "PD0MS000", "PD0NS000",
  "PE000000", "PE0CP000", "PE0CS000", "PE0FP000", "PE0FS000", "PE0MP000", "PE0MS000",
  "PI0CP000", "PI0CS000", "PI0FP000", "PI0FS000", "PI0MP000", "PI0MS000",
  "PP1CP000", "PP1CPO00", "PP1CS000", "PP1CSN00", "PP1CSO00", "PP1FP000", "PP1MP000",
  "PP2CP000", "PP2CPO00", "PP2CP00P", "PP2CS000", "PP2CS00P", "PP2CSN00", "PP2CSO00", "PP2FP000", "PP2MP000",
  "PP3CN000", "PP3CNA00", "PP3CNO00", "PP3CPD00", "PP3CSD00",
  "PP3FP000", "PP3FPA00", "PP3FS000", "PP3FSA00",
  "PP3MP000", "PP3MPA00", "PP3MS000", "PP3MSA00", "PP3NS000",
  "PR000000", "PR0CN000", "PR0CP000", "PR0CS000", "PR0FP000", "PR0FS000", "PR0MP000", "PR0MS000",
  "PT000000", "PT0CN000", "PT0CP000", "PT0CS000", "PT0FP000", "PT0FS000", "PT0MP000", "PT0MS000",
  "PX1FP0P0", "PX1FP0S0", "PX1FS0P0", "PX1FS0S0", "PX1MP0P0", "PX1MP0S0",
  "PX1MS0P0", "PX1MS0S0", "PX1NS0P0", "PX1NS0S0",
  "PX2FP0P0", "PX2FP0S0", "PX2FS0P0", "PX2FS0S0", "PX2MP0P0", "PX2MP0S0",
  "PX2MS0P0", "PX2MS0S0", "PX2NS0S0",
  "PX3FP000", "PX3FS000", "PX3MP000", "PX3MS000", "PX3NS000",
  "RG", "RM", "RN", "SPS00",
  "VAG0000", "VAIC1P0", "VAIC1S0", "VAIC2P0", "VAIC2S0", "VAIC3P0", "VAIC3S0",
  "VAIF1P0", "VAIF1S0", "VAIF2P0", "VAIF2S0", "VAIF3P0", "VAIF3S0",
  "VAII1P0", "VAII1S0", "VAII2P0", "VAII2S0", "VAII3P0", "VAII3S0",
  "VAIP1P0", "VAIP1S0", "VAIP2P0", "VAIP2S0", "VAIP3P0", "VAIP3S0",
  "VAIS1P0", "VAIS1S0", "VAIS2P0", "VAIS2S0", "VAIS3P0", "VAIS3S0",
  "VAM01P0", "VAM01S0", "VAM02P0", "VAM02S0", "VAM03P0", "VAM03S0",
  "VAN0000", "VAP00PF", "VAP00PM", "VAP00SF", "VAP00SM", "VAPP0PC", "VAPP0SC",
  "VAPS0PF", "VAPS0PM", "VAPS0SF", "VAPS0SM",
  "VASF1P0", "VASF1S0", "VASF2P0", "VASF2S0", "VASF3P0", "VASF3S0",
  "VASI1P0", "VASI1S0", "VASI2P0", "VASI2S0", "VASI3P0", "VASI3S0",
  "VASP1P0", "VASP1S0", "VASP2P0", "VASP2S0", "VASP3P0", "VASP3S0",
  "VMG0000", "VMIC1P0", "VMIC1S0", "VMIC2P0", "VMIC2S0", "VMIC3P0", "VMIC3S0",
  "VMIF1P0", "VMIF1S0", "VMIF2P0", "VMIF2S0", "VMIF3P0", "VMIF3S0",
  "VMII1P0", "VMII1S0", "VMII2P0", "VMII2S0", "VMII3P0", "VMII3S0",
  "VMIP1P0", "VMIP1S0", "VMIP2P0", "VMIP2S0", "VMIP3P0", "VMIP3S0",
  "VMIS1P0", "VMIS1S0", "VMIS2P0", "VMIS2S0", "VMIS3P0", "VMIS3S0",
  "VMM01P0", "VMM01S0", "VMM02P0", "VMM02S0", "VMM03P0", "VMM03S0",
  "VMN0000", "VMP00PF", "VMP00PM", "VMP00SF", "VMP00SM", "VMPP0PC", "VMPP0SC",
  "VMPS0PF", "VMPS0PM", "VMPS0SF", "VMPS0SM",
  "VMSF1P0", "VMSF1S0", "VMSF2P0", "VMSF2S0", "VMSF3P0", "VMSF3S0",
  "VMSI1P0", "VMSI1S0", "VMSI2P0", "VMSI2S0", "VMSI3P0", "VMSI3S0",
  "VMSP1P0", "VMSP1S0", "VMSP2P0", "VMSP2S0", "VMSP3P0", "VMSP3S0",
  "VSG0000", "VSIC1P0", "VSIC1S0", "VSIC2P0", "VSIC2S0", "VSIC3P0", "VSIC3S0",
  "VSIF1P0", "VSIF1S0", "VSIF2P0", "VSIF2S0", "VSIF3P0", "VSIF3S0",
  "VSII1P0", "VSII1S0", "VSII2P0", "VSII2S0", "VSII3P0", "VSII3S0",
  "VSIP1P0", "VSIP1S0", "VSIP2P0", "VSIP2S0", "VSIP3P0", "VSIP3S0",
  "VSIS1P0", "VSIS1S0", "VSIS2P0", "VSIS2S0", "VSIS3P0", "VSIS3S0",
  "VSM01P0", "VSM01S0", "VSM02P0", "VSM02S0", "VSM03P0", "VSM03S0",
  "VSN0000", "VSP00PF", "VSP00PM", "VSP00SF", "VSP00SM", "VSPP0PC", "VSPP0SC",
  "VSPS0PF", "VSPS0PM", "VSPS0SF", "VSPS0SM",
  "VSSF1P0", "VSSF1S0", "VSSF2P0", "VSSF2S0", "VSSF3P0", "VSSF3S0",
  "VSSI1P0", "VSSI1S0", "VSSI2P0", "VSSI2S0", "VSSI3P0", "VSSI3S0",
  "VSSP1P0", "VSSP1S0", "VSSP2P0", "VSSP2S0", "VSSP3P0", "VSSP3S0",
  "MC0000", "MOFP00", "MOFS00", "MOMP00", "MOMS00"
)

PREFIJOS_EAGLES_COMPUESTOS <- unique(c(
  substr(ETIQUETAS_EAGLES_SIMPLES, 1, 2),
  substr(ETIQUETAS_EAGLES_SIMPLES, 1, 3)
))

validar_pos_eagles <- function(pos_vec, lema_vec) {
  es_compuesta <- stri_detect_fixed(pos_vec, "+") | stri_detect_fixed(lema_vec, "+")
  motivo_err <- rep(NA_character_, length(pos_vec))
  
  idx_simples <- which(!es_compuesta)
  if (length(idx_simples) > 0) {
    invalida_simple <- !pos_vec[idx_simples] %in% ETIQUETAS_EAGLES_SIMPLES
    motivo_err[idx_simples[invalida_simple]] <- "Etiqueta PoS simple no figura en el listado EAGLES."
  }
  
  idx_comp <- which(es_compuesta)
  if (length(idx_comp) > 0) {
    pos_comp  <- pos_vec[idx_comp]
    lema_comp <- lema_vec[idx_comp]
    
    partes_pos  <- stri_split_fixed(pos_comp, "+")
    partes_lema <- stri_split_fixed(lema_comp, "+")
    
    motivo_err[idx_comp] <- mapply(function(p_vec, l_vec) {
      if (length(p_vec) != length(l_vec)) {
        return(paste0(
          "Discrepancia en número de componentes '+' entre lema (",
          length(l_vec), ") y PoS (", length(p_vec), ")."
        ))
      }
      subpartes <- unlist(stri_split_fixed(p_vec, "/"))
      malos <- subpartes[!nzchar(subpartes) | !(subpartes %in% PREFIJOS_EAGLES_COMPUESTOS)]
      if (length(malos) > 0) {
        return(paste0("Prefijo(s) PoS compuesto(s) no válido(s): ", paste(malos, collapse = ", ")))
      }
      NA_character_
    }, partes_pos, partes_lema, USE.NAMES = FALSE)
  }
  
  motivo_err
}

# ============================================================
# GENERADOR DE TABLA DE REGLAS (DINÁMICO SEGÚN EL UMBRAL)
# ============================================================

obtener_reglas_auditoria <- function(umbral_dist = 2) {
  data.frame(
    numero = 1:19,
    modulo = c(
      rep("1. Validación formal (.txt)", 5),
      "2. Etiquetas PoS EAGLES (.tsv)",
      rep("3. Análisis léxico - AQ (.tsv)", 5),
      rep("3. Análisis léxico - NC (.tsv)", 4),
      rep("3. Análisis léxico - Verbos VM/VA/VS (.tsv)", 2),
      "3. Análisis léxico - Raíz (.tsv)",
      "4. Formas aglutinadas (.tsv)"
    ),
    patron = c(
      "^[ \\t\\u00A0\\u200B-\\u200F\\uFEFF]+|[ \\t\\u00A0\\u200B-\\u200F\\uFEFF]+$",
      "[ \\t\\u00A0\\u200B-\\u200F\\uFEFF]{2,}",
      "[\\u00A0\\u1680\\u2000-\\u200F\\u2028\\u2029\\u202F\\u205F\\u3000\\uFEFF\\p{Cf}]",
      PATRON_CHARS_NO_PERMITIDOS,
      "n_columnas < 3 | n_columnas %% 2 == 0",
      "pos %in% ETIQUETAS_EAGLES_SIMPLES (o prefijos 2-3 chars con '+')",
      # AQ (7-11)
      "pos == 'AQ0FS0' & !a$ (+/-tilde, i/j/y)",
      "pos == 'AQ0FP0' & !as$ (+/-tilde, i/j/y)",
      "pos == 'AQ0MS0' & !(o|or|an|[ijy]n|on|un|es)$ (+/-tilde)",
      "pos == 'AQ0MP0' & !(os|ores|anes|[ijy]nes|ones|unes|eses)$ (+/-tilde)",
      "pos == 'AQ0...' & lema == '-[aeijy]r$'",
      # NC (12-15)
      "pos == 'NCFS000' & !(a|e|[ijy]on|dad|tad|tud|ez|l|r|n|z|d|[ijy]s|mano...)$",
      "pos == 'NCFP000' & !(as|es|[ijy]ones|dades|tades|tudes|ces|les|res|nes|[ijy]s|manos)$",
      "pos == 'NCMS000' & !(o|e|on|or|al|ar|l|r|n|z|d|j|s|ma|ta|[ijy]sta|d[ijy]a...)$",
      "pos == 'NCMP000' & !(os|es|ones|ores|les|res|nes|ces|des|jes|mas|tas|[ijy]stas...)$",
      # Verbos VM/VA/VS según verbosEAGLES.txt (16-17)
      "pos == '^V[MAS]...' & forma != verbosEAGLES.txt (i/j/y, +/-tilde, V*II b/u/v, V*M02P0 d/t, V*SI s/ss)",
      "izad[oa]s?$ vs. icar$",
      # Raíz (18)
      paste0("stringdist(raiz_forma, raiz_lema) >= ", umbral_dist),
      # Aglutinados (19)
      "comp_k %in% columna_1 & prefijo_PoS(comp_k, '/') %in% PoS_definidos(comp_k)"
    ),
    descripcion = c(
      "Espacios en blanco (visibles o invisibles: U+200B, U+00A0, etc.) al inicio o final de línea.",
      "Dos o más espacios en blanco consecutivos en la misma línea.",
      "Presencia de espacios invisibles Unicode (U+200B, U+00A0, U+FEFF, etc.) en la línea.",
      "Caracteres no permitidos (distintos de letras, dígitos, '_', '+', '.', '/', '&', U+214B, U+1F670..1F673, U+1F675, U+FF06, espacio, '\\r' y '\\n').",
      "Número par o insuficiente de columnas en la línea (toda línea debe tener un número impar de columnas >= 3: forma + pares lema-PoS).",
      "Etiqueta PoS no válida (no figura en el listado EAGLES ni es combinación compuesta válida de 2-3 caracteres).",
      # AQ (7-11)
      "Incongruencia morfológica (AQ0FS0): forma (con/sin acento) no termina en -a.",
      "Incongruencia morfológica (AQ0FP0): forma (con/sin acento) no termina en -as.",
      "Incongruencia morfológica (AQ0MS0): forma (con/sin acento, i/j/y) no termina en -o, -or, -án/-ín/-ón/-ún o -és.",
      "Incongruencia morfológica (AQ0MP0): forma (con/sin acento, i/j/y) no termina en -os, -ores, -anes/-ines/-ones/-unes o -eses.",
      "Incongruencia lema-PoS: etiqueta adjetival (AQ0...) con lema verbal en infinitivo (-ar/-er/-ir).",
      # NC (12-15)
      "Incongruencia morfológica (NCFS000): forma (con/sin acento, i/j/y) sin terminación femenina/común válida (sufijos.txt) o en plural.",
      "Incongruencia morfológica (NCFP000): forma (con/sin acento, i/j/y) sin terminación plural femenina válida (sufijos.txt).",
      "Incongruencia morfológica (NCMS000): forma (con/sin acento, i/j/y) sin terminación masculina/común válida (sufijos.txt) o con sufijo femenino/plural.",
      "Incongruencia morfológica (NCMP000): forma (con/sin acento, i/j/y) sin terminación plural masculina válida (sufijos.txt).",
      # Verbos VM/VA/VS (16-17)
      "Incongruencia morfológica verbal (VM/VA/VS): la terminación (con/sin tilde, i/j/y, b/u/v en V*II, d/t en V*M02P0 y -s-/-ss- en V*SI) no coincide con verbosEAGLES.txt.",
      "Incongruencia morfológica: forma participial en -izado/-a asignada a lema en -icar.",
      # Raíz (18)
      paste0("Raíz de la forma medieval normalizada distante de la raíz del lema (umbral >= ", umbral_dist, ")."),
      # Aglutinados (19)
      "Componente(s) de una forma aglutinada (+) no definidos en la columna 1, o con etiqueta PoS (incluidas alternativas tras '/') que no coincide con las etiquetas definidas para ese componente."
    ),
    stringsAsFactors = FALSE
  )
}

# ============================================================
# FUNCIONES DE LECTURA Y VALIDACIÓN PREVIA
# ============================================================

leer_archivo_utf8 <- function(path) {
  raw_bytes <- readBin(path, what = "raw", n = file.info(path)$size)
  texto <- rawToChar(raw_bytes)
  Encoding(texto) <- "UTF-8"
  if (!validUTF8(texto)) {
    stop("El fichero no está codificado en UTF-8 válido. / The file is not valid UTF-8.")
  }
  texto
}

formatear_chars_invalidos <- function(cadena, patron_invalido) {
  hallados <- unlist(stri_extract_all_regex(cadena, patron_invalido))
  hallados <- unique(hallados[!is.na(hallados)])
  if (length(hallados) == 0) return("")
  codigos <- vapply(hallados, function(ch) {
    cp <- utf8ToInt(ch)[1]
    sprintf("'%s' (U+%04X)", ch, cp)
  }, character(1))
  paste(codigos, collapse = ", ")
}

validar_formato_lineas <- function(lineas) {
  lineas_sin_crlf <- stri_replace_all_regex(lineas, "[\\r\\n]+", "")
  
  clase_esp_horiz <- "[ \\t\\u00A0\\u1680\\u2000-\\u200F\\u2028\\u2029\\u202F\\u205F\\u3000\\uFEFF]"
  regex_esp_inicio_fin <- paste0("^", clase_esp_horiz, "+|", clase_esp_horiz, "+$")
  regex_dos_espacios   <- paste0(clase_esp_horiz, "{2,}")
  regex_invisibles     <- "[\\u00A0\\u1680\\u2000-\\u200F\\u2028\\u2029\\u202F\\u205F\\u3000\\uFEFF\\p{Cf}]"
  
  err_inicio_fin <- stri_detect_regex(lineas_sin_crlf, regex_esp_inicio_fin)
  err_dos_esp    <- stri_detect_regex(lineas_sin_crlf, regex_dos_espacios)
  err_invisibles <- stri_detect_regex(lineas_sin_crlf, regex_invisibles)
  err_chars      <- stri_detect_regex(lineas, PATRON_CHARS_NO_PERMITIDOS) | !nzchar(lineas_sin_crlf)
  
  # Regla 5: Número impar de columnas >= 3 (forma + pares lema-PoS)
  lineas_trim <- stri_trim_both(lineas_sin_crlf)
  tokens_list <- stri_split_regex(lineas_trim, "\\s+")
  n_cols <- vapply(seq_along(tokens_list), function(i) {
    if (!nzchar(lineas_trim[i])) return(0L)
    length(tokens_list[[i]])
  }, integer(1))
  err_num_cols <- (n_cols < 3L) | ((n_cols %% 2L) == 0L)
  
  idx_afectadas <- which(err_inicio_fin | err_dos_esp | err_invisibles | err_chars | err_num_cols)
  
  motivos_linea <- character(length(idx_afectadas))
  for (k in seq_along(idx_afectadas)) {
    i <- idx_afectadas[k]
    m <- character(0)
    if (err_inicio_fin[i]) m <- c(m, "Espacio al inicio/final de línea")
    if (err_dos_esp[i])    m <- c(m, "Dos o más espacios juntos")
    if (err_invisibles[i]) {
      det_inv <- formatear_chars_invalidos(lineas_sin_crlf[i], regex_invisibles)
      m <- c(m, paste0("Espacio invisible Unicode: ", det_inv))
    }
    if (err_chars[i]) {
      det_chr <- formatear_chars_invalidos(lineas[i], PATRON_CHARS_NO_PERMITIDOS)
      if (nzchar(det_chr)) {
        m <- c(m, paste0("Caracteres no permitidos: ", det_chr))
      } else {
        m <- c(m, "Línea vacía")
      }
    }
    if (err_num_cols[i] && nzchar(lineas_trim[i])) {
      m <- c(
        m,
        paste0(
          "Número par o insuficiente de columnas (", n_cols[i],
          " columnas; debe ser impar >= 3)"
        )
      )
    }
    motivos_linea[k] <- paste(m, collapse = "; ")
  }
  
  df_lineas_formato <- data.frame(
    linea = idx_afectadas,
    problema_formato = motivos_linea,
    stringsAsFactors = FALSE
  )
  
  reglas_base <- obtener_reglas_auditoria()
  resumen_reglas_formato <- data.frame(
    Regla = 1:5,
    Descripcion = reglas_base$descripcion[1:5],
    Coincidencias = c(
      sum(err_inicio_fin, na.rm = TRUE),
      sum(err_dos_esp, na.rm = TRUE),
      sum(err_invisibles, na.rm = TRUE),
      sum(err_chars, na.rm = TRUE),
      sum(err_num_cols, na.rm = TRUE)
    ),
    stringsAsFactors = FALSE
  )
  
  list(
    lineas_afectadas = df_lineas_formato,
    resumen = resumen_reglas_formato
  )
}

# ============================================================
# FUNCIONES DE ANÁLISIS DE PoS, LÉXICO Y AGLUTINADOS
# ============================================================

parsear_diccionario <- function(lineas) {
  lineas_limpias <- stri_trim_both(stri_replace_all_regex(lineas, "[\\r\\n]+", ""))
  no_vacias <- which(nzchar(lineas_limpias))
  tokens_list <- stri_split_regex(lineas_limpias[no_vacias], "\\s+")
  
  out <- lapply(seq_along(tokens_list), function(idx) {
    toks <- tokens_list[[idx]]
    n <- length(toks)
    # Solo se desglosan en pares lema-PoS las líneas con número impar de columnas >= 3
    if (n < 3 || (n %% 2) == 0) return(NULL)
    forma <- toks[1]
    idx_lema <- seq(2, n - 1, by = 2)
    idx_pos  <- idx_lema + 1
    data.frame(
      linea = no_vacias[idx],
      forma = forma,
      lema  = toks[idx_lema],
      pos   = toks[idx_pos],
      stringsAsFactors = FALSE
    )
  })
  
  bind_rows(out)
}

normalizar_medieval <- function(x) {
  x <- tolower(x)
  x <- stri_replace_all_regex(
    x,
    "[\\u0026\\u214B\\uFF06\\x{1F670}\\x{1F671}\\x{1F672}\\x{1F673}\\x{1F675}]",
    "e"
  )
  x <- gsub("σ", "s", x)
  x <- gsub("ƽ", "s", x)
  x <- quitar_acentos(x)
  x <- stri_trans_general(x, "Latin-ASCII")
  x <- gsub("^s([bcdfgptv])", "es\\1", x)
  x <- gsub("^[jei]ntr[ea]?", "entr", x)
  x <- gsub("^jn", "in", x)
  x <- gsub("^rr", "r", x)
  x <- gsub("ss", "s", x)
  x <- gsub("ff", "f", x)
  x <- gsub("pp", "p", x)
  x <- gsub("tt", "t", x)
  x <- gsub("nn", "n", x)
  x <- gsub("ph", "f", x)
  x <- gsub("th", "t", x)
  x <- gsub("script", "escrit", x)
  x <- gsub("scrib", "escrib", x)
  x <- gsub("scriu", "escrib", x)
  x <- gsub("ue", "o", x)
  x <- gsub("i[e]", "e", x)
  x <- gsub("y[e]", "e", x)
  x <- gsub("ny", "n", x)
  x <- gsub("[vu]", "b", x)
  x <- gsub("[jyx]", "i", x)
  x <- gsub("[zçc]", "s", x)
  x <- gsub("qu", "k", x)
  x <- gsub("gu", "g", x)
  x <- gsub("h", "", x)
  x
}

lemas_irregulares <- c(
  "ser", "ir", "haber", "tener", "decir", "hacer", "poder",
  "poner", "saber", "venir", "ver", "dar", "estar", "caber",
  "querer", "traer", "oir", "salir", "valer", "caer", "andar",
  "reir", "morir", "dormir", "pedir", "sentir", "servir"
)

precalcular_tabla_lexica <- function(lineas) {
  df <- parsear_diccionario(lineas)
  if (nrow(df) == 0) return(df)
  
  # Normalizar sigma (σ -> s), signo ƽ (-> z) y quitar tildes/diéresis en forma y lema
  forma_clean <- gsub("σ", "s", tolower(df$forma))
  forma_clean <- gsub("ƽ", "z", forma_clean)
  forma_clean <- quitar_acentos(forma_clean)
  
  lema_clean  <- quitar_acentos(tolower(df$lema))
  
  df$forma_clean      <- forma_clean
  df$lema_clean       <- lema_clean
  df$forma_norm       <- normalizar_medieval(df$forma)
  df$lema_norm        <- normalizar_medieval(df$lema)
  df$motivo_err_pos   <- validar_pos_eagles(df$pos, df$lema)
  df$motivo_err_verbo <- validar_terminaciones_verbales(forma_clean, lema_clean, df$pos)
  df$dist_raiz        <- stringdist(
    substr(df$forma_norm, 1, 5),
    substr(df$lema_norm, 1, 5),
    method = "lv"
  )
  df
}

# Módulo 2 (independiente): Auditar etiquetas PoS según listado EAGLES
analizar_etiquetas_pos <- function(df) {
  reglas_base <- obtener_reglas_auditoria()
  
  if (nrow(df) == 0) {
    return(list(
      errores_pos = data.frame(
        linea = integer(), forma = character(),
        lema = character(), pos = character(), motivo = character(),
        stringsAsFactors = FALSE
      ),
      resumen = data.frame(
        Regla = 6,
        Descripcion = reglas_base$descripcion[6],
        Coincidencias = 0L,
        stringsAsFactors = FALSE
      )
    ))
  }
  
  df_err_pos <- df %>%
    filter(!is.na(motivo_err_pos)) %>%
    select(linea, forma, lema, pos, motivo = motivo_err_pos)
  
  resumen_pos <- data.frame(
    Regla = 6,
    Descripcion = reglas_base$descripcion[6],
    Coincidencias = nrow(df_err_pos),
    stringsAsFactors = FALSE
  )
  
  list(
    errores_pos = df_err_pos,
    resumen = resumen_pos
  )
}

# Módulo 3 (independiente): Filtrar discrepancias morfológicas (AQ -> NC -> Verbos VM/VA/VS) y forma-lema (Raíz)
filtrar_correspondencia <- function(df, umbral_dist = 2) {
  reglas_act <- obtener_reglas_auditoria(umbral_dist)
  
  if (nrow(df) == 0) {
    return(list(
      discrepancias = data.frame(
        linea = integer(), forma = character(),
        lema = character(), pos = character(), motivo = character()
      ),
      resumen = data.frame(
        Regla = 7:18,
        Descripcion = reglas_act$descripcion[7:18],
        Coincidencias = rep(0L, 12)
      )
    ))
  }
  
  # --- Bloque AQ (Reglas 7 a 11) ---
  r7  <- df$pos == "AQ0FS0" & !grepl(REGEX_AQ0FS0, df$forma_clean)
  r8  <- df$pos == "AQ0FP0" & !grepl(REGEX_AQ0FP0, df$forma_clean)
  r9  <- df$pos == "AQ0MS0" & !grepl(REGEX_AQ0MS0, df$forma_clean)
  r10 <- df$pos == "AQ0MP0" & !grepl(REGEX_AQ0MP0, df$forma_clean)
  r11 <- grepl("^AQ0", df$pos) & grepl("[aeijy]r$", df$lema_clean) & grepl("[da]o[s]?$|[da]a[s]?$", df$forma_clean)
  
  # --- Bloque NC (Reglas 12 a 15) ---
  r12 <- df$pos == "NCFS000" & (
    !grepl(REGEX_NCFS000, df$forma_clean) |
    grepl(REGEX_NCFS000_PLURAL_ERR, df$forma_clean)
  )
  r13 <- df$pos == "NCFP000" & !grepl(REGEX_NCFP000, df$forma_clean)
  r14 <- df$pos == "NCMS000" & (
    !grepl(REGEX_NCMS000, df$forma_clean) |
    grepl(REGEX_NCMS000_ERR, df$forma_clean)
  )
  r15 <- df$pos == "NCMP000" & !grepl(REGEX_NCMP000, df$forma_clean)
  
  # --- Bloque Verbos VM/VA/VS según verbosEAGLES.txt (Reglas 16 y 17) ---
  r16 <- !is.na(df$motivo_err_verbo)
  r17 <- grepl("[ijy]zad[oa]s?$", df$forma_clean) & grepl("[ijy]car$", df$lema_clean)
  
  # --- Distancia en la raíz (Regla 18) ---
  r18 <- !df$lema_norm %in% lemas_irregulares &
         !grepl("\\+", df$lema) &
         df$pos != "MC0000" &
         nchar(df$forma_norm) >= 4 &
         df$dist_raiz >= umbral_dist
  
  tiene_error <- r7 | r8 | r9 | r10 | r11 | r12 | r13 | r14 | r15 | r16 | r17 | r18
  idx_err <- which(tiene_error)
  
  if (length(idx_err) > 0) {
    motivos_vec <- character(length(idx_err))
    for (k in seq_along(idx_err)) {
      i <- idx_err[k]
      m <- character(0)
      # AQ
      if (r7[i])  m <- c(m, "Incongruencia morfológica: etiqueta AQ0FS0 en forma que no termina en -a.")
      if (r8[i])  m <- c(m, "Incongruencia morfológica: etiqueta AQ0FP0 en forma que no termina en -as.")
      if (r9[i])  m <- c(m, "Incongruencia morfológica: etiqueta AQ0MS0 en forma que no termina en -o, -or, -án/-ín/-ón/-ún o -és.")
      if (r10[i]) m <- c(m, "Incongruencia morfológica: etiqueta AQ0MP0 en forma que no termina en -os, -ores, -anes/-ines/-ones/-unes o -eses.")
      if (r11[i]) m <- c(m, "Incongruencia lema-PoS: etiqueta adjetival (AQ0...) con lema verbal en infinitivo (-ar/-er/-ir).")
      # NC
      if (r12[i]) m <- c(m, "Incongruencia morfológica: etiqueta NCFS000 en forma con terminación no femenina o en plural.")
      if (r13[i]) m <- c(m, "Incongruencia morfológica: etiqueta NCFP000 en forma que no termina en plural femenino (-as, -es, -iones, -dades, -ces...).")
      if (r14[i]) m <- c(m, "Incongruencia morfológica: etiqueta NCMS000 en forma con terminación femenina (-a, -ión, -dad, -tud) o en plural.")
      if (r15[i]) m <- c(m, "Incongruencia morfológica: etiqueta NCMP000 en forma que no termina en plural masculino (-os, -es, -ones, -ores, -mas/-tas/-istas...).")
      # Verbos VM/VA/VS
      if (r16[i]) m <- c(m, df$motivo_err_verbo[i])
      if (r17[i]) m <- c(m, "Incongruencia morfológica: forma participial en -izado/-a asignada a lema en -icar.")
      # Raíz
      if (r18[i]) m <- c(m, paste0("Raíz de la forma no corresponde con el lema (dist=", df$dist_raiz[i], ")."))
      
      motivos_vec[k] <- paste(m, collapse = " | ")
    }
    
    discrepancias <- df[idx_err, c("linea", "forma", "lema", "pos")]
    discrepancias$motivo <- motivos_vec
  } else {
    discrepancias <- data.frame(
      linea = integer(), forma = character(),
      lema = character(), pos = character(), motivo = character(),
      stringsAsFactors = FALSE
    )
  }
  
  resumen_lexico <- data.frame(
    Regla = 7:18,
    Descripcion = reglas_act$descripcion[7:18],
    Coincidencias = c(
      sum(r7), sum(r8), sum(r9), sum(r10), sum(r11),
      sum(r12), sum(r13), sum(r14), sum(r15),
      sum(r16), sum(r17), sum(r18)
    ),
    stringsAsFactors = FALSE
  )
  
  list(
    discrepancias = discrepancias,
    resumen = resumen_lexico
  )
}

# Módulo 4 (independiente): Comprobar si todos los componentes de formas aglutinadas (con '+')
# están definidos en la columna 1 Y si sus etiquetas PoS (incluidas alternativas tras '/')
# coinciden con las etiquetas PoS definidas para cada componente en su entrada independiente
analizar_aglutinados <- function(df) {
  reglas_base <- obtener_reglas_auditoria()
  
  if (nrow(df) == 0) {
    return(list(
      faltantes = data.frame(
        linea = integer(), forma = character(),
        analisis_aglutinado = character(), pos = character(),
        componentes_no_definidos = character(),
        stringsAsFactors = FALSE
      ),
      resumen = data.frame(
        Regla = 19,
        Descripcion = reglas_base$descripcion[19],
        Coincidencias = 0L,
        stringsAsFactors = FALSE
      )
    ))
  }
  
  # Filtrar formas aglutinadas
  es_aglut <- stri_detect_fixed(df$lema, "+") | stri_detect_fixed(df$pos, "+")
  df_aglut <- df[es_aglut, , drop = FALSE]
  
  if (nrow(df_aglut) == 0) {
    return(list(
      faltantes = data.frame(
        linea = integer(), forma = character(),
        analisis_aglutinado = character(), pos = character(),
        componentes_no_definidos = character(),
        stringsAsFactors = FALSE
      ),
      resumen = data.frame(
        Regla = 19,
        Descripcion = reglas_base$descripcion[19],
        Coincidencias = 0L,
        stringsAsFactors = FALSE
      )
    ))
  }
  
  # Crear un índice rápido (hash environment): forma -> vector de etiquetas PoS definidas para esa forma
  # (incluyendo todas las definiciones independientes de la columna 1)
  pos_por_forma <- split(df$pos, df$forma)
  env_pos <- list2env(pos_por_forma, hash = TRUE, parent = emptyenv())
  
  lista_comp_lema <- stri_split_fixed(df_aglut$lema, "+")
  lista_comp_pos  <- stri_split_fixed(df_aglut$pos, "+")
  
  incidencias <- mapply(function(comps_l, comps_p) {
    problemas <- character(0)
    n_l <- length(comps_l)
    n_p <- length(comps_p)
    
    if (n_l != n_p) {
      problemas <- c(
        problemas,
        paste0("Distinto nº de componentes '+' entre lema (", n_l, ") y PoS (", n_p, ")")
      )
    }
    
    n_min <- min(n_l, n_p)
    for (k in seq_len(n_min)) {
      comp_forma <- comps_l[k]
      comp_pos_raw <- comps_p[k]
      if (!nzchar(comp_forma)) next
      
      # 1. ¿Existe la forma como entrada independiente en la columna 1?
      if (!exists(comp_forma, envir = env_pos, inherits = FALSE)) {
        problemas <- c(
          problemas,
          paste0("Falta entrada en col. 1: '", comp_forma, "'")
        )
      } else {
        # 2. ¿Coincide CADA alternativa PoS (ej. DI y PI en DI/PI) con las etiquetas PoS
        #    definidas para esa forma en su entrada independiente?
        pos_definidos <- unique(get(comp_forma, envir = env_pos, inherits = FALSE))
        prefijos_2_3 <- unique(c(
          substr(pos_definidos, 1, 2),
          substr(pos_definidos, 1, 3),
          pos_definidos
        ))
        
        alternativas_pos <- unlist(stri_split_fixed(comp_pos_raw, "/"))
        alternativas_pos <- alternativas_pos[nzchar(alternativas_pos)]
        
        no_corresponden <- alternativas_pos[!alternativas_pos %in% prefijos_2_3]
        if (length(no_corresponden) > 0) {
          problemas <- c(
            problemas,
            paste0(
              "Componente '", comp_forma, "' sin categoría '",
              paste(no_corresponden, collapse = "/"),
              "' en su entrada (definido con: ",
              paste(pos_definidos, collapse = ", "), ")"
            )
          )
        }
      }
    }
    
    # Si hubiera más componentes en el lema que en el PoS, comprobar también su existencia
    if (n_l > n_min) {
      for (k in seq(n_min + 1, n_l)) {
        comp_forma <- comps_l[k]
        if (nzchar(comp_forma) && !exists(comp_forma, envir = env_pos, inherits = FALSE)) {
          problemas <- c(problemas, paste0("Falta entrada en col. 1: '", comp_forma, "'"))
        }
      }
    }
    
    if (length(problemas) == 0) "" else paste(problemas, collapse = " | ")
  }, lista_comp_lema, lista_comp_pos, USE.NAMES = FALSE)
  
  df_faltantes <- df_aglut %>%
    mutate(componentes_no_definidos = incidencias) %>%
    filter(nzchar(componentes_no_definidos)) %>%
    select(
      linea,
      forma,
      analisis_aglutinado = lema,
      pos,
      componentes_no_definidos
    )
  
  resumen_aglut <- data.frame(
    Regla = 19,
    Descripcion = reglas_base$descripcion[19],
    Coincidencias = nrow(df_faltantes),
    stringsAsFactors = FALSE
  )
  
  list(
    faltantes = df_faltantes,
    resumen = resumen_aglut
  )
}

escribir_utf8_crlf <- function(texto, file) {
  texto <- gsub("\r\n|\r|\n", "\n", texto, perl = TRUE, useBytes = FALSE)
  texto <- gsub("\n", "\r\n", texto, fixed = TRUE, useBytes = FALSE)
  writeBin(object = charToRaw(enc2utf8(texto)), con = file)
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
    "HSMS Dictionary Auditor"
  ),

  # ==========================================================
  # PESTAÑA DE PROCESAMIENTO
  # ==========================================================

  tabPanel(
    "Procesamiento / Processing",

    sidebarLayout(

      sidebarPanel(
        fileInput(
          inputId = "file",
          label = "Seleccionar fichero / Select file",
          accept = c(".txt", ".tsv", "text/plain")
        ),

        helpText(
          HTML(
            paste0(
              "El fichero debe ser texto plano codificado en UTF-8.",
              "<br/>",
              "The file must be UTF-8 plain text."
            )
          )
        ),

        hr(),

        sliderInput(
          inputId = "umbral_dist",
          label = "Umbral de distancia en la raíz (sensibilidad) / Root distance threshold (sensitivity):",
          min = 1,
          max = 4,
          value = 2,
          step = 1
        ),

        helpText(
          HTML(
            paste0(
              "1 = muy estricto (más avisos); 2 = recomendado; 3-4 = solo discrepancias extremas.",
              "<br/>",
              "1 = very strict (more warnings); 2 = recommended; 3-4 = extreme discrepancies only."
            )
          )
        ),

        hr(),

        tags$p(
          tags$strong("Descarga de resultados / Download results:")
        ),

        div(
          style = "display: flex; flex-direction: column; gap: 10px;",
          downloadButton(
            outputId = "download_formato",
            label = "1. Descargar formato/caracteres / Format (.txt)",
            class = "btn-secondary"
          ),
          downloadButton(
            outputId = "download_pos",
            label = "2. Descargar etiquetas PoS / PoS Tags (.tsv)",
            class = "btn-warning"
          ),
          downloadButton(
            outputId = "download_lexico",
            label = "3. Descargar análisis léxico / Lexical (.tsv)",
            class = "btn-primary"
          ),
          downloadButton(
            outputId = "download_aglutinados",
            label = "4. Descargar aglutinados sin definir / Agglutinated (.tsv)",
            class = "btn-info"
          )
        ),

        hr(),

        tags$p(
          tags$strong("Proceso:")
        ),

        tags$ol(
          tags$li("Lectura y validación del fichero UTF-8."),
          tags$li("Módulo 1: control de espacios, caracteres permitidos y número impar de columnas (>= 3)."),
          tags$li("Módulo 2: validación de etiquetas PoS según el listado EAGLES."),
          tags$li("Módulo 3: control morfológico nominal/adjetival (sufijos.txt), verbal completo (verbosEAGLES.txt) y distancia forma-lema."),
          tags$li("Módulo 4: comprobación de componentes de formas aglutinadas (+) y correspondencia exacta de sus categorías PoS con sus entradas independientes.")
        )
      ),

      mainPanel(
        uiOutput("summary"),

        tabsetPanel(
          tabPanel(
            "1. Formato (.txt)",
            br(),
            verbatimTextOutput(
              outputId = "preview_formato",
              placeholder = TRUE
            )
          ),

          tabPanel(
            "2. Etiquetas PoS (.tsv)",
            br(),
            verbatimTextOutput(
              outputId = "preview_pos",
              placeholder = TRUE
            )
          ),

          tabPanel(
            "3. Análisis léxico (.tsv)",
            br(),
            verbatimTextOutput(
              outputId = "preview_lexico",
              placeholder = TRUE
            )
          ),

          tabPanel(
            "4. Aglutinados (.tsv)",
            br(),
            verbatimTextOutput(
              outputId = "preview_aglutinados",
              placeholder = TRUE
            )
          ),

          tabPanel(
            "Informe / Report",
            br(),
            tableOutput("report")
          ),

          tabPanel(
            "Reglas / Rules",
            br(),
            tableOutput("rules")
          )
        )
      )
    )
  ),

  # ==========================================================
  # PESTAÑA ACERCA DE
  # ==========================================================

  tabPanel(
    "Acerca de / About",

    fluidPage(
      br(),

      h2("HSMS Dictionary Auditor"),

      p(
        paste("Versión / Version:", APP_VERSION)
      ),

      hr(),
      h3("Autores / Authors"),
      
      p(
        paste(
          "Francisco Gago Jover, College of the Holy Cross / Hispanic Seminary of Medieval Studies"
        )
      ),
      
      hr(),
      h3("Descripción / Description"),

      p(
        paste(
          "Esta aplicación audita el diccionario utilizado en el Analizador Corpus OSTA.",
          "Genera cuatro ficheros independientes para facilitar la revisión modular del diccionario:",
          "(1) formato y caracteres (.txt), (2) etiquetas PoS EAGLES (.tsv),",
          "(3) análisis morfológico nominal/adjetival (sufijos.txt), verbal completo (verbosEAGLES.txt) y correspondencia forma-lema (.tsv),",
          "y (4) formas aglutinadas y correspondencia de las categorías PoS de cada componente con su entrada independiente (.tsv)."
        )
      ),

      p(
        paste(
          "This application audits the dictionary used in the Analizador Corpus OSTA.",
          "It generates four separate files to facilitate modular dictionary auditing:",
          "(1) formatting and disallowed characters (.txt), (2) EAGLES PoS tags (.tsv),",
          "(3) nominal/adjectival (sufijos.txt), full verbal (verbosEAGLES.txt) and form-lemma correspondence (.tsv),",
          "and (4) agglutinated forms and PoS category matching against each component's independent entry (.tsv)."
        )
      ),

      hr(),


      h3("Codificación / Encoding"),

      p(
        paste(
          "Los ficheros de entrada deben estar codificados",
          "en UTF-8. Los ficheros resultantes también se generan",
          "en UTF-8."
        )
      ),

      p(
        paste(
          "Input files must use UTF-8 encoding.",
          "The resulting files are also generated in UTF-8."
        )
      ),

      hr(),
      h3("Cómo citar / How to cite"),
      
      p(
        paste(
          "Gago Jover, Francisco. HSMS Dictionary Auditor. Hispanic Seminary of Medieval Studies. Version 2.6.0. 2026."
        )
      ),
      
      hr(),
      h3("Licencia / License"),
      
      p(
        paste(
          "This work is licensed under a Creative Commons Attribution-NonCommercial-ShareAlike 4.0 International License."
        )
      ),
      
      hr(),
      
      h3("Proyecto / Project"),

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

  base_data <- reactive({
    req(input$file)

    withProgress(
      message = paste(
        "Procesando fichero /",
        "Processing file"
      ),
      detail = "Espere, por favor... / Please wait...",
      value = 0,
      {
        incProgress(0.2, detail = "Leyendo y comprobando el fichero / Reading and checking file")

        tryCatch(
          {
            texto_original <- leer_archivo_utf8(input$file$datapath)
            lineas <- stri_split_lines1(texto_original)

            incProgress(0.2, detail = "Validando formato, caracteres y nº impar de columnas / Validating format...")
            mod_formato <- validar_formato_lineas(lineas)

            incProgress(0.3, detail = "Evaluando morfología nominal y verbal EAGLES / Evaluating morphology...")
            df_lexico <- precalcular_tabla_lexica(lineas)
            mod_pos   <- analizar_etiquetas_pos(df_lexico)

            incProgress(0.2, detail = "Comprobando formas aglutinadas (+) y sus PoS / Checking agglutinated forms...")
            mod_aglutinados <- analizar_aglutinados(df_lexico)

            incProgress(0.1, detail = "Completado / Completed")

            list(
              ok = TRUE,
              lineas = lineas,
              mod_formato = mod_formato,
              mod_pos = mod_pos,
              df_lexico = df_lexico,
              mod_aglutinados = mod_aglutinados,
              error = NULL
            )
          },
          error = function(e) {
            list(
              ok = FALSE,
              lineas = NULL,
              mod_formato = NULL,
              mod_pos = NULL,
              df_lexico = NULL,
              mod_aglutinados = NULL,
              error = conditionMessage(e)
            )
          }
        )
      }
    )
  })

  processing_result <- reactive({
    req(input$file)
    datos <- base_data()

    if (!datos$ok) {
      return(list(
        ok = FALSE,
        texto_formato = NULL,
        texto_pos_tsv = NULL,
        texto_lexico_tsv = NULL,
        texto_aglutinados_tsv = NULL,
        informe = NULL,
        error = datos$error
      ))
    }

    mod_formato     <- datos$mod_formato
    mod_pos         <- datos$mod_pos
    mod_aglutinados <- datos$mod_aglutinados
    mod_lexico      <- filtrar_correspondencia(
      df = datos$df_lexico,
      umbral_dist = input$umbral_dist
    )

    lineas_fmt_ids <- mod_formato$lineas_afectadas$linea
    texto_formato <- paste0(
      "LÍNEAS AFECTADAS POR FORMATO / CARACTERES / COLUMNAS\n",
      "====================================================\n",
      "Total de líneas afectadas: ", length(lineas_fmt_ids), "\n",
      "Números de línea afectados: ",
      if (length(lineas_fmt_ids) > 0) paste(lineas_fmt_ids, collapse = ", ") else "Ninguna",
      "\n\n",
      if (nrow(mod_formato$lineas_afectadas) > 0) {
        paste(
          paste0(
            "Línea ", mod_formato$lineas_afectadas$linea, ": ",
            mod_formato$lineas_afectadas$problema_formato
          ),
          collapse = "\n"
        )
      } else {
        "No se han detectado errores de formato, caracteres ni número de columnas."
      },
      "\n"
    )

    err_pos <- mod_pos$errores_pos
    cabecera_pos <- "linea\tforma\tlema\tpos\tmotivo"
    if (nrow(err_pos) > 0) {
      filas_pos <- paste(err_pos$linea, err_pos$forma, err_pos$lema, err_pos$pos, err_pos$motivo, sep = "\t")
      texto_pos_tsv <- paste0(cabecera_pos, "\n", paste(filas_pos, collapse = "\n"), "\n")
    } else {
      texto_pos_tsv <- paste0(cabecera_pos, "\n")
    }

    disc <- mod_lexico$discrepancias
    cabecera_lexico <- "linea\tforma\tlema\tpos\tmotivo"
    if (nrow(disc) > 0) {
      filas_lexico <- paste(disc$linea, disc$forma, disc$lema, disc$pos, disc$motivo, sep = "\t")
      texto_lexico_tsv <- paste0(cabecera_lexico, "\n", paste(filas_lexico, collapse = "\n"), "\n")
    } else {
      texto_lexico_tsv <- paste0(cabecera_lexico, "\n")
    }

    falt <- mod_aglutinados$faltantes
    cabecera_aglut <- "linea\tforma\tanalisis_aglutinado\tpos\tcomponentes_no_definidos"
    if (nrow(falt) > 0) {
      filas_aglut <- paste(
        falt$linea,
        falt$forma,
        falt$analisis_aglutinado,
        falt$pos,
        falt$componentes_no_definidos,
        sep = "\t"
      )
      texto_aglutinados_tsv <- paste0(cabecera_aglut, "\n", paste(filas_aglut, collapse = "\n"), "\n")
    } else {
      texto_aglutinados_tsv <- paste0(cabecera_aglut, "\n")
    }

    informe_total <- bind_rows(
      mod_formato$resumen,
      mod_pos$resumen,
      mod_lexico$resumen,
      mod_aglutinados$resumen
    )

    list(
      ok = TRUE,
      texto_formato = texto_formato,
      texto_pos_tsv = texto_pos_tsv,
      texto_lexico_tsv = texto_lexico_tsv,
      texto_aglutinados_tsv = texto_aglutinados_tsv,
      informe = informe_total,
      n_formato = nrow(mod_formato$lineas_afectadas),
      n_pos = nrow(err_pos),
      n_lexico = nrow(disc),
      n_aglutinados = nrow(falt),
      error = NULL
    )
  })

  output$summary <- renderUI({
    if (is.null(input$file)) {
      return(
        div(
          class = "alert alert-info",
          HTML(
            paste0(
              "Seleccione un fichero TXT para iniciar el procesamiento.",
              "<br/>",
              "Select a TXT file to start processing."
            )
          )
        )
      )
    }

    resultado <- processing_result()

    if (!resultado$ok) {
      return(
        div(
          class = "alert alert-danger",
          h4(HTML("&#9888; No se ha podido procesar el fichero. / The file could not be processed.")),
          p(resultado$error)
        )
      )
    }

    reglas_act <- obtener_reglas_auditoria(input$umbral_dist)
    reglas_con_coincidencias <- sum(resultado$informe$Coincidencias > 0)

    div(
      class = "alert alert-success",
      h4(HTML("&#10004; Fichero procesado correctamente.<br/>&#10004; File processed successfully.")),
      p(
        HTML(
          paste0(
            "<strong>", htmltools::htmlEscape(input$file$name), "</strong> (Umbral / Threshold = ", input$umbral_dist, ")<br/>",
            nrow(reglas_act), " reglas ejecutadas; ", reglas_con_coincidencias, " con coincidencias:<br/>",
            "1. Formato (.txt): <strong>", resultado$n_formato, "</strong> líneas | ",
            "2. Etiquetas PoS (.tsv): <strong>", resultado$n_pos, "</strong> filas | ",
            "3. Análisis léxico (.tsv): <strong>", resultado$n_lexico, "</strong> filas | ",
            "4. Aglutinados (.tsv): <strong>", resultado$n_aglutinados, "</strong> filas."
          )
        )
      )
    )
  })

  output$preview_formato <- renderText({
    req(input$file)
    resultado <- processing_result()
    validate(need(resultado$ok, resultado$error))
    texto_vista <- resultado$texto_formato
    limite <- 20000
    if (nchar(texto_vista, type = "chars") > limite) {
      paste0(substr(texto_vista, 1, limite), "\n\n[Previsualización limitada a 20.000 caracteres / Preview limited to 20,000 characters]")
    } else {
      texto_vista
    }
  })

  output$preview_pos <- renderText({
    req(input$file)
    resultado <- processing_result()
    validate(need(resultado$ok, resultado$error))
    texto_vista <- resultado$texto_pos_tsv
    limite <- 20000
    if (nchar(texto_vista, type = "chars") > limite) {
      paste0(substr(texto_vista, 1, limite), "\n\n[Previsualización limitada a 20.000 caracteres / Preview limited to 20,000 characters]")
    } else {
      texto_vista
    }
  })

  output$preview_lexico <- renderText({
    req(input$file)
    resultado <- processing_result()
    validate(need(resultado$ok, resultado$error))
    texto_vista <- resultado$texto_lexico_tsv
    limite <- 20000
    if (nchar(texto_vista, type = "chars") > limite) {
      paste0(substr(texto_vista, 1, limite), "\n\n[Previsualización limitada a 20.000 caracteres / Preview limited to 20,000 characters]")
    } else {
      texto_vista
    }
  })

  output$preview_aglutinados <- renderText({
    req(input$file)
    resultado <- processing_result()
    validate(need(resultado$ok, resultado$error))
    texto_vista <- resultado$texto_aglutinados_tsv
    limite <- 20000
    if (nchar(texto_vista, type = "chars") > limite) {
      paste0(substr(texto_vista, 1, limite), "\n\n[Previsualización limitada a 20.000 caracteres / Preview limited to 20,000 characters]")
    } else {
      texto_vista
    }
  })

  output$report <- renderTable({
    req(input$file)
    resultado <- processing_result()
    validate(need(resultado$ok, resultado$error))
    informe <- resultado$informe
    names(informe) <- c("Regla", "Descripción", "Coincidencias")
    informe
  }, striped = TRUE, bordered = TRUE, spacing = "s")

  output$rules <- renderTable({
    reglas_act <- obtener_reglas_auditoria(input$umbral_dist)
    tabla <- reglas_act[, c("numero", "modulo", "patron", "descripcion")]
    names(tabla) <- c("Regla", "Módulo", "Patrón", "Descripción")
    tabla
  }, striped = TRUE, bordered = TRUE, spacing = "s")

  output$download_formato <- downloadHandler(
    filename = function() {
      req(input$file)
      nombre_base <- tools::file_path_sans_ext(basename(input$file$name))
      paste0(nombre_base, "_formato.txt")
    },
    content = function(file) {
      resultado <- processing_result()
      validate(need(resultado$ok, resultado$error))
      escribir_utf8_crlf(resultado$texto_formato, file)
    },
    contentType = "text/plain; charset=UTF-8"
  )

  output$download_pos <- downloadHandler(
    filename = function() {
      req(input$file)
      nombre_base <- tools::file_path_sans_ext(basename(input$file$name))
      paste0(nombre_base, "_etiquetas_pos.tsv")
    },
    content = function(file) {
      resultado <- processing_result()
      validate(need(resultado$ok, resultado$error))
      escribir_utf8_crlf(resultado$texto_pos_tsv, file)
    },
    contentType = "text/tab-separated-values; charset=UTF-8"
  )

  output$download_lexico <- downloadHandler(
    filename = function() {
      req(input$file)
      nombre_base <- tools::file_path_sans_ext(basename(input$file$name))
      paste0(nombre_base, "_analisis_lexico_u", input$umbral_dist, ".tsv")
    },
    content = function(file) {
      resultado <- processing_result()
      validate(need(resultado$ok, resultado$error))
      escribir_utf8_crlf(resultado$texto_lexico_tsv, file)
    },
    contentType = "text/tab-separated-values; charset=UTF-8"
  )

  output$download_aglutinados <- downloadHandler(
    filename = function() {
      req(input$file)
      nombre_base <- tools::file_path_sans_ext(basename(input$file$name))
      paste0(nombre_base, "_aglutinados_sin_definir.tsv")
    },
    content = function(file) {
      resultado <- processing_result()
      validate(need(resultado$ok, resultado$error))
      escribir_utf8_crlf(resultado$texto_aglutinados_tsv, file)
    },
    contentType = "text/tab-separated-values; charset=UTF-8"
  )
}

shinyApp(ui = ui, server = server)