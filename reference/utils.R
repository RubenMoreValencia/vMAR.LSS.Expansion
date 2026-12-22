# Utilidades internas ---------------------------------------------------------

.exp_sem_chr <- function(x) {
  if (is.null(x)) return(character())
  as.character(x)
}

.exp_sem_norm <- function(x) {
  x <- paste(.exp_sem_chr(x), collapse = " ")
  x <- iconv(x, from = "", to = "ASCII//TRANSLIT", sub = "")
  x <- tolower(x)
  x <- gsub("[^a-z0-9_ñáéíóúü\\s]+", " ", x, perl = TRUE)
  x <- gsub("\\s+", " ", x)
  trimws(x)
}

.exp_sem_tokenizar <- function(texto) {
  txt <- .exp_sem_norm(texto)
  if (!nzchar(txt)) return(character())
  toks <- unlist(strsplit(txt, "\\s+", fixed = FALSE), use.names = FALSE)
  toks[nzchar(toks)]
}

.exp_sem_stopwords <- function() {
  c(
    "el", "la", "los", "las", "un", "una", "unos", "unas", "de", "del",
    "que", "y", "o", "u", "a", "en", "por", "para", "con", "sin", "sobre",
    "ademas", "tambien", "es", "son", "ser", "estar", "esta", "este",
    "se", "su", "sus", "al", "como", "mas", "menos", "muy", "lo", "le",
    "les", "porque", "mientras", "través", "traves", "podran", "podra",
    "ideal", "excelentes", "excelente", "pequenos", "pequenas", "infantiles",
    "desde", "hacia", "entre", "durante", "pueden", "puede", "podrian",
    "podria", "dejara", "dejar", "volar", "divierten", "divierte"
  )
}

.exp_sem_conectores_discursivos <- function() {
  c(
    "ademas", "tambien", "porque", "sin", "embargo", "aunque",
    "mientras", "entonces", "luego", "finalmente", "por", "ello",
    "asi", "tambien", "de", "del", "la", "el", "los", "las",
    "un", "una", "unos", "unas", "su", "sus", "es", "son",
    "excelente", "excelentes", "ideal"
  )
}

.exp_sem_vocab_base <- function() {
  c(
    "perdida", "aumenta", "control", "falla", "revision", "activa", "estrategia",
    "ajuste", "reduce", "error", "mejora", "trayectoria", "evidencia", "confirma",
    "transformacion", "estable", "estado_falla", "nueva", "aprendizaje",
    "memoria", "recuerdo", "vocabulario", "literatura", "imaginacion",
    "poesia", "poema", "poemas", "ritmo", "rima", "ninos", "lectura",
    "estimular", "favorecen", "favorece", "aumentar", "acercar"
  )
}

.exp_sem_vocab_dic <- function(diccionarios = NULL) {
  if (is.null(diccionarios)) return(.exp_sem_vocab_base())
  piezas <- lapply(diccionarios, function(x) {
    if (is.data.frame(x)) {
      txt <- paste(unlist(x, use.names = FALSE), collapse = " ")
    } else {
      txt <- paste(.exp_sem_chr(x), collapse = " ")
    }
    .exp_sem_tokenizar(txt)
  })
  unique(c(.exp_sem_vocab_base(), unlist(piezas, use.names = FALSE)))
}

.exp_sem_sentencias <- function(texto) {
  txt <- paste(.exp_sem_chr(texto), collapse = " ")
  txt <- iconv(txt, from = "", to = "ASCII//TRANSLIT", sub = "")
  partes <- unlist(strsplit(txt, "[.!?;\\n]+", perl = TRUE), use.names = FALSE)
  partes <- trimws(partes)
  partes[nzchar(partes)]
}

.exp_sem_col <- function(x, nm, default = NA_character_) {
  if (!is.data.frame(x) || !nm %in% names(x)) return(rep(default, max(0, nrow(x))))
  x[[nm]]
}

.exp_sem_rel_texto <- function(origen, relacion, destino) {
  paste0(origen, " --", relacion, "--> ", destino)
}

.exp_sem_limpia_grupo <- function(x) {
  x <- .exp_sem_norm(x)
  x <- gsub("^(el|la|los|las|un|una|unos|unas|su|sus|de|del)\\s+", "", x)
  x <- gsub("\\s+(de|del|a|al|para|con)$", "", x)
  trimws(x)
}

.exp_sem_extraer_origen <- function(antes) {
  antes <- .exp_sem_norm(antes)
  if (!nzchar(antes)) return(NA_character_)

  # Si hay incisos antes del operador, se prioriza el ultimo segmento
  # porque suele contener el sujeto real: "..., los poemas infantiles favorecen".
  segmentos <- unlist(strsplit(antes, ",|;", perl = TRUE), use.names = FALSE)
  segmentos <- trimws(segmentos[nzchar(trimws(segmentos))])
  if (length(segmentos)) antes <- tail(segmentos, 1)

  # Eliminar cierres preposicionales frecuentes antes del operador.
  antes <- gsub("\\b(es|son|fue|fueron|sera|seran|ideal|excelente|excelentes|para|de|del)\\b", " ", antes, perl = TRUE)
  antes <- gsub("\\s+", " ", antes)
  antes <- trimws(antes)

  toks <- unlist(strsplit(antes, "\\s+"), use.names = FALSE)
  toks <- toks[nzchar(toks)]
  if (!length(toks)) return(NA_character_)

  sw <- unique(c(.exp_sem_stopwords(), .exp_sem_conectores_discursivos()))
  toks2 <- toks[!toks %in% sw]
  if (!length(toks2)) return(NA_character_)

  # maximo dos tokens para conservar expresiones como poemas infantiles
  origen <- paste(tail(toks2, min(2, length(toks2))), collapse = " ")
  .exp_sem_limpia_grupo(origen)
}

.exp_sem_extraer_destinos <- function(despues) {
  despues <- .exp_sem_norm(despues)
  despues <- sub("\\s+(a traves|por medio|mediante|mientras|porque)\\s+.*$", "", despues)
  partes <- unlist(strsplit(despues, "\\s+y\\s+|,", perl = TRUE), use.names = FALSE)
  partes <- trimws(partes)
  partes <- partes[nzchar(partes)]
  if (!length(partes)) return(NA_character_)
  sw <- .exp_sem_stopwords()
  vapply(partes, function(p) {
    toks <- unlist(strsplit(.exp_sem_norm(p), "\\s+"), use.names = FALSE)
    toks <- toks[nzchar(toks)]
    toks2 <- toks[!toks %in% sw]
    if (!length(toks2)) toks2 <- toks
    destino <- paste(head(toks2, min(2, length(toks2))), collapse = " ")
    .exp_sem_limpia_grupo(destino)
  }, character(1))
}
