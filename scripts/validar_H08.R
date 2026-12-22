# Oraculo de funciones originales con plegado espanol explicito para portabilidad.
# Ejecutar desde la raiz del proyecto con las bibliotecas hermanas compilables.
stopifnot(file.exists("reference/expansion_semantica.R"))
source("reference/utils.R", encoding = "UTF-8")
source("reference/expansion_semantica.R", encoding = "UTF-8")
source("reference/acoplamiento_semantico.R", encoding = "UTF-8")
plegar <- function(x) {
  x <- paste(.exp_sem_chr(x), collapse = " ")
  chartr("ÁÉÍÓÚÜÑáéíóúüñ", "AEIOUUNaeiouun", x)
}
.exp_sem_norm <- function(x) {
  x <- chartr("ABCDEFGHIJKLMNOPQRSTUVWXYZ", "abcdefghijklmnopqrstuvwxyz", plegar(x))
  trimws(gsub(" +", " ", gsub("[^a-z0-9_]+", " ", x, perl = TRUE)))
}
.exp_sem_sentencias <- function(texto) {
  x <- chartr("ABCDEFGHIJKLMNOPQRSTUVWXYZ", "abcdefghijklmnopqrstuvwxyz", plegar(texto))
  partes <- trimws(strsplit(x, "[.!?;\\n]+", perl = TRUE)[[1]])
  partes[nzchar(partes)]
}
rec <- "../vMAR.LSS.ES/resources/es"
cli <- "./build-h08/lss_exp_cli"
stopifnot(dir.exists(rec), file.exists(cli))
ejecutar <- function(texto, pregunta, modo) {
  salida <- system2(cli, c(shQuote(rec), shQuote(texto), shQuote(pregunta), modo), stdout = TRUE, stderr = TRUE)
  if (!is.null(attr(salida, "status"))) stop(paste(salida, collapse = "\n"))
  read.csv(text = paste(salida, collapse = "\n"), encoding = "UTF-8", stringsAsFactors = FALSE, check.names = FALSE)
}
casos <- list(
  c("La evidencia confirma la mejora.", "¿Qué confirma la evidencia?"),
  c("La estrategia activa la memoria.", "¿Qué activa la estrategia?"),
  c("El ajuste reduce el error.", "¿Qué reduce el ajuste?"),
  c("La revisión confirma la mejora.", "¿Qué confirma la revisión?"),
  c("La memoria sostiene el aprendizaje.", "¿Qué sostiene la memoria?"),
  c("Texto zxqzz.", "¿Qué texto?"),
  c("La evidencia confirma la mejora. La estrategia activa la memoria.", "¿Qué mejora?")
)
for (i in seq_along(casos)) {
  texto <- casos[[i]][1]; pregunta <- casos[[i]][2]
  cr <- ejecutar(texto, pregunta, "--candidates")
  raw <- proponer_relaciones_candidatas_ds(texto, pregunta)
  dep <- depurar_relaciones_candidatas_semanticas_ds(raw, fuente = texto, pregunta = pregunta)
  reglas <- proponer_reglas_semanticas_candidatas_ds(dep)
  val <- validar_candidatos_semanticos_ds(dep, reglas, fuente = texto, pregunta = pregunta)$relaciones_validadas
  stopifnot(nrow(cr) == nrow(val))
  if (nrow(val)) {
    clave <- function(a,b,c) paste(a,b,c,sep = "|")
    m <- match(clave(cr$origin,cr$operator,cr$destination), clave(val$origen,val$relacion,val$destino))
    stopifnot(!anyNA(m), !anyDuplicated(m),
      identical(as.character(cr$validation), as.character(val$validacion_local[m])),
      all(abs(cr$relevance - val$puntaje_pertinencia[m]) < 1e-8))
  }
  cat("Caso", i, "| candidatos y validacion PASS\n")
}
cat("LSS-H08 R–C expansion PASS:", length(casos), "casos (alcance directo)\n")
