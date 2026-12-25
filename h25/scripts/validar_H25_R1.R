# Terminal: Rscript h25/scripts/validar_H25_R1.R /absolute/path/to/lss_h25_eval
# RStudio: Sys.setenv(H25_EVAL="/absolute/path/to/lss_h25_eval")
# source("h25/scripts/validar_H25_R1.R")
args <- commandArgs(trailingOnly = TRUE)
ejecutable <- if (length(args)) args[1] else Sys.getenv("H25_EVAL")
stopifnot(nzchar(ejecutable), file.exists(ejecutable))
casos <- data.frame(s = c(0, 1, 2, 10, 1, 0, 1),
                    entrada = c(0, .2, 1, 0, 0, 0, 0),
                    salida = c(0, .1, 0, 2, 2, 0, 0),
                    decaimiento = c(0, .1, .5, .1, 0, 1, 1.1))
numero <- function(x) format(x, scientific = FALSE, decimal.mark = ".", trim = TRUE)
casos$referencia <- mapply(function(s, entrada, salida, decaimiento) {
  valor <- (1-decaimiento)*s+entrada-salida
  if (decaimiento < 0 || decaimiento > 1 || valor < 0) NA_real_ else valor
}, casos$s, casos$entrada, casos$salida, casos$decaimiento)
resultados <- lapply(seq_len(nrow(casos)), function(i) {
  a <- vapply(casos[i, c("s","entrada","salida","decaimiento")], numero, "")
  salida <- system2(ejecutable, args = a, stdout = TRUE, stderr = TRUE)
  if (!is.null(attr(salida, "status")) || length(salida) != 1L) stop("Fallo del evaluador C")
  if (identical(salida, "ERROR")) NA_real_ else {
    valor <- suppressWarnings(as.numeric(salida))
    if (!is.finite(valor)) stop("Salida C invalida")
    valor
  }
})
casos$c <- unlist(resultados)
casos$diferencia <- abs(casos$referencia-casos$c)
casos$pass <- ifelse(is.na(casos$referencia), is.na(casos$c),
                     !is.na(casos$c) & casos$diferencia < 1e-10)
print(casos)
cat("LSS-H25 |", sum(casos$pass), "/", nrow(casos), "\n")
write.csv(casos, "resultados_H25_R1.csv", row.names = FALSE, na = "")
if (!all(casos$pass)) stop("LSS-H25 FAIL")
cat("LSS-H25 paridad numerica sintetica PASS\n")
