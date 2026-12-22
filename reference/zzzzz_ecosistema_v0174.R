
# Ecosistema v0.1.7.4 -------------------------------------------------------

.exp_sem_pegar_no_vacio_v0174 <- function(x) {
  x <- unique(as.character(x[!is.na(x) & nzchar(as.character(x))]))
  if (!length(x)) return(NA_character_)
  paste(x, collapse = ", ")
}

.exp_sem_funcion_exportada_v0174 <- function(pkg, fun) {
  if (!requireNamespace(pkg, quietly = TRUE)) return(FALSE)
  fun %in% getNamespaceExports(pkg)
}

.exp_sem_funcion_interna_v0174 <- function(pkg, fun) {
  if (!requireNamespace(pkg, quietly = TRUE)) return(FALSE)
  ns <- tryCatch(asNamespace(pkg), error = function(e) NULL)
  if (is.null(ns)) return(FALSE)
  exists(fun, envir = ns, inherits = FALSE)
}

#' Verificar disponibilidad e interoperabilidad del ecosistema semantico DSNeuralRNAS
#'
#' Revisa de forma no invasiva si las librerias Lexico, PLN, UDTMT y
#' ADTRTextual estan disponibles en la sesion. La verificacion distingue
#' funciones clave exportadas, funciones internas disponibles y funciones
#' alternativas que pueden servir para acoplamiento. No instala paquetes, no
#' modifica archivos y no consolida conocimiento; solo informa el estado de
#' interoperabilidad.
#'
#' @param incluir_internas Logico. Si es `TRUE`, revisa tambien si la funcion
#'   clave existe dentro del namespace aunque no este exportada.
#' @param verificar_alternativas Logico. Si es `TRUE`, revisa funciones
#'   alternativas conocidas por paquete.
#' @return Data frame con paquete, disponibilidad, version, funciones y estado
#'   de integracion.
#' @export
verificar_ecosistema_expansion_semantica_ds <- function(incluir_internas = TRUE,
                                                        verificar_alternativas = TRUE) {
  paquetes <- data.frame(
    paquete = c("Lexico.DSNeuralRNAS", "PLN.DSNeuralRNAS", "UDTMT.DSNeuralRNAS", "ADTRTextual.DSNeuralRNAS"),
    rol = c("lexico_y_diccionarios", "intencion_y_preparacion_pln", "relaciones_udtmt", "analisis_adtr_textual"),
    funcion_clave = c("cargar_diccionarios_ds", "resolver_intencion_funcional_pln", "analizar_udtmt_ds", "analizar_semantica_formal_adtr_ds"),
    stringsAsFactors = FALSE
  )

  alternativas <- list(
    Lexico.DSNeuralRNAS = c("validar_diccionarios_ds", "resolver_forma_lexica_ds", "detectar_emergencia_semantica_ds"),
    PLN.DSNeuralRNAS = c("cargar_diccionarios_pln", "resolver_intencion_funcional_pln"),
    UDTMT.DSNeuralRNAS = c("analizar_texto_udtmt_ds", "construir_udtmt_ds", "probar_ejemplo_udtmt", "resumir_udtmt_ds"),
    ADTRTextual.DSNeuralRNAS = c("analizar_fuente_textual_adtr_ds", "resumir_analisis_fuente_textual_adtr_ds", "construir_respuesta_mejorada_adtr_textual_ds", "construir_semantica_respuesta_adtr_textual_ds", "construir_adtr_textual_ds")
  )

  disponible <- vapply(paquetes$paquete, requireNamespace, logical(1), quietly = TRUE)
  version <- vapply(seq_len(nrow(paquetes)), function(i) {
    if (!disponible[[i]]) return(NA_character_)
    as.character(utils::packageVersion(paquetes$paquete[[i]]))
  }, character(1))

  funcion_exportada <- vapply(seq_len(nrow(paquetes)), function(i) {
    if (!disponible[[i]]) return(FALSE)
    .exp_sem_funcion_exportada_v0174(paquetes$paquete[[i]], paquetes$funcion_clave[[i]])
  }, logical(1))

  funcion_interna <- vapply(seq_len(nrow(paquetes)), function(i) {
    if (!disponible[[i]] || !isTRUE(incluir_internas)) return(FALSE)
    .exp_sem_funcion_interna_v0174(paquetes$paquete[[i]], paquetes$funcion_clave[[i]])
  }, logical(1))

  alternativas_exportadas <- vapply(seq_len(nrow(paquetes)), function(i) {
    if (!disponible[[i]] || !isTRUE(verificar_alternativas)) return(NA_character_)
    pkg <- paquetes$paquete[[i]]
    alts <- alternativas[[pkg]]
    if (is.null(alts)) return(NA_character_)
    .exp_sem_pegar_no_vacio_v0174(alts[vapply(alts, function(f) .exp_sem_funcion_exportada_v0174(pkg, f), logical(1))])
  }, character(1))

  alternativas_internas <- vapply(seq_len(nrow(paquetes)), function(i) {
    if (!disponible[[i]] || !isTRUE(verificar_alternativas) || !isTRUE(incluir_internas)) return(NA_character_)
    pkg <- paquetes$paquete[[i]]
    alts <- alternativas[[pkg]]
    if (is.null(alts)) return(NA_character_)
    .exp_sem_pegar_no_vacio_v0174(alts[vapply(alts, function(f) .exp_sem_funcion_interna_v0174(pkg, f), logical(1))])
  }, character(1))

  tiene_alt_exportada <- !is.na(alternativas_exportadas) & nzchar(alternativas_exportadas)
  tiene_alt_interna <- !is.na(alternativas_internas) & nzchar(alternativas_internas)

  integracion <- character(nrow(paquetes))
  for (i in seq_len(nrow(paquetes))) {
    integracion[[i]] <- if (!disponible[[i]]) {
      "no_disponible"
    } else if (funcion_exportada[[i]]) {
      "disponible_exportada"
    } else if (funcion_interna[[i]]) {
      "disponible_interna"
    } else if (tiene_alt_exportada[[i]]) {
      "disponible_por_alternativa_exportada"
    } else if (tiene_alt_interna[[i]]) {
      "disponible_por_alternativa_interna"
    } else {
      "paquete_disponible_funcion_no_exportada"
    }
  }

  lectura <- ifelse(
    !disponible,
    "paquete no disponible en la sesion",
    ifelse(funcion_exportada,
           "paquete disponible con funcion clave exportada",
           ifelse(funcion_interna,
                  "paquete disponible con funcion clave interna no exportada",
                  ifelse(tiene_alt_exportada,
                         "paquete disponible con funcion alternativa exportada",
                         ifelse(tiene_alt_interna,
                                "paquete disponible con funcion alternativa interna",
                                "paquete disponible, pero no se detecto funcion clave ni alternativa")))))

  data.frame(
    paquete = paquetes$paquete,
    disponible = disponible,
    version = version,
    rol = paquetes$rol,
    funcion_clave = paquetes$funcion_clave,
    funcion_exportada = funcion_exportada,
    funcion_interna = funcion_interna,
    funciones_alternativas_exportadas = alternativas_exportadas,
    funciones_alternativas_internas = alternativas_internas,
    integracion = integracion,
    lectura = lectura,
    stringsAsFactors = FALSE
  )
}
