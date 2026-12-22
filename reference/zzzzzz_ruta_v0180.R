# Ruta operativa v0.1.8.0 --------------------------------------------------

.exp_sem_valor_nrow_v0180 <- function(x) {
  if (is.data.frame(x)) return(nrow(x))
  0L
}

.exp_sem_sum_estado_v0180 <- function(x, columna = "validacion_local", valores = "validada_localmente") {
  if (!is.data.frame(x) || !nrow(x) || !columna %in% names(x)) return(0L)
  sum(x[[columna]] %in% valores, na.rm = TRUE)
}

.exp_sem_texto_no_vacio_v0180 <- function(x) {
  x <- as.character(x)
  any(!is.na(x) & nzchar(trimws(x)))
}

.exp_sem_respuesta_adtr_suficiente_v0180 <- function(respuesta_adtr = NULL, nivel_adtr = NULL) {
  if (!is.null(nivel_adtr)) {
    nivel <- tolower(trimws(as.character(nivel_adtr)[[1]]))
    if (nivel %in% c("suficiente", "amplia", "alta", "consolidada", "formal")) return(TRUE)
    if (nivel %in% c("incompleta", "parcial", "insuficiente", "sin_respuesta")) return(FALSE)
  }
  if (is.null(respuesta_adtr)) return(FALSE)
  txt <- paste(as.character(respuesta_adtr), collapse = " ")
  txt_norm <- tolower(iconv(txt, from = "", to = "ASCII//TRANSLIT"))
  if (!nzchar(trimws(txt_norm))) return(FALSE)
  patrones_no <- c(
    "no ofrece", "no hay", "no se detect", "no permite", "insuficient",
    "sin relaciones", "no existe evidencia", "no fue posible"
  )
  if (any(vapply(patrones_no, grepl, logical(1), x = txt_norm, fixed = TRUE))) return(FALSE)
  nchar(txt_norm) >= 80
}

.exp_sem_clasificar_ruta_v0180 <- function(n_lex,
                                           n_rel_val,
                                           n_reg_val,
                                           n_nucleo,
                                           n_apoyo,
                                           confianza,
                                           respuesta_adtr_suficiente = FALSE,
                                           ecosistema = NULL) {
  if (isTRUE(respuesta_adtr_suficiente)) {
    return(c(
      ruta = "usar_adtr_textual",
      prioridad = "baja",
      destino = "ADTRTextual.DSNeuralRNAS",
      motivo = "Existe una respuesta consolidada o suficiente; no se requiere expansion exploratoria."
    ))
  }

  if (n_nucleo >= 1L && is.finite(confianza) && confianza >= 0.65) {
    return(c(
      ruta = "usar_acoplamiento_exploratorio",
      prioridad = "media",
      destino = "ExpansionSemantica.DSNeuralRNAS",
      motivo = "Hay nucleo candidato y confianza exploratoria suficiente para responder sin consolidar conocimiento."
    ))
  }

  if (n_rel_val >= 1L || n_reg_val >= 1L) {
    return(c(
      ruta = "preparar_paquete_integracion",
      prioridad = "media_alta",
      destino = "UDTMT.DSNeuralRNAS / ADTRTextual.DSNeuralRNAS",
      motivo = "Existen relaciones o reglas con validacion local; conviene preparar revision controlada."
    ))
  }

  if (n_lex >= 3L) {
    return(c(
      ruta = "recomendar_expansion_lexica",
      prioridad = "alta",
      destino = "Lexico.DSNeuralRNAS",
      motivo = "Predominan terminos candidatos o debilmente conectados; primero conviene fortalecer el lexico."
    ))
  }

  c(
    ruta = "revision_manual",
    prioridad = "media",
    destino = "revision_semantica",
    motivo = "No hay evidencia suficiente para acoplar ni integrar automaticamente; se requiere revision."
  )
}

.exp_sem_resumir_ecosistema_v0180 <- function(ecosistema) {
  if (!is.data.frame(ecosistema) || !nrow(ecosistema)) {
    return(data.frame(
      paquetes = 0L,
      disponibles = 0L,
      integraciones_operativas = 0L,
      lectura = "No se recibio verificacion de ecosistema.",
      stringsAsFactors = FALSE
    ))
  }
  ok <- ecosistema$integracion %in% c(
    "disponible_exportada",
    "disponible_interna",
    "disponible_por_alternativa_exportada",
    "disponible_por_alternativa_interna"
  )
  data.frame(
    paquetes = nrow(ecosistema),
    disponibles = sum(ecosistema$disponible, na.rm = TRUE),
    integraciones_operativas = sum(ok, na.rm = TRUE),
    lectura = paste0(
      "Ecosistema verificado: ", sum(ecosistema$disponible, na.rm = TRUE),
      " de ", nrow(ecosistema), " paquetes disponibles; ", sum(ok, na.rm = TRUE),
      " con integracion operativa por funcion clave o alternativa."
    ),
    stringsAsFactors = FALSE
  )
}

#' Diagnosticar ruta de expansion semantica dentro del ecosistema
#'
#' Decide una ruta operativa despues de analizar una fuente y una pregunta. La
#' funcion no consolida conocimiento ni modifica paquetes; organiza una decision
#' trazable para saber si conviene usar analisis consolidado, acoplamiento
#' exploratorio, preparar integracion, fortalecer lexico o solicitar revision.
#'
#' @param fuente Texto fuente.
#' @param pregunta Pregunta sobre la fuente.
#' @param diagnostico Diagnostico opcional generado por
#'   `analizar_expansion_semantica_ds()`.
#' @param acoplamiento Resultado opcional de
#'   `acoplar_candidatos_a_analisis_semantico_ds()`.
#' @param respuesta_adtr Respuesta consolidada opcional generada por
#'   ADTRTextual u otra capa del ecosistema.
#' @param nivel_adtr Nivel opcional de suficiencia de la respuesta consolidada.
#' @param ecosistema Verificacion opcional generada por
#'   `verificar_ecosistema_expansion_semantica_ds()`.
#' @param diccionarios Diccionarios opcionales para el diagnostico.
#' @return Lista con ruta, resumen, componentes, recomendacion y lectura.
#' @export
 diagnosticar_ruta_expansion_semantica_ds <- function(fuente,
                                                       pregunta,
                                                       diagnostico = NULL,
                                                       acoplamiento = NULL,
                                                       respuesta_adtr = NULL,
                                                       nivel_adtr = NULL,
                                                       ecosistema = NULL,
                                                       diccionarios = NULL) {
  if (missing(fuente) || missing(pregunta)) {
    stop("Debe indicar fuente y pregunta.")
  }

  if (is.null(diagnostico)) {
    diagnostico <- analizar_expansion_semantica_ds(
      fuente = fuente,
      pregunta = pregunta,
      diccionarios = diccionarios
    )
  }

  if (is.null(acoplamiento)) {
    acoplamiento <- tryCatch(
      acoplar_candidatos_a_analisis_semantico_ds(
        fuente = fuente,
        pregunta = pregunta,
        diagnostico = diagnostico,
        estilo_respuesta = "formal"
      ),
      error = function(e) list(error = conditionMessage(e))
    )
  }

  if (is.null(ecosistema)) {
    ecosistema <- tryCatch(
      verificar_ecosistema_expansion_semantica_ds(),
      error = function(e) data.frame()
    )
  }

  n_lex <- .exp_sem_valor_nrow_v0180(diagnostico$terminos_candidatos)
  n_rel <- .exp_sem_valor_nrow_v0180(diagnostico$relaciones_candidatas)
  n_reg <- .exp_sem_valor_nrow_v0180(diagnostico$reglas_candidatas)
  n_rel_val <- .exp_sem_sum_estado_v0180(diagnostico$validacion$relaciones_validadas)
  n_reg_val <- .exp_sem_sum_estado_v0180(diagnostico$validacion$reglas_validadas)
  n_nucleo <- .exp_sem_valor_nrow_v0180(acoplamiento$relaciones_nucleares_acopladas)
  n_apoyo <- .exp_sem_valor_nrow_v0180(acoplamiento$relaciones_apoyo_acopladas)
  n_usadas <- .exp_sem_valor_nrow_v0180(acoplamiento$relaciones_usadas)
  confianza <- suppressWarnings(as.numeric(acoplamiento$confianza_exploratoria[[1]]))
  if (!length(confianza) || !is.finite(confianza)) {
    pesos <- suppressWarnings(as.numeric(acoplamiento$relaciones_usadas$peso_acoplamiento))
    confianza <- if (length(pesos) && any(is.finite(pesos))) round(mean(pesos[is.finite(pesos)]), 3) else 0
  }

  adtr_suf <- .exp_sem_respuesta_adtr_suficiente_v0180(respuesta_adtr, nivel_adtr)
  ruta_vec <- .exp_sem_clasificar_ruta_v0180(
    n_lex = n_lex,
    n_rel_val = n_rel_val,
    n_reg_val = n_reg_val,
    n_nucleo = n_nucleo,
    n_apoyo = n_apoyo,
    confianza = confianza,
    respuesta_adtr_suficiente = adtr_suf,
    ecosistema = ecosistema
  )

  ruta <- data.frame(
    ruta = unname(ruta_vec[["ruta"]]),
    prioridad = unname(ruta_vec[["prioridad"]]),
    destino_sugerido = unname(ruta_vec[["destino"]]),
    motivo = unname(ruta_vec[["motivo"]]),
    stringsAsFactors = FALSE
  )

  resumen <- data.frame(
    indicador = c(
      "terminos_candidatos", "relaciones_candidatas", "reglas_candidatas",
      "relaciones_validadas_localmente", "reglas_validadas_localmente",
      "relaciones_nucleares_acopladas", "relaciones_apoyo_acopladas",
      "relaciones_usadas", "confianza_exploratoria"
    ),
    valor = c(n_lex, n_rel, n_reg, n_rel_val, n_reg_val, n_nucleo, n_apoyo, n_usadas, confianza),
    stringsAsFactors = FALSE
  )

  acciones <- data.frame(
    orden = seq_len(4),
    accion = c(
      "conservar_trazabilidad",
      if (ruta$ruta[[1]] == "usar_acoplamiento_exploratorio") "usar_respuesta_exploratoria" else "revisar_respuesta_consolidada",
      if (n_rel_val + n_reg_val > 0) "preparar_paquete_integracion" else "observar_candidatos",
      "validar_con_devtools_en_paquetes_destino"
    ),
    detalle = c(
      "Mantener separados conocimiento consolidado, candidato y apoyo exploratorio.",
      "Usar la ruta sugerida sin consolidar automaticamente nuevos terminos o relaciones.",
      "Solo pasar a integracion si hay evidencia local y pruebas sugeridas suficientes.",
      "Antes de consolidar, ejecutar documentacion, carga, pruebas e instalacion controlada."
    ),
    stringsAsFactors = FALSE
  )

  eco_resumen <- .exp_sem_resumir_ecosistema_v0180(ecosistema)
  lectura <- paste0(
    "Ruta de expansion semantica: ", ruta$ruta[[1]],
    " (prioridad ", ruta$prioridad[[1]], "). ", ruta$motivo[[1]],
    " Se detectaron ", n_lex, " terminos candidatos, ", n_rel_val,
    " relaciones validadas localmente, ", n_nucleo, " relaciones nucleares y ",
    n_apoyo, " apoyos contextuales. La decision no consolida conocimiento; orienta el siguiente paso dentro del ecosistema."
  )

  out <- list(
    ruta = ruta,
    resumen = resumen,
    acciones_sugeridas = acciones,
    diagnostico = diagnostico,
    acoplamiento = acoplamiento,
    ecosistema = ecosistema,
    resumen_ecosistema = eco_resumen,
    lectura = lectura
  )
  class(out) <- c("ruta_expansion_semantica_ds", class(out))
  out
}

#' Generar reporte de ecosistema e integracion semantica
#'
#' Integra en un objeto de reporte la verificacion del ecosistema y, si se
#' entrega, una ruta de expansion semantica. Es un reporte operativo: no instala,
#' no modifica paquetes y no consolida conocimiento candidato.
#'
#' @param ruta Resultado opcional de `diagnosticar_ruta_expansion_semantica_ds()`.
#' @param ecosistema Resultado opcional de
#'   `verificar_ecosistema_expansion_semantica_ds()`.
#' @return Lista con ecosistema, resumen, ruta y lectura.
#' @export
 generar_reporte_ecosistema_integracion_ds <- function(ruta = NULL, ecosistema = NULL) {
  if (is.null(ecosistema)) {
    ecosistema <- if (is.list(ruta) && is.data.frame(ruta$ecosistema)) {
      ruta$ecosistema
    } else {
      verificar_ecosistema_expansion_semantica_ds()
    }
  }
  resumen_eco <- .exp_sem_resumir_ecosistema_v0180(ecosistema)
  resumen_ruta <- if (is.list(ruta) && is.data.frame(ruta$ruta)) ruta$ruta else data.frame()
  acciones <- if (is.list(ruta) && is.data.frame(ruta$acciones_sugeridas)) ruta$acciones_sugeridas else data.frame()
  lectura_ruta <- if (is.list(ruta) && !is.null(ruta$lectura)) as.character(ruta$lectura[[1]]) else "No se recibio ruta de expansion semantica."

  lectura <- paste0(
    resumen_eco$lectura[[1]], " ", lectura_ruta,
    " El reporte es informativo y mantiene la integracion como proceso controlado."
  )

  list(
    ecosistema = ecosistema,
    resumen_ecosistema = resumen_eco,
    ruta = resumen_ruta,
    acciones_sugeridas = acciones,
    lectura = lectura
  )
}
