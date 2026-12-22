
# Acoplamiento v0.1.7.1 ------------------------------------------------------
# Correccion estructural: nucleo y apoyos se calculan en objetos separados.

.exp_sem_construir_apoyos_acoplados_v0171 <- function(fuente,
                                                       pregunta,
                                                       nucleo = data.frame(stringsAsFactors = FALSE),
                                                       incluir_inferidas = TRUE,
                                                       max_apoyos = 4) {
  apoyos_texto <- .exp_sem_apoyos_contextuales_desde_fuente(fuente, pregunta)
  apoyos_forzados <- .exp_sem_apoyos_contextuales_forzados_ds(fuente, pregunta)
  apoyo <- .exp_sem_unir_relaciones_acoplamiento_v017(apoyos_texto, apoyos_forzados)
  apoyo <- .exp_sem_empty_if_null(apoyo)
  if (!is.data.frame(apoyo) || nrow(apoyo) == 0) return(apoyo)

  if (!isTRUE(incluir_inferidas)) {
    calidad_tmp <- .exp_sem_col(apoyo, "calidad_extraccion", "")
    apoyo <- apoyo[is.na(calidad_tmp) | calidad_tmp != "inferida_por_medio_textual", , drop = FALSE]
  }
  if (!is.data.frame(apoyo) || nrow(apoyo) == 0) return(apoyo)

  apoyo <- .exp_sem_calcular_puntaje_acoplamiento_v017(apoyo, pregunta)
  apoyo <- .exp_sem_deduplicar_prioridad_v017(apoyo)

  clave_nucleo <- .exp_sem_clave_relacion_v017(nucleo)
  clave_apoyo <- .exp_sem_clave_relacion_v017(apoyo)
  if (length(clave_nucleo)) apoyo <- apoyo[!clave_apoyo %in% clave_nucleo, , drop = FALSE]
  if (!is.data.frame(apoyo) || nrow(apoyo) == 0) return(apoyo)

  calidad <- .exp_sem_col(apoyo, "calidad_extraccion", "")
  tipo <- .exp_sem_col(apoyo, "tipo_relacion", "")
  prioridad <- ifelse(tipo %in% c("generalidad", "especificacion"), 4,
                      ifelse(calidad %in% c("apoyo_contextual_textual", "apoyo_contextual_forzado"), 3,
                             ifelse(calidad == "inferida_por_medio_textual", 2, 1)))
  cobertura <- suppressWarnings(as.numeric(.exp_sem_col(apoyo, "focos_pregunta_cubiertos", 0)))
  cobertura[is.na(cobertura)] <- 0
  peso <- suppressWarnings(as.numeric(.exp_sem_col(apoyo, "peso_acoplamiento", 0)))
  peso[is.na(peso)] <- 0
  puntaje <- suppressWarnings(as.numeric(.exp_sem_col(apoyo, "puntaje_acoplamiento", 0)))
  puntaje[is.na(puntaje)] <- 0

  apoyo <- apoyo[order(-prioridad, -cobertura, -peso, -puntaje,
                       .exp_sem_col(apoyo, "origen", ""),
                       .exp_sem_col(apoyo, "destino", "")), , drop = FALSE]
  apoyo <- apoyo[seq_len(min(max_apoyos, nrow(apoyo))), , drop = FALSE]
  rownames(apoyo) <- NULL
  apoyo
}

#' Acoplar candidatos al analisis semantico en modo exploratorio
#'
#' Version estructural v0.1.7.1: separa nucleo, apoyos contextuales y relaciones usadas.
#' No consolida conocimiento ni modifica paquetes del ecosistema.
#'
#' @param fuente Texto fuente.
#' @param pregunta Pregunta del usuario.
#' @param diagnostico Resultado opcional de `analizar_expansion_semantica_ds()`.
#' @param paquete_integracion Resultado opcional de `generar_paquete_integracion_semantica_ds()`.
#' @param diccionarios Lista opcional de diccionarios para generar el diagnostico si no se entrega.
#' @param incluir_inferidas Si `TRUE`, incluye relaciones inferidas por medio textual como apoyo secundario.
#' @param estilo_respuesta `"formal"`, `"breve"` o `"trazable"`.
#' @return Lista con respuesta exploratoria, estado de validacion, nucleo, apoyos y trazabilidad.
#' @export
acoplar_candidatos_a_analisis_semantico_ds <- function(fuente,
                                                        pregunta,
                                                        diagnostico = NULL,
                                                        paquete_integracion = NULL,
                                                        diccionarios = NULL,
                                                        incluir_inferidas = TRUE,
                                                        estilo_respuesta = c("formal", "breve", "trazable")) {
  estilo_respuesta <- match.arg(estilo_respuesta)
  if (is.null(diagnostico)) {
    diagnostico <- analizar_expansion_semantica_ds(fuente = fuente, pregunta = pregunta, diccionarios = diccionarios)
  }
  if (is.null(paquete_integracion)) {
    if (is.list(diagnostico) && is.list(diagnostico$paquete_integracion)) {
      paquete_integracion <- diagnostico$paquete_integracion
    } else {
      paquete_integracion <- generar_paquete_integracion_semantica_ds(diagnostico)
    }
  }

  rel_base <- .exp_sem_relaciones_para_acoplar(diagnostico, paquete_integracion, incluir_inferidas = incluir_inferidas)
  rel_nucleo <- .exp_sem_seleccionar_nucleo_acoplado_v017(rel_base, pregunta)
  rel_nucleo <- .exp_sem_marcar_estado_acoplamiento_v017(rel_nucleo)

  rel_apoyo <- .exp_sem_construir_apoyos_acoplados_v0171(
    fuente = fuente,
    pregunta = pregunta,
    nucleo = rel_nucleo,
    incluir_inferidas = incluir_inferidas,
    max_apoyos = 4
  )
  rel_apoyo <- .exp_sem_marcar_estado_acoplamiento_v017(rel_apoyo)

  rel_usadas <- .exp_sem_unir_relaciones_acoplamiento_v017(rel_nucleo, rel_apoyo)
  rel_usadas <- .exp_sem_deduplicar_prioridad_v017(rel_usadas)
  rel_usadas <- .exp_sem_marcar_estado_acoplamiento_v017(rel_usadas)

  respuesta <- .exp_sem_respuesta_acoplada_v017(
    pregunta = pregunta,
    nucleo = rel_nucleo,
    apoyo = rel_apoyo,
    estilo = estilo_respuesta
  )

  pesos <- suppressWarnings(as.numeric(.exp_sem_col(rel_usadas, "peso_acoplamiento", NA_real_)))
  confianza <- if (length(pesos) && any(!is.na(pesos))) round(mean(pesos, na.rm = TRUE), 3) else 0
  peso_max <- if (length(pesos) && any(!is.na(pesos))) max(pesos, na.rm = TRUE) else 0
  estado <- if (nrow(.exp_sem_empty_if_null(rel_usadas)) == 0) {
    "sin_candidatos_suficientes"
  } else if (peso_max >= 0.75) {
    "exploratorio_con_candidatos_fuertes"
  } else {
    "exploratorio_con_candidatos"
  }

  lectura <- paste0(
    "Acoplamiento semantico exploratorio: se usaron ", nrow(.exp_sem_empty_if_null(rel_usadas)),
    " relaciones candidatas (", nrow(.exp_sem_empty_if_null(rel_nucleo)), " nucleares y ",
    nrow(.exp_sem_empty_if_null(rel_apoyo)), " de apoyo) con confianza media ", confianza,
    ". La salida no consolida conocimiento; queda pendiente de validacion completa."
  )

  out <- list(
    pregunta = pregunta,
    fuente = fuente,
    respuesta = respuesta,
    estado_validacion = estado,
    confianza_exploratoria = confianza,
    relaciones_usadas = rel_usadas,
    relaciones_nucleares_acopladas = rel_nucleo,
    relaciones_apoyo_acopladas = rel_apoyo,
    diagnostico = diagnostico,
    paquete_integracion = paquete_integracion,
    lectura = lectura
  )
  class(out) <- c("acoplamiento_semantico_ds", class(out))
  out
}
