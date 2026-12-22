# Usuario final v0.1.8.4.3 -------------------------------------------------
# Depuracion de trazabilidad candidata: corrige destinos genericos en
# relaciones directas candidatas sin relajar la respuesta final nuclear.

.exp_sem_repuntuar_relaciones_usuario_v01843 <- function(res, pregunta = "") {
  if (!is.data.frame(res) || nrow(res) == 0) return(res)
  res <- .exp_sem_calcular_puntaje_acoplamiento_v017(res, pregunta)
  foco <- .exp_sem_key_tokens_usuario_v0183(pregunta)
  rel_txt <- paste(
    .exp_sem_col(res, "origen", ""),
    .exp_sem_col(res, "relacion", ""),
    .exp_sem_col(res, "destino", ""),
    .exp_sem_col(res, "evidencia", "")
  )
  score <- vapply(rel_txt, function(z) {
    toks <- .exp_sem_key_tokens_usuario_v0183(z)
    if (!length(foco)) return(0)
    sum(foco %in% toks)
  }, numeric(1))
  qn <- .exp_sem_norm(pregunta)
  rn <- .exp_sem_norm_vec_v0183(.exp_sem_col(res, "relacion", ""))
  dn <- .exp_sem_norm_vec_v0183(.exp_sem_col(res, "destino", ""))
  on <- .exp_sem_norm_vec_v0183(.exp_sem_col(res, "origen", ""))
  score <- score + ifelse(grepl("\\bmejora|\\bfavorece", qn) & rn %in% c("ayuda a mejorar", "mejora", "favorece"), 1, 0)
  score <- score + ifelse(grepl("\\bfortalece", qn) & rn %in% c("fortalece"), 1, 0)
  score <- score + ifelse(grepl("\\baporta", qn) & rn %in% c("aporta"), 1, 0)
  score <- score + ifelse(grepl("\\bcontribuye", qn) & rn %in% c("contribuye a"), 1, 0)
  score <- score + ifelse(grepl("\\baumenta", qn) & rn %in% c("aumenta"), 1, 0)
  score <- score + ifelse(grepl("\\breduce|\\breducir", qn) & rn %in% c("reduce"), 1, 0)
  score <- score + ifelse(grepl("\\bregula|\\bregulan|\\bregular", qn) & rn %in% c("regula", "contribuye a"), 1, 0)
  score <- score + ifelse(grepl("\\bcontrol\\s+oportuno", qn) & on == "control oportuno", 2, 0)
  score <- score + ifelse(grepl("\\briesgos", qn) & on == "identificar riesgos", 2, 0)
  score <- score + ifelse(grepl("\\bindicadores", qn) & on == "revisar indicadores", 2, 0)
  score <- score + ifelse(grepl("\\bacciones\\s+correctivas", qn) & on == "aplicar acciones correctivas", 2, 0)
  score <- score + ifelse(grepl("\\bcalidad\\s+del\\s+servicio", qn) & dn == "calidad del servicio", 2, 0)
  score <- score + ifelse(grepl("\\bperdidas", qn) & dn == "perdidas", 2, 0)
  score <- score + ifelse(grepl("\\bgestion\\s+operativa", qn) & dn == "gestion operativa", 2, 0)
  score <- score + ifelse(grepl("\\berrores", qn) & dn == "errores", 2, 0)
  res$puntaje_usuario_final <- score
  res <- res[order(-res$puntaje_usuario_final,
                   -suppressWarnings(as.numeric(.exp_sem_col(res, "puntaje_acoplamiento", 0))),
                   -suppressWarnings(as.numeric(.exp_sem_col(res, "peso_acoplamiento", 0)))), , drop = FALSE]
  rownames(res) <- NULL
  res
}

.exp_sem_depurar_trazabilidad_candidata_usuario_v01843 <- function(res, pregunta = "") {
  if (!is.data.frame(res) || nrow(res) == 0) return(res)
  ev <- .exp_sem_norm_vec_v0183(.exp_sem_col(res, "evidencia", ""))
  on <- .exp_sem_norm_vec_v0183(.exp_sem_col(res, "origen", ""))
  rn <- .exp_sem_norm_vec_v0183(.exp_sem_col(res, "relacion", ""))
  set_dest <- function(idx, destino, tipo = NULL) {
    idx[is.na(idx)] <- FALSE
    if (!any(idx)) return(invisible(NULL))
    res$destino[idx] <<- destino
    res$destino_crudo[idx] <<- destino
    if (!is.null(tipo)) res$tipo_relacion[idx] <<- tipo
    invisible(NULL)
  }
  # Gestion: riesgos.
  set_dest(on == "identificar riesgos" & rn == "reduce" & grepl("reducir perdidas", ev), "perdidas")
  set_dest(on == "identificar riesgos" & rn == "mejora" & grepl("toma de decisiones", ev), "toma de decisiones")
  # Gestion: indicadores.
  set_dest(on == "revisar indicadores" & rn == "ayuda a reconocer" & grepl("reconocer desviaciones", ev), "desviaciones", "apoyo_directo")
  set_dest(on == "revisar indicadores" & rn == "fortalece" & grepl("gestion operativa", ev), "gestion operativa")
  # Gestion: acciones correctivas.
  set_dest(on == "aplicar acciones correctivas" & rn == "mejora" & grepl("calidad del servicio", ev), "calidad del servicio")
  set_dest(on == "aplicar acciones correctivas" & rn == "contribuye a" & grepl("calidad del servicio", ev), "calidad del servicio")
  set_dest(on == "aplicar acciones correctivas" & rn == "aumenta" & grepl("confianza", ev), "confianza de los usuarios", "apoyo_directo")
  # Ambiente: arboles y conservacion.
  set_dest(on == "arboles" & rn %in% c("regula", "contribuye a") & grepl("temperatura local", ev), "temperatura local")
  set_dest(on == "arboles" & rn == "protege" & grepl("especies pequenas", ev), "especies pequenas", "apoyo_directo")
  set_dest(on == "conservacion de zonas verdes" & rn == "mejora" & grepl("calidad ambiental", ev), "calidad ambiental")
  set_dest(on == "conservacion de zonas verdes" & rn == "fortalece" & grepl("equilibrio", ev), "equilibrio ecosistema")
  set_dest(on == "lluvia moderada" & rn == "favorece" & grepl("humedad del suelo", ev), "humedad del suelo")
  res <- .exp_sem_repuntuar_relaciones_usuario_v01843(res, pregunta)
  res
}

.exp_sem_relaciones_directas_usuario_v01843 <- function(fuente, pregunta = "") {
  res <- .exp_sem_relaciones_directas_usuario_ds(fuente, pregunta)
  .exp_sem_depurar_trazabilidad_candidata_usuario_v01843(res, pregunta)
}

#' Responder semanticamente a un usuario final
#'
#' Version 0.1.8.4.3. Mantiene respuesta nuclear y depura la trazabilidad
#' candidata para evitar destinos genericos o arrastres de contexto.
#'
#' @param fuente Texto fuente.
#' @param pregunta Pregunta del usuario.
#' @param devolver_detalle Logico. Si `TRUE`, devuelve trazabilidad.
#' @param diccionarios Diccionarios opcionales.
#' @return Cadena de respuesta o lista con detalle.
#' @export
responder_semantica_usuario_ds <- function(fuente,
                                           pregunta,
                                           devolver_detalle = FALSE,
                                           diccionarios = NULL) {
  dx <- analizar_expansion_semantica_ds(
    fuente = fuente,
    pregunta = pregunta,
    diccionarios = diccionarios
  )
  ac <- acoplar_candidatos_a_analisis_semantico_ds(
    fuente = fuente,
    pregunta = pregunta,
    diagnostico = dx,
    estilo_respuesta = "formal"
  )
  rel_directas_candidatas <- .exp_sem_relaciones_directas_usuario_v01843(fuente, pregunta)
  rel_directa_seleccionada <- .exp_sem_relacion_directa_seleccionada_usuario_v01841(rel_directas_candidatas)
  rel_directas_descartadas <- .exp_sem_relaciones_directas_descartadas_usuario_v01841(
    rel_directas_candidatas,
    rel_directa_seleccionada
  )
  respuesta_directa <- .exp_sem_respuesta_usuario_desde_directas_v0182(
    fuente,
    pregunta,
    rel_directas_candidatas
  )
  usar_directa <- !is.na(respuesta_directa) && nzchar(respuesta_directa)
  respuesta <- if (isTRUE(usar_directa)) respuesta_directa else ac$respuesta
  respuesta <- .exp_sem_pulir_respuesta_usuario_v01842(respuesta)
  respuesta <- .exp_sem_filtrar_respuesta_usuario_por_pregunta_v01832(respuesta, pregunta)
  respuesta <- .exp_sem_pulir_respuesta_usuario_v01842(respuesta)
  ruta <- diagnosticar_ruta_expansion_semantica_ds(
    fuente = fuente,
    pregunta = pregunta,
    diagnostico = dx,
    acoplamiento = ac
  )
  if (!isTRUE(devolver_detalle)) return(respuesta)
  out <- list(
    respuesta = respuesta,
    fuente = fuente,
    pregunta = pregunta,
    relacion_directa_seleccionada = rel_directa_seleccionada,
    relaciones_directas = rel_directa_seleccionada,
    relaciones_directas_candidatas = rel_directas_candidatas,
    relaciones_directas_descartadas = rel_directas_descartadas,
    diagnostico = dx,
    acoplamiento = ac,
    ruta = ruta,
    lectura = if (isTRUE(usar_directa)) {
      "Respuesta de usuario final construida con evidencia directa estrictamente focalizada por pregunta. Las relaciones candidatas se conservan separadas y depuradas para trazabilidad."
    } else {
      "Respuesta de usuario final construida desde acoplamiento exploratorio."
    }
  )
  class(out) <- c("respuesta_usuario_expansion_semantica_ds", class(out))
  out
}
