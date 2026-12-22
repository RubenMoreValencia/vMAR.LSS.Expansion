# Usuario final v0.1.8.4.1 -------------------------------------------------
# En la salida detallada se separa la relacion usada como nucleo de las
# relaciones directas candidatas. Esto evita interpretar la lista completa de
# candidatos como si todos hubieran participado en la respuesta final.

.exp_sem_relacion_directa_seleccionada_usuario_v01841 <- function(rel_directas) {
  rel_directas <- .exp_sem_empty_if_null(rel_directas)
  if (!is.data.frame(rel_directas) || nrow(rel_directas) == 0) {
    return(rel_directas)
  }
  if (!"puntaje_usuario_final" %in% names(rel_directas)) rel_directas$puntaje_usuario_final <- 0
  rel_directas <- rel_directas[order(
    -suppressWarnings(as.numeric(.exp_sem_col(rel_directas, "puntaje_usuario_final", 0))),
    -suppressWarnings(as.numeric(.exp_sem_col(rel_directas, "puntaje_acoplamiento", 0))),
    -suppressWarnings(as.numeric(.exp_sem_col(rel_directas, "peso_acoplamiento", 0)))
  ), , drop = FALSE]
  if (nrow(rel_directas) == 0) return(rel_directas)
  score <- suppressWarnings(as.numeric(.exp_sem_col(rel_directas[1, , drop = FALSE], "puntaje_usuario_final", 0)))
  if (is.na(score) || score <= 0) {
    return(rel_directas[FALSE, , drop = FALSE])
  }
  rel_directas[1, , drop = FALSE]
}

.exp_sem_relaciones_directas_descartadas_usuario_v01841 <- function(rel_directas, seleccionada) {
  rel_directas <- .exp_sem_empty_if_null(rel_directas)
  seleccionada <- .exp_sem_empty_if_null(seleccionada)
  if (!is.data.frame(rel_directas) || nrow(rel_directas) == 0) return(rel_directas)
  if (!is.data.frame(seleccionada) || nrow(seleccionada) == 0) return(rel_directas)
  clave <- function(df) {
    paste(
      .exp_sem_norm_vec_v0183(.exp_sem_col(df, "origen", "")),
      .exp_sem_norm_vec_v0183(.exp_sem_col(df, "relacion", "")),
      .exp_sem_norm_vec_v0183(.exp_sem_col(df, "destino", "")),
      sep = "--"
    )
  }
  k_sel <- clave(seleccionada)[1]
  rel_directas[clave(rel_directas) != k_sel, , drop = FALSE]
}

#' Responder semanticamente a un usuario final
#'
#' Recibe una fuente textual y una pregunta, y devuelve una respuesta semantica
#' focalizada. Si `devolver_detalle = TRUE`, separa la relacion directa usada
#' como nucleo de las relaciones directas candidatas y descartadas.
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
  rel_directas_candidatas <- .exp_sem_relaciones_directas_usuario_ds(fuente, pregunta)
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
  respuesta <- .exp_sem_pulir_respuesta_usuario_v0184(respuesta)
  respuesta <- .exp_sem_filtrar_respuesta_usuario_por_pregunta_v01832(respuesta, pregunta)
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
      "Respuesta de usuario final construida con evidencia directa estrictamente focalizada por pregunta. Las relaciones directas candidatas se conservan separadas para trazabilidad."
    } else {
      "Respuesta de usuario final construida desde acoplamiento exploratorio."
    }
  )
  class(out) <- c("respuesta_usuario_expansion_semantica_ds", class(out))
  out
}
