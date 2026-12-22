# Usuario final v0.1.8.4.2 -------------------------------------------------
# Pulido final de articulos duplicados en respuestas directas y trazabilidad.
# Corrige casos como "la la perdida de cobertura vegetal" sin alterar la
# relacion seleccionada ni la separacion entre seleccionada/candidatas/descartadas.

.exp_sem_pulir_respuesta_usuario_v01842 <- function(x) {
  x <- .exp_sem_pulir_respuesta_usuario_v0184(x)
  x <- as.character(x)
  # Duplicaciones de articulos observadas cuando el sujeto ya viene articulado
  # por la frase de pregunta o por pulidos anteriores.
  x <- gsub("\\bla la perdida de cobertura vegetal\\b", "la perdida de cobertura vegetal", x)
  x <- gsub("\\bla la lluvia moderada\\b", "la lluvia moderada", x)
  x <- gsub("\\bla la conservacion de zonas verdes\\b", "la conservacion de zonas verdes", x)
  x <- gsub("\\bel el control oportuno\\b", "el control oportuno", x)
  x <- gsub("\\blos los arboles\\b", "los arboles", x)
  x <- gsub("\\bla la alimentacion saludable\\b", "la alimentacion saludable", x)
  x <- gsub("\\buna la alimentacion saludable\\b", "una alimentacion saludable", x)
  x <- gsub("\\bla la calidad ambiental\\b", "la calidad ambiental", x)
  x <- gsub("\\bla la humedad del suelo\\b", "la humedad del suelo", x)
  x <- gsub("\\bla la erosion\\b", "la erosion", x)
  x <- gsub("\\bla la temperatura local\\b", "la temperatura local", x)
  x <- .exp_sem_contraer_preposicion_articulo_usuario_v01827(x)
  x <- gsub("\\s+", " ", x)
  trimws(x)
}

#' Responder semanticamente a un usuario final
#'
#' Version 0.1.8.4.2. Mantiene la respuesta focalizada y la trazabilidad
#' separada, con pulido final de articulos duplicados.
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
      "Respuesta de usuario final construida con evidencia directa estrictamente focalizada por pregunta. Las relaciones directas candidatas se conservan separadas para trazabilidad."
    } else {
      "Respuesta de usuario final construida desde acoplamiento exploratorio."
    }
  )
  class(out) <- c("respuesta_usuario_expansion_semantica_ds", class(out))
  out
}
