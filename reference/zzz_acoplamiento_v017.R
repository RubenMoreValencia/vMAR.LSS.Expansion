# Acoplamiento v0.1.7.0 ------------------------------------------------------
# Esta version separa formalmente nucleo, apoyos contextuales y relaciones usadas.

.exp_sem_unir_relaciones_acoplamiento_v017 <- function(...) {
  piezas <- list(...)
  piezas <- lapply(piezas, .exp_sem_empty_if_null)
  piezas <- piezas[vapply(piezas, function(x) is.data.frame(x) && nrow(x) > 0, logical(1))]
  if (!length(piezas)) return(data.frame(stringsAsFactors = FALSE))
  cols <- unique(unlist(lapply(piezas, names), use.names = FALSE))
  normalizar <- function(x) {
    for (cl in cols) if (!cl %in% names(x)) x[[cl]] <- NA_character_
    x[, cols, drop = FALSE]
  }
  out <- do.call(rbind, lapply(piezas, normalizar))
  rownames(out) <- NULL
  out
}

.exp_sem_clave_relacion_v017 <- function(rel) {
  # v0.1.7.2: clave vectorizada por fila.
  # La version anterior usaba .exp_sem_norm() sobre columnas completas;
  # como .exp_sem_norm() colapsa vectores con paste(..., collapse = " "),
  # todas las filas quedaban con una unica clave y la deduplicacion eliminaba
  # las relaciones de apoyo.
  rel <- .exp_sem_empty_if_null(rel)
  if (!is.data.frame(rel) || nrow(rel) == 0) return(character())
  origen <- .exp_sem_col(rel, "origen", "")
  relacion <- .exp_sem_col(rel, "relacion", "")
  destino <- .exp_sem_col(rel, "destino", "")
  vapply(seq_len(nrow(rel)), function(i) {
    paste(.exp_sem_norm(origen[[i]]),
          .exp_sem_norm(relacion[[i]]),
          .exp_sem_norm(destino[[i]]),
          sep = "--")
  }, character(1))
}

.exp_sem_deduplicar_prioridad_v017 <- function(rel) {
  rel <- .exp_sem_empty_if_null(rel)
  if (!is.data.frame(rel) || nrow(rel) == 0) return(rel)
  if (!"peso_acoplamiento" %in% names(rel)) rel$peso_acoplamiento <- .exp_sem_peso_relacion(rel)
  if (!"puntaje_acoplamiento" %in% names(rel)) rel$puntaje_acoplamiento <- 0
  validada <- .exp_sem_col(rel, "validacion_local", "") == "validada_localmente"
  validada[is.na(validada)] <- FALSE
  rel$.__clave <- .exp_sem_clave_relacion_v017(rel)
  rel$.__validada <- as.integer(validada)
  rel$.__peso <- suppressWarnings(as.numeric(rel$peso_acoplamiento))
  rel$.__peso[is.na(rel$.__peso)] <- 0
  rel$.__puntaje <- suppressWarnings(as.numeric(rel$puntaje_acoplamiento))
  rel$.__puntaje[is.na(rel$.__puntaje)] <- 0
  rel <- rel[order(rel$.__clave, -rel$.__validada, -rel$.__peso, -rel$.__puntaje), , drop = FALSE]
  rel <- rel[!duplicated(rel$.__clave), , drop = FALSE]
  rel$.__clave <- NULL
  rel$.__validada <- NULL
  rel$.__peso <- NULL
  rel$.__puntaje <- NULL
  rownames(rel) <- NULL
  rel
}

.exp_sem_calcular_puntaje_acoplamiento_v017 <- function(rel, pregunta) {
  rel <- .exp_sem_empty_if_null(rel)
  if (!is.data.frame(rel) || nrow(rel) == 0) return(rel)
  if (!"cobertura_pregunta_acoplada" %in% names(rel)) {
    focos <- setdiff(.exp_sem_tokenizar(pregunta), .exp_sem_stopwords())
    txt <- paste(.exp_sem_col(rel, "origen", ""), .exp_sem_col(rel, "relacion", ""),
                 .exp_sem_col(rel, "destino", ""), .exp_sem_col(rel, "evidencia", ""))
    txtn <- vapply(txt, .exp_sem_norm, character(1))
    rel$cobertura_pregunta_acoplada <- vapply(txtn, function(z) {
      if (!length(focos)) return(0)
      sum(focos %in% .exp_sem_tokenizar(z))
    }, numeric(1))
  }
  rel$peso_acoplamiento <- .exp_sem_peso_relacion(rel)
  cobertura <- suppressWarnings(as.numeric(.exp_sem_col(rel, "cobertura_pregunta_acoplada", 0)))
  cobertura[is.na(cobertura)] <- 0
  focos_previos <- suppressWarnings(as.numeric(.exp_sem_col(rel, "focos_pregunta_cubiertos", 0)))
  focos_previos[is.na(focos_previos)] <- 0
  peso <- suppressWarnings(as.numeric(.exp_sem_col(rel, "peso_acoplamiento", 0)))
  peso[is.na(peso)] <- 0
  validada <- .exp_sem_col(rel, "validacion_local", "") == "validada_localmente"
  validada[is.na(validada)] <- FALSE
  calidad <- .exp_sem_col(rel, "calidad_extraccion", "")
  apoyo_ctx <- calidad %in% c("apoyo_contextual_textual", "apoyo_contextual_forzado", "inferida_por_medio_textual")
  rel$puntaje_acoplamiento <- round(cobertura + focos_previos + peso + ifelse(validada, 0.25, 0) + ifelse(apoyo_ctx, 0.10, 0), 3)
  rel
}

.exp_sem_seleccionar_nucleo_acoplado_v017 <- function(rel, pregunta) {
  rel <- .exp_sem_empty_if_null(rel)
  if (!is.data.frame(rel) || nrow(rel) == 0) return(rel)
  rel <- .exp_sem_filtrar_relaciones_relevantes(rel, pregunta)
  rel <- .exp_sem_calcular_puntaje_acoplamiento_v017(rel, pregunta)
  rel <- .exp_sem_deduplicar_prioridad_v017(rel)
  if (!is.data.frame(rel) || nrow(rel) == 0) return(rel)
  ord <- order(-suppressWarnings(as.numeric(rel$puntaje_acoplamiento)),
               -suppressWarnings(as.numeric(rel$peso_acoplamiento)),
               -suppressWarnings(as.numeric(.exp_sem_col(rel, "cobertura_pregunta_acoplada", 0))))
  rel <- rel[ord, , drop = FALSE]
  nucleo <- rel[1, , drop = FALSE]
  rownames(nucleo) <- NULL
  nucleo
}

.exp_sem_construir_apoyos_acoplados_v017 <- function(fuente,
                                                      pregunta,
                                                      diagnostico = NULL,
                                                      nucleo = data.frame(stringsAsFactors = FALSE),
                                                      incluir_inferidas = TRUE,
                                                      max_apoyos = 4) {
  apoyos_texto <- .exp_sem_apoyos_contextuales_desde_fuente(fuente, pregunta)
  apoyos_forzados <- .exp_sem_apoyos_contextuales_forzados_ds(fuente, pregunta)
  apoyos_diag <- data.frame(stringsAsFactors = FALSE)
  if (is.list(diagnostico) && is.data.frame(diagnostico$relaciones_candidatas)) {
    apoyos_diag <- diagnostico$relaciones_candidatas
  }
  apoyo <- .exp_sem_unir_relaciones_acoplamiento_v017(apoyos_texto, apoyos_forzados, apoyos_diag)
  apoyo <- .exp_sem_empty_if_null(apoyo)
  if (!is.data.frame(apoyo) || nrow(apoyo) == 0) return(apoyo)
  if (!isTRUE(incluir_inferidas)) {
    apoyo <- apoyo[is.na(.exp_sem_col(apoyo, "calidad_extraccion", NA_character_)) |
                     .exp_sem_col(apoyo, "calidad_extraccion", "") != "inferida_por_medio_textual", , drop = FALSE]
  }
  apoyo <- .exp_sem_calcular_puntaje_acoplamiento_v017(apoyo, pregunta)
  apoyo <- .exp_sem_deduplicar_prioridad_v017(apoyo)

  # Quitar relaciones identicas al nucleo, pero conservar generalidades,
  # especificaciones y medios textuales aunque no respondan directamente toda la pregunta.
  clave_nucleo <- .exp_sem_clave_relacion_v017(nucleo)
  clave_apoyo <- .exp_sem_clave_relacion_v017(apoyo)
  if (length(clave_nucleo)) apoyo <- apoyo[!clave_apoyo %in% clave_nucleo, , drop = FALSE]
  if (!is.data.frame(apoyo) || nrow(apoyo) == 0) return(apoyo)

  # Prioridad de apoyo: primero los apoyos contextuales textuales/forzados,
  # luego depurados del diagnostico; finalmente inferencias indirectas.
  calidad <- .exp_sem_col(apoyo, "calidad_extraccion", "")
  prioridad_calidad <- ifelse(calidad %in% c("apoyo_contextual_textual", "apoyo_contextual_forzado"), 3,
                              ifelse(calidad == "depurada_semanticamente", 2,
                                     ifelse(calidad == "inferida_por_medio_textual", 1, 1)))
  cobertura <- suppressWarnings(as.numeric(.exp_sem_col(apoyo, "focos_pregunta_cubiertos", 0)))
  cobertura[is.na(cobertura)] <- 0
  peso <- suppressWarnings(as.numeric(.exp_sem_col(apoyo, "peso_acoplamiento", 0)))
  peso[is.na(peso)] <- 0
  apoyo <- apoyo[order(-prioridad_calidad, -cobertura, -peso,
                       .exp_sem_col(apoyo, "origen", ""), .exp_sem_col(apoyo, "destino", "")), , drop = FALSE]
  apoyo <- apoyo[seq_len(min(max_apoyos, nrow(apoyo))), , drop = FALSE]
  rownames(apoyo) <- NULL
  apoyo
}

.exp_sem_marcar_estado_acoplamiento_v017 <- function(rel) {
  rel <- .exp_sem_empty_if_null(rel)
  if (!is.data.frame(rel) || nrow(rel) == 0) return(rel)
  rel$peso_acoplamiento <- .exp_sem_peso_relacion(rel)
  rel$estado_acoplamiento <- ifelse(
    suppressWarnings(as.numeric(rel$peso_acoplamiento)) >= 0.75,
    "candidato_fuerte",
    ifelse(suppressWarnings(as.numeric(rel$peso_acoplamiento)) >= 0.55,
           "candidato_medio", "candidato_debil")
  )
  rel
}

.exp_sem_respuesta_acoplada_v017 <- function(pregunta,
                                             nucleo,
                                             apoyo,
                                             estilo = c("formal", "breve", "trazable")) {
  estilo <- match.arg(estilo)
  nucleo <- .exp_sem_empty_if_null(nucleo)
  apoyo <- .exp_sem_empty_if_null(apoyo)
  rel <- .exp_sem_unir_relaciones_acoplamiento_v017(nucleo, apoyo)
  if (!is.data.frame(rel) || nrow(rel) == 0) {
    return("La fuente no ofrece candidatos semanticos suficientes para construir una respuesta exploratoria.")
  }
  if (estilo == "trazable") {
    pares <- paste0(.exp_sem_col(rel, "origen", ""), " --", .exp_sem_col(rel, "relacion", ""), "--> ", .exp_sem_col(rel, "destino", ""))
    return(paste(unique(pares), collapse = " | "))
  }
  frases_nucleo <- mapply(.exp_sem_frase_relacion,
                          .exp_sem_col(nucleo, "origen", ""),
                          .exp_sem_col(nucleo, "relacion", ""),
                          .exp_sem_col(nucleo, "destino", ""),
                          USE.NAMES = FALSE)
  frases_apoyo <- mapply(.exp_sem_frase_relacion,
                         .exp_sem_col(apoyo, "origen", ""),
                         .exp_sem_col(apoyo, "relacion", ""),
                         .exp_sem_col(apoyo, "destino", ""),
                         USE.NAMES = FALSE)
  frases_nucleo <- unique(frases_nucleo[!is.na(frases_nucleo) & nzchar(frases_nucleo)])
  frases_apoyo <- unique(frases_apoyo[!is.na(frases_apoyo) & nzchar(frases_apoyo)])
  if (!length(frases_nucleo) && !length(frases_apoyo)) {
    return("La fuente no ofrece candidatos semanticos suficientes para construir una respuesta exploratoria.")
  }
  if (estilo == "breve") {
    frases <- c(frases_nucleo, frases_apoyo)
    cuerpo <- paste(frases[seq_len(min(length(frases), 2))], collapse = ". ")
    cuerpo <- paste0(toupper(substr(cuerpo, 1, 1)), substr(cuerpo, 2, nchar(cuerpo)))
    return(paste0(cuerpo, "."))
  }
  .limpiar_frase <- function(x) {
    x <- trimws(as.character(x))
    x <- gsub("\\s+", " ", x)
    x <- gsub("\\.+$", "", x)
    x
  }
  .capitalizar <- function(x) {
    x <- trimws(as.character(x))
    if (!nzchar(x)) return(x)
    paste0(toupper(substr(x, 1, 1)), substr(x, 2, nchar(x)))
  }
  .suavizar_apoyo <- function(x) {
    x <- .limpiar_frase(x)
    x <- sub("^la fuente indica que ", "tambien se observa que ", x)
    x <- sub("^la fuente sugiere que ", "tambien se sugiere que ", x)
    x <- sub("^la fuente relaciona ", "tambien se relaciona ", x)
    x
  }

  frases_nucleo <- .limpiar_frase(frases_nucleo)
  frases_apoyo <- .limpiar_frase(frases_apoyo)
  frases_nucleo <- unique(frases_nucleo[nzchar(frases_nucleo)])
  frases_apoyo <- unique(frases_apoyo[nzchar(frases_apoyo)])

  cuerpo_nucleo <- paste(frases_nucleo[seq_len(min(length(frases_nucleo), 2))], collapse = ". ")
  cuerpo_nucleo <- .limpiar_frase(cuerpo_nucleo)

  cuerpo_apoyo <- ""
  if (length(frases_apoyo) > 0) {
    frases_apoyo <- vapply(frases_apoyo, .suavizar_apoyo, character(1))
    apoyo_txt <- paste(frases_apoyo[seq_len(min(length(frases_apoyo), 3))], collapse = "; ")
    apoyo_txt <- .limpiar_frase(apoyo_txt)
    cuerpo_apoyo <- paste0(". Como apoyo exploratorio, ", apoyo_txt)
  }

  cuerpo <- paste0(cuerpo_nucleo, cuerpo_apoyo)
  cuerpo <- .limpiar_frase(cuerpo)
  cuerpo <- paste0(tolower(substr(cuerpo, 1, 1)), substr(cuerpo, 2, nchar(cuerpo)))
  paste0("Con base en las relaciones candidatas detectadas, ", cuerpo,
         ". Esta respuesta debe leerse como exploratoria, porque usa conocimiento candidato pendiente de validacion completa.")
}

#' Acoplar candidatos al analisis semantico en modo exploratorio
#'
#' Version 0.1.7.3: separa explicitamente relaciones nucleares, apoyos
#' contextuales y relaciones usadas. Los apoyos no se filtran con el mismo
#' criterio del nucleo, porque su funcion es ampliar, contextualizar o
#' especificar la respuesta, no sustituir la evidencia principal.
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

  rel_apoyo <- .exp_sem_construir_apoyos_acoplados_v017(
    fuente = fuente,
    pregunta = pregunta,
    diagnostico = diagnostico,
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

#' Verificar disponibilidad de librerias del ecosistema semantico DSNeuralRNAS
#'
#' Revisa de forma no invasiva si las librerias Lexico, PLN, UDTMT y
#' ADTRTextual estan disponibles en la sesion. No instala ni carga paquetes;
#' solo reporta disponibilidad, version y funciones clave exportadas cuando
#' existen. Esto permite validar si `ExpansionSemantica.DSNeuralRNAS` puede
#' acoplarse al ecosistema cuando se requiera.
#'
#' @return Data frame con paquete, disponible, version, rol y funciones clave.
#' @export
verificar_ecosistema_expansion_semantica_ds <- function() {
  paquetes <- data.frame(
    paquete = c("Lexico.DSNeuralRNAS", "PLN.DSNeuralRNAS", "UDTMT.DSNeuralRNAS", "ADTRTextual.DSNeuralRNAS"),
    rol = c("lexico_y_diccionarios", "intencion_y_preparacion_pln", "relaciones_udtmt", "analisis_adtr_textual"),
    funcion_clave = c("cargar_diccionarios_ds", "resolver_intencion_funcional_pln", "analizar_udtmt_ds", "analizar_semantica_formal_adtr_ds"),
    stringsAsFactors = FALSE
  )
  disponible <- vapply(paquetes$paquete, requireNamespace, logical(1), quietly = TRUE)
  version <- vapply(seq_len(nrow(paquetes)), function(i) {
    if (!disponible[[i]]) return(NA_character_)
    as.character(utils::packageVersion(paquetes$paquete[[i]]))
  }, character(1))
  funcion_exportada <- vapply(seq_len(nrow(paquetes)), function(i) {
    if (!disponible[[i]]) return(FALSE)
    paquetes$funcion_clave[[i]] %in% getNamespaceExports(paquetes$paquete[[i]])
  }, logical(1))
  data.frame(
    paquete = paquetes$paquete,
    disponible = disponible,
    version = version,
    rol = paquetes$rol,
    funcion_clave = paquetes$funcion_clave,
    funcion_exportada = funcion_exportada,
    integracion = ifelse(disponible & funcion_exportada, "disponible", ifelse(disponible, "paquete_disponible_funcion_no_exportada", "no_disponible")),
    stringsAsFactors = FALSE
  )
}
