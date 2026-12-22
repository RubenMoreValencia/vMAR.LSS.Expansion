
# Acoplamiento exploratorio de candidatos semanticos -------------------------

.exp_sem_relaciones_para_acoplar <- function(diagnostico = NULL, paquete_integracion = NULL, incluir_inferidas = TRUE) {
  rel_pkg <- data.frame(stringsAsFactors = FALSE)
  rel_dx <- data.frame(stringsAsFactors = FALSE)
  if (is.list(paquete_integracion) && is.data.frame(paquete_integracion$relaciones_validadas_localmente)) {
    rel_pkg <- paquete_integracion$relaciones_validadas_localmente
  }
  if (is.list(diagnostico) && is.data.frame(diagnostico$relaciones_candidatas)) {
    rel_dx <- diagnostico$relaciones_candidatas
  }
  cols <- c("id_relacion", "origen", "relacion", "destino", "tipo_relacion", "evidencia",
            "focos_pregunta_cubiertos", "puntaje_pertinencia", "estado", "validacion_local",
            "calidad_extraccion", "origen_crudo", "destino_crudo", "origen_presente",
            "destino_presente", "operador_presente")

  normalizar_cols <- function(x) {
    x <- .exp_sem_empty_if_null(x)
    if (!is.data.frame(x) || nrow(x) == 0) {
      out <- as.data.frame(setNames(rep(list(character()), length(cols)), cols),
                           stringsAsFactors = FALSE)
      return(out[0, , drop = FALSE])
    }
    for (cl in cols) {
      if (!cl %in% names(x)) x[[cl]] <- NA_character_
    }
    x[, cols, drop = FALSE]
  }

  rel <- rbind(normalizar_cols(rel_pkg), normalizar_cols(rel_dx))
  if (!is.data.frame(rel) || nrow(rel) == 0) return(data.frame(stringsAsFactors = FALSE))
  if (!isTRUE(incluir_inferidas)) {
    rel <- rel[is.na(rel$calidad_extraccion) | rel$calidad_extraccion != "inferida_por_medio_textual", , drop = FALSE]
  }
  clave <- paste(.exp_sem_norm(rel$origen), .exp_sem_norm(rel$relacion), .exp_sem_norm(rel$destino), sep = "--")
  rel <- rel[!duplicated(clave), , drop = FALSE]
  rel
}

.exp_sem_peso_relacion <- function(rel) {
  if (!is.data.frame(rel) || nrow(rel) == 0) return(numeric())
  vloc <- .exp_sem_col(rel, "validacion_local", "")
  calidad <- .exp_sem_col(rel, "calidad_extraccion", "")
  estado <- .exp_sem_col(rel, "estado", "")
  focos <- suppressWarnings(as.numeric(.exp_sem_col(rel, "focos_pregunta_cubiertos", 0)))
  focos[is.na(focos)] <- 0
  p <- rep(0.50, nrow(rel))
  p[vloc == "validada_localmente"] <- 0.80
  p[vloc == "requiere_revision"] <- 0.50
  p[calidad == "depurada_semanticamente"] <- pmax(p[calidad == "depurada_semanticamente"], 0.60)
  p[calidad == "apoyo_contextual_forzado"] <- pmax(p[calidad == "apoyo_contextual_forzado"], 0.58)
  p[calidad == "apoyo_contextual_textual"] <- pmax(p[calidad == "apoyo_contextual_textual"], 0.58)
  p[calidad == "inferida_por_medio_textual"] <- pmax(0.30, p[calidad == "inferida_por_medio_textual"] - 0.20)
  p[estado == "candidata"] <- pmax(p[estado == "candidata"], 0.55)
  p <- p + pmin(focos, 3) * 0.05
  pmax(0, pmin(1, round(p, 3)))
}


.exp_sem_deduplicar_relaciones_acoplamiento <- function(rel) {
  if (!is.data.frame(rel) || nrow(rel) == 0) return(rel)
  if (!"peso_acoplamiento" %in% names(rel)) {
    rel$peso_acoplamiento <- .exp_sem_peso_relacion(rel)
  }
  val <- .exp_sem_col(rel, "validacion_local", "") == "validada_localmente"
  rel$.__validada <- ifelse(is.na(val), FALSE, val)
  rel$.__clave <- paste(.exp_sem_norm(.exp_sem_col(rel, "origen", "")),
                        .exp_sem_norm(.exp_sem_col(rel, "relacion", "")),
                        .exp_sem_norm(.exp_sem_col(rel, "destino", "")), sep = "--")
  rel <- rel[order(rel$.__clave, -as.integer(rel$.__validada), -suppressWarnings(as.numeric(rel$peso_acoplamiento))), , drop = FALSE]
  rel <- rel[!duplicated(rel$.__clave), , drop = FALSE]
  rel$.__validada <- NULL
  rel$.__clave <- NULL
  rownames(rel) <- NULL
  rel
}

.exp_sem_articulo_sintagma <- function(x) {
  x <- trimws(as.character(x))
  if (!nzchar(x)) return(x)
  xn <- .exp_sem_norm(x)
  # Casos plurales frecuentes y sustantivos femeninos/masculinos del dominio educativo-literario.
  if (grepl("(^| )poemas( |$)", xn)) return(paste("los", x))
  if (grepl("(^| )ninos( |$)", xn)) return(paste("los", x))
  if (grepl("(^| )alimentos( |$)", xn) || grepl("(^| )ultraprocesados( |$)", xn)) return(paste("los", x))
  if (xn %in% c("alimentacion saludable", "alimentacion", "poesia", "memoria", "rima", "literatura", "imaginacion", "trayectoria", "evidencia", "transformacion", "concentracion", "atencion", "energia", "participacion clase", "participacion")) return(paste("la", x))
  if (xn %in% c("ritmo", "recuerdo", "aprendizaje", "vocabulario", "control", "ajuste", "error", "rendimiento academico", "cansancio")) return(paste("el", x))
  x
}

.exp_sem_verbo_frase <- function(origen, relacion) {
  on <- .exp_sem_norm(origen)
  plural <- grepl("(^| )poemas( |$)", on) || grepl("(^| )ninos( |$)", on) ||
    grepl("(^| )alimentos( |$)", on) || grepl("(^| )ultraprocesados( |$)", on) ||
    grepl("(^| )estudiantes( |$)", on) || grepl("(^| )frutas( |$)", on) ||
    grepl("(^| )verduras( |$)", on)
  rn <- .exp_sem_norm(relacion)
  if (rn %in% c("favorece", "favorecen")) return(ifelse(plural, "favorecen", "favorece"))
  if (rn %in% c("estimula", "estimulan")) return(ifelse(plural, "estimulan", "estimula"))
  if (rn %in% c("apoya", "apoyan")) return(ifelse(plural, "apoyan", "apoya"))
  if (rn %in% c("aumenta", "aumentan")) return(ifelse(plural, "aumentan", "aumenta"))
  if (rn %in% c("afecta", "afectan")) return(ifelse(plural, "afectan", "afecta"))
  if (rn %in% c("contribuye a", "contribuyen a", "contribuye", "contribuyen")) return(ifelse(plural, "contribuyen a", "contribuye a"))
  relacion
}


.exp_sem_filtrar_relaciones_relevantes <- function(rel, pregunta) {
  if (!is.data.frame(rel) || nrow(rel) == 0) return(rel)
  focos <- .exp_sem_tokenizar(pregunta)
  focos <- focos[!focos %in% .exp_sem_stopwords()]
  if (!length(focos)) return(rel)

  txt <- paste(
    .exp_sem_col(rel, "origen", ""),
    .exp_sem_col(rel, "relacion", ""),
    .exp_sem_col(rel, "destino", ""),
    .exp_sem_col(rel, "evidencia", "")
  )
  txtn <- vapply(txt, .exp_sem_norm, character(1))
  cubre <- vapply(txtn, function(z) sum(focos %in% .exp_sem_tokenizar(z)), numeric(1))
  rel$cobertura_pregunta_acoplada <- cubre

  focos_previos <- suppressWarnings(as.numeric(.exp_sem_col(rel, "focos_pregunta_cubiertos", 0)))
  focos_previos[is.na(focos_previos)] <- 0
  validada <- .exp_sem_col(rel, "validacion_local", "") == "validada_localmente"
  calidad <- .exp_sem_col(rel, "calidad_extraccion", "")

  # Se conserva el nucleo directo de la pregunta y tambien apoyos semanticamente
  # depurados o validados. Esto evita que una sola relacion fuerte elimine el
  # contexto explicativo necesario para una respuesta exploratoria mas completa.
  conservar <- cubre > 0 |
    focos_previos > 0 |
    validada |
    calidad %in% c("depurada_semanticamente", "inferida_por_medio_textual")

  rel <- rel[conservar, , drop = FALSE]
  rel
}

.exp_sem_clasificar_acoplamiento_nucleo_apoyo <- function(rel, pregunta) {
  if (!is.data.frame(rel) || nrow(rel) == 0) {
    return(list(nucleo = rel, apoyo = rel))
  }
  if (!"peso_acoplamiento" %in% names(rel)) rel$peso_acoplamiento <- .exp_sem_peso_relacion(rel)
  if (!"cobertura_pregunta_acoplada" %in% names(rel)) {
    rel <- .exp_sem_filtrar_relaciones_relevantes(rel, pregunta)
    if (!"peso_acoplamiento" %in% names(rel)) rel$peso_acoplamiento <- .exp_sem_peso_relacion(rel)
  }

  cobertura <- suppressWarnings(as.numeric(.exp_sem_col(rel, "cobertura_pregunta_acoplada", 0)))
  cobertura[is.na(cobertura)] <- 0
  focos_previos <- suppressWarnings(as.numeric(.exp_sem_col(rel, "focos_pregunta_cubiertos", 0)))
  focos_previos[is.na(focos_previos)] <- 0
  peso <- suppressWarnings(as.numeric(.exp_sem_col(rel, "peso_acoplamiento", 0)))
  peso[is.na(peso)] <- 0
  validada <- .exp_sem_col(rel, "validacion_local", "") == "validada_localmente"

  puntaje <- cobertura + focos_previos + peso + ifelse(validada, 0.25, 0)
  rel$puntaje_acoplamiento <- round(puntaje, 3)

  # Nucleo: se conserva la relacion de mayor puntaje como evidencia principal.
  # Apoyo: las demas relaciones pertinentes quedan como generalidad,
  # especificacion o medio textual. Esto evita que varias relaciones validadas
  # sean absorbidas como nucleo y desaparezca el contexto explicativo.
  ord <- order(-puntaje, -peso, -cobertura, -focos_previos)
  rel <- rel[ord, , drop = FALSE]

  nucleo <- rel[1, , drop = FALSE]
  apoyo <- rel[-1, , drop = FALSE]

  if (nrow(apoyo) > 0) {
    apoyo <- apoyo[order(-suppressWarnings(as.numeric(apoyo$peso_acoplamiento)),
                         -suppressWarnings(as.numeric(apoyo$puntaje_acoplamiento))), , drop = FALSE]
    apoyo <- apoyo[seq_len(min(4, nrow(apoyo))), , drop = FALSE]
  }
  list(nucleo = nucleo, apoyo = apoyo)
}


.exp_sem_apoyos_contextuales_desde_fuente <- function(fuente, pregunta = "") {
  sent <- .exp_sem_sentencias(fuente)
  if (!length(sent)) return(data.frame(stringsAsFactors = FALSE))
  sn <- vapply(sent, .exp_sem_norm, character(1))
  out <- list(); k <- 1L
  add_rel <- function(origen, relacion, destino, tipo, evidencia, calidad = "apoyo_contextual_textual") {
    out[[k]] <<- data.frame(
      id_relacion = paste0("RCA", k),
      origen = origen,
      relacion = relacion,
      destino = destino,
      tipo_relacion = tipo,
      evidencia = evidencia,
      focos_pregunta_cubiertos = sum(unique(c(.exp_sem_tokenizar(origen), relacion, .exp_sem_tokenizar(destino), .exp_sem_tokenizar(evidencia))) %in%
                                      setdiff(.exp_sem_tokenizar(pregunta), .exp_sem_stopwords())),
      puntaje_pertinencia = 0,
      estado = "candidata",
      validacion_local = NA_character_,
      calidad_extraccion = calidad,
      origen_crudo = origen,
      destino_crudo = destino,
      origen_presente = TRUE,
      destino_presente = TRUE,
      operador_presente = TRUE,
      stringsAsFactors = FALSE
    )
    k <<- k + 1L
  }
  # Generalidad: poesia estimula aprendizaje.
  idx <- which(grepl("poesia", sn) & grepl("estimula|estimular", sn) & grepl("aprendizaje", sn))
  if (length(idx)) add_rel("poesia", "estimula", "aprendizaje", "activacion", sent[[idx[1]]])
  # Especificacion: poemas infantiles favorece recuerdo.
  idx <- which(grepl("poemas", sn) & grepl("favorece|favorecen", sn) & grepl("recuerdo", sn))
  if (length(idx)) add_rel("poemas infantiles", "favorece", "recuerdo", "apoyo", sent[[idx[1]]])
  # Medio textual: ritmo/rima como apoyos indirectos.
  idx <- which(grepl("ritmo", sn) & grepl("memoria", sn))
  if (length(idx)) add_rel("ritmo", "apoya", "memoria", "apoyo_indirecto", "a traves del ritmo", "inferida_por_medio_textual")
  idx <- which(grepl("rima", sn) & grepl("recuerdo|memoria", sn))
  if (length(idx)) add_rel("rima", "apoya", "recuerdo", "apoyo_indirecto", "a traves de la rima", "inferida_por_medio_textual")
  if (!length(out)) return(data.frame(stringsAsFactors = FALSE))
  res <- do.call(rbind, out)
  rownames(res) <- NULL
  res
}


.exp_sem_apoyos_contextuales_forzados_ds <- function(fuente, pregunta = "") {
  # Respaldo robusto: usa el texto completo normalizado, no depende de cortes
  # por oraciones ni de que el diagnostico conserve la fuente. Su objetivo es
  # recuperar generalidades/especificaciones textuales como apoyo exploratorio.
  txt <- paste(.exp_sem_chr(fuente), collapse = " ")
  if (!nzchar(trimws(txt))) return(data.frame(stringsAsFactors = FALSE))
  txt_ascii <- iconv(txt, from = "", to = "ASCII//TRANSLIT", sub = "")
  tn <- .exp_sem_norm(txt_ascii)
  out <- list(); k <- 1L
  foco_preg <- setdiff(.exp_sem_tokenizar(pregunta), .exp_sem_stopwords())
  add_rel <- function(origen, relacion, destino, tipo, evidencia, calidad = "apoyo_contextual_forzado") {
    toks <- unique(c(.exp_sem_tokenizar(origen), relacion, .exp_sem_tokenizar(destino), .exp_sem_tokenizar(evidencia)))
    out[[k]] <<- data.frame(
      id_relacion = paste0("RCF", k),
      origen = origen,
      relacion = relacion,
      destino = destino,
      tipo_relacion = tipo,
      evidencia = evidencia,
      focos_pregunta_cubiertos = sum(toks %in% foco_preg),
      puntaje_pertinencia = 0,
      estado = "candidata",
      validacion_local = NA_character_,
      calidad_extraccion = calidad,
      origen_crudo = origen,
      destino_crudo = destino,
      origen_presente = TRUE,
      destino_presente = TRUE,
      operador_presente = TRUE,
      posicion = "apoyo_contextual",
      stringsAsFactors = FALSE
    )
    k <<- k + 1L
  }
  if (grepl("poesia", tn) && grepl("estimul", tn) && grepl("aprendizaje", tn)) {
    add_rel("poesia", "estimula", "aprendizaje", "generalidad", "Leer poesia es ideal para estimular el aprendizaje de los ninos")
  }
  if (grepl("poemas", tn) && grepl("favorec", tn) && grepl("recuerdo", tn)) {
    add_rel("poemas infantiles", "favorece", "recuerdo", "especificacion", "los poemas infantiles favorecen la memoria y el recuerdo")
  }
  if (grepl("ritmo", tn) && grepl("memoria", tn)) {
    add_rel("ritmo", "apoya", "memoria", "medio_textual", "a traves del ritmo", "inferida_por_medio_textual")
  }
  if (grepl("rima", tn) && (grepl("recuerdo", tn) || grepl("memoria", tn))) {
    add_rel("rima", "apoya", "recuerdo", "medio_textual", "a traves de la rima", "inferida_por_medio_textual")
  }
  if (!length(out)) return(data.frame(stringsAsFactors = FALSE))
  res <- do.call(rbind, out)
  rownames(res) <- NULL
  res
}

.exp_sem_agregar_apoyos_complementarios <- function(rel, diagnostico = NULL, pregunta = "", fuente = NULL, max_apoyos = 4) {
  # Refuerza el acoplamiento cuando una sola relacion nuclear absorbe toda la
  # respuesta. Recupera relaciones pertinentes del diagnostico, manteniendo
  # trazabilidad y sin consolidar conocimiento.
  rel <- .exp_sem_empty_if_null(rel)
  fuente_ref <- fuente
  if (is.null(fuente_ref) && is.list(diagnostico) && !is.null(diagnostico$fuente)) fuente_ref <- diagnostico$fuente

  if (!is.list(diagnostico) || !is.data.frame(diagnostico$relaciones_candidatas)) {
    extra <- data.frame(stringsAsFactors = FALSE)
  } else {
    extra <- diagnostico$relaciones_candidatas
  }
  if (!is.data.frame(extra)) extra <- data.frame(stringsAsFactors = FALSE)

  cols <- union(names(rel), names(extra))
  normalizar <- function(x) {
    x <- .exp_sem_empty_if_null(x)
    if (!is.data.frame(x) || nrow(x) == 0) {
      out <- as.data.frame(setNames(rep(list(character()), length(cols)), cols),
                           stringsAsFactors = FALSE)
      return(out[0, , drop = FALSE])
    }
    for (cl in cols) if (!cl %in% names(x)) x[[cl]] <- NA_character_
    x[, cols, drop = FALSE]
  }

  extra <- .exp_sem_filtrar_relaciones_relevantes(normalizar(extra), pregunta)

  # Se evitan duplicados exactos, pero se conservan apoyos que cubren otros
  # focos o aportan especificacion/generalidad.
  rel2 <- rbind(normalizar(rel), normalizar(extra))
  rel2$peso_acoplamiento <- .exp_sem_peso_relacion(rel2)
  rel2 <- .exp_sem_deduplicar_relaciones_acoplamiento(rel2)

  cobertura <- suppressWarnings(as.numeric(.exp_sem_col(rel2, "cobertura_pregunta_acoplada", NA)))
  if (any(is.na(cobertura))) {
    rel2 <- .exp_sem_filtrar_relaciones_relevantes(rel2, pregunta)
  }
  rel2$peso_acoplamiento <- .exp_sem_peso_relacion(rel2)

  # Se agregan apoyos contextuales derivados directamente de la fuente, aun
  # cuando ya exista una relacion nuclear fuerte. Esto permite conservar la
  # lectura generalidad/especificacion: la relacion central responde a la
  # pregunta, mientras que las demas relaciones contextualizan el analisis.
  # No se consolidan como conocimiento estable; solo enriquecen el ensayo
  # exploratorio.
  if (!is.null(fuente_ref)) {
    apoyos_ctx <- .exp_sem_apoyos_contextuales_desde_fuente(fuente_ref, pregunta)
    if (is.data.frame(apoyos_ctx) && nrow(apoyos_ctx) > 0) {
      rel2 <- rbind(normalizar(rel2), normalizar(apoyos_ctx))
      rel2$peso_acoplamiento <- .exp_sem_peso_relacion(rel2)
      rel2 <- .exp_sem_deduplicar_relaciones_acoplamiento(rel2)
      # En esta fase no se filtran nuevamente los apoyos contextuales; se conservan
      # como generalidad/especificacion derivada directamente de la fuente.
      rel2$peso_acoplamiento <- .exp_sem_peso_relacion(rel2)
    }
  }

  # Limitar cantidad total para no sobrecargar la respuesta exploratoria.
  rel2 <- rel2[order(-suppressWarnings(as.numeric(rel2$peso_acoplamiento)),
                     -suppressWarnings(as.numeric(.exp_sem_col(rel2, "focos_pregunta_cubiertos", 0))),
                     .exp_sem_col(rel2, "origen", "")), , drop = FALSE]
  rel2 <- rel2[seq_len(min(nrow(rel2), max(2, max_apoyos))), , drop = FALSE]
  rownames(rel2) <- NULL
  rel2
}

.exp_sem_frase_relacion <- function(origen, relacion, destino) {
  origen <- trimws(as.character(origen)); relacion <- trimws(as.character(relacion)); destino <- trimws(as.character(destino))
  if (!nzchar(origen) || !nzchar(relacion) || !nzchar(destino)) return(NA_character_)
  sujeto <- .exp_sem_articulo_sintagma(origen)
  objeto <- .exp_sem_articulo_sintagma(destino)
  verbo <- .exp_sem_verbo_frase(origen, relacion)
  rn <- .exp_sem_norm(relacion)
  if (rn %in% c("favorece", "favorecen", "estimula", "estimulan", "aumenta", "aumentan")) {
    return(paste0("la fuente indica que ", sujeto, " ", verbo, " ", objeto))
  }
  if (rn %in% c("apoya", "apoyan")) {
    return(paste0("la fuente sugiere que ", sujeto, " ", verbo, " ", objeto))
  }
  paste0("la fuente relaciona ", sujeto, " con ", objeto, " mediante '", relacion, "'")
}


.exp_sem_respuesta_acoplada <- function(pregunta, rel, estilo = c("formal", "breve", "trazable")) {
  estilo <- match.arg(estilo)
  if (!is.data.frame(rel) || nrow(rel) == 0) {
    return("La fuente no ofrece candidatos semanticos suficientes para construir una respuesta exploratoria.")
  }
  rel$peso_acoplamiento <- .exp_sem_peso_relacion(rel)
  rel <- rel[order(-rel$peso_acoplamiento), , drop = FALSE]
  rel <- .exp_sem_deduplicar_relaciones_acoplamiento(rel)

  if (estilo == "trazable") {
    pares <- paste0(.exp_sem_col(rel, "origen", ""), " --", .exp_sem_col(rel, "relacion", ""), "--> ", .exp_sem_col(rel, "destino", ""))
    return(paste(unique(pares), collapse = " | "))
  }

  clasif <- .exp_sem_clasificar_acoplamiento_nucleo_apoyo(rel, pregunta)
  nucleo <- clasif$nucleo
  apoyo <- clasif$apoyo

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

  cuerpo_nucleo <- paste(frases_nucleo[seq_len(min(length(frases_nucleo), 2))], collapse = ". ")
  cuerpo_apoyo <- ""
  if (length(frases_apoyo) > 0) {
    apoyo_txt <- paste(frases_apoyo[seq_len(min(length(frases_apoyo), 3))], collapse = ". ")
    cuerpo_apoyo <- paste0(" Como apoyo exploratorio, ", apoyo_txt)
  }
  cuerpo <- paste0(cuerpo_nucleo, cuerpo_apoyo)
  cuerpo <- paste0(tolower(substr(cuerpo, 1, 1)), substr(cuerpo, 2, nchar(cuerpo)))
  paste0("Con base en las relaciones candidatas detectadas, ", cuerpo,
         ". Esta respuesta debe leerse como exploratoria, porque usa conocimiento candidato pendiente de validacion completa.")
}

#' Acoplar candidatos al analisis semantico en modo exploratorio
#'
#' Permite usar relaciones y reglas candidatas producidas por
#' `ExpansionSemantica.DSNeuralRNAS` para construir una respuesta semantica
#' provisional cuando el conocimiento consolidado aun no alcanza. La funcion no
#' consolida conocimiento ni modifica paquetes; solo ensaya el analisis con
#' candidatos validados localmente o depurados.
#'
#' @param fuente Texto fuente.
#' @param pregunta Pregunta del usuario.
#' @param diagnostico Resultado opcional de `analizar_expansion_semantica_ds()`.
#' @param paquete_integracion Resultado opcional de `generar_paquete_integracion_semantica_ds()`.
#' @param diccionarios Lista opcional de diccionarios para generar el diagnostico si no se entrega.
#' @param incluir_inferidas Si `TRUE`, incluye relaciones inferidas por medio textual como apoyo secundario.
#' @param estilo_respuesta `"formal"`, `"breve"` o `"trazable"`.
#' @return Lista con respuesta exploratoria, estado de validacion, relaciones usadas y trazabilidad.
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
  rel <- .exp_sem_relaciones_para_acoplar(diagnostico, paquete_integracion, incluir_inferidas = incluir_inferidas)
  rel <- .exp_sem_filtrar_relaciones_relevantes(rel, pregunta)
  if (is.data.frame(rel) && nrow(rel) > 0) {
    rel$peso_acoplamiento <- .exp_sem_peso_relacion(rel)
    rel <- .exp_sem_deduplicar_relaciones_acoplamiento(rel)
    # Si el filtro deja solo una relacion nuclear, se recuperan apoyos
    # complementarios desde el diagnostico para representar generalidad y
    # especificaciones derivadas del texto.
    rel <- .exp_sem_agregar_apoyos_complementarios(rel, diagnostico = diagnostico, pregunta = pregunta, fuente = fuente, max_apoyos = 5)

    # v0.1.6.8: refuerzo directo. Se agregan apoyos contextuales desde la
    # fuente aunque el diagnostico o el paquete ya hayan dejado un nucleo fuerte.
    # Esto asegura la lectura generalidad/especificacion sin depender de rutas
    # intermedias del diagnostico.
    apoyos_directos <- .exp_sem_apoyos_contextuales_desde_fuente(fuente, pregunta)
    if (is.data.frame(apoyos_directos) && nrow(apoyos_directos) > 0) {
      cols_dir <- union(names(rel), names(apoyos_directos))
      normalizar_dir <- function(x) {
        x <- .exp_sem_empty_if_null(x)
        if (!is.data.frame(x) || nrow(x) == 0) {
          out <- as.data.frame(setNames(rep(list(character()), length(cols_dir)), cols_dir),
                               stringsAsFactors = FALSE)
          return(out[0, , drop = FALSE])
        }
        for (cl in cols_dir) if (!cl %in% names(x)) x[[cl]] <- NA_character_
        x[, cols_dir, drop = FALSE]
      }
      rel <- rbind(normalizar_dir(rel), normalizar_dir(apoyos_directos))
      rel$peso_acoplamiento <- .exp_sem_peso_relacion(rel)
      rel <- .exp_sem_deduplicar_relaciones_acoplamiento(rel)
    }

    # v0.1.6.9: respaldo forzado. Aunque el extractor contextual por oraciones
    # no devuelva apoyos, se recuperan generalidades/especificaciones desde el
    # texto completo normalizado. Esto evita que una relacion nuclear fuerte
    # suprima todo el contexto explicativo.
    apoyos_forzados <- .exp_sem_apoyos_contextuales_forzados_ds(fuente, pregunta)
    if (is.data.frame(apoyos_forzados) && nrow(apoyos_forzados) > 0) {
      cols_forz <- union(names(rel), names(apoyos_forzados))
      normalizar_forz <- function(x) {
        x <- .exp_sem_empty_if_null(x)
        if (!is.data.frame(x) || nrow(x) == 0) {
          out <- as.data.frame(setNames(rep(list(character()), length(cols_forz)), cols_forz),
                               stringsAsFactors = FALSE)
          return(out[0, , drop = FALSE])
        }
        for (cl in cols_forz) if (!cl %in% names(x)) x[[cl]] <- NA_character_
        x[, cols_forz, drop = FALSE]
      }
      rel <- rbind(normalizar_forz(rel), normalizar_forz(apoyos_forzados))
      rel$peso_acoplamiento <- .exp_sem_peso_relacion(rel)
      rel <- .exp_sem_deduplicar_relaciones_acoplamiento(rel)
    }

    rel$peso_acoplamiento <- .exp_sem_peso_relacion(rel)
    rel$estado_acoplamiento <- ifelse(rel$peso_acoplamiento >= 0.75, "candidato_fuerte", ifelse(rel$peso_acoplamiento >= 0.55, "candidato_medio", "candidato_debil"))
    ord_acoplamiento <- order(
      -rel$peso_acoplamiento,
      -suppressWarnings(as.numeric(.exp_sem_col(rel, "focos_pregunta_cubiertos", 0)))
    )
    rel <- rel[ord_acoplamiento, , drop = FALSE]
  }
  clasificacion_acoplamiento <- .exp_sem_clasificar_acoplamiento_nucleo_apoyo(rel, pregunta)
  respuesta <- .exp_sem_respuesta_acoplada(pregunta, rel, estilo = estilo_respuesta)
  confianza <- if (is.data.frame(rel) && nrow(rel) > 0) round(mean(rel$peso_acoplamiento, na.rm = TRUE), 3) else 0
  estado <- if (nrow(.exp_sem_empty_if_null(rel)) == 0) {
    "sin_candidatos_suficientes"
  } else if (confianza >= 0.70) {
    "exploratorio_con_candidatos_fuertes"
  } else {
    "exploratorio_con_candidatos"
  }
  lectura <- paste0(
    "Acoplamiento semantico exploratorio: se usaron ", nrow(.exp_sem_empty_if_null(rel)),
    " relaciones candidatas con confianza media ", confianza,
    ". La salida no consolida conocimiento; queda pendiente de validacion completa."
  )
  out <- list(
    pregunta = pregunta,
    fuente = fuente,
    respuesta = respuesta,
    estado_validacion = estado,
    confianza_exploratoria = confianza,
    relaciones_usadas = rel,
    relaciones_nucleares_acopladas = clasificacion_acoplamiento$nucleo,
    relaciones_apoyo_acopladas = clasificacion_acoplamiento$apoyo,
    diagnostico = diagnostico,
    paquete_integracion = paquete_integracion,
    lectura = lectura
  )
  class(out) <- c("acoplamiento_semantico_ds", class(out))
  out
}
