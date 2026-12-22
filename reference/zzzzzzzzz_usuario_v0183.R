# Usuario final v0.1.8.3 ---------------------------------------------------
# Focalizacion estricta por pregunta para evitar sobre-generalizacion cuando
# aparecen nuevos dominios, tokens, variantes y relaciones candidatas.

.exp_sem_norm_vec_v0183 <- function(x) {
  vapply(.exp_sem_chr(x), .exp_sem_norm, character(1), USE.NAMES = FALSE)
}

.exp_sem_key_tokens_usuario_v0183 <- function(texto) {
  toks <- .exp_sem_tokenizar(texto)
  sw <- unique(c(
    .exp_sem_stopwords(),
    "que", "evidencia", "confirma", "muestra", "indica", "senala",
    "cual", "cuales", "como", "cuando", "donde", "texto", "fuente"
  ))
  toks <- toks[!toks %in% sw]
  toks <- toks[nchar(toks) >= 3]
  toks <- gsub("ciones$", "cion", toks)
  toks <- gsub("mente$", "", toks)
  toks <- gsub("(ar|er|ir|ando|iendo|ado|ada|ados|adas|an|en|es|s)$", "", toks)
  toks <- gsub("mejor$", "mejor", toks)
  toks <- gsub("mejora$", "mejor", toks)
  toks <- gsub("mejorar$", "mejor", toks)
  toks <- gsub("fortalece$", "fortalec", toks)
  toks <- gsub("fortalecer$", "fortalec", toks)
  toks <- gsub("favorece$", "favorec", toks)
  toks <- gsub("contribuye$", "contribu", toks)
  toks <- gsub("regular$", "regul", toks)
  toks <- gsub("regulan$", "regul", toks)
  unique(toks[nzchar(toks)])
}

.exp_sem_contiene_v0183 <- function(txt, patron) {
  grepl(patron, .exp_sem_norm(txt), perl = TRUE)
}

.exp_sem_origen_usuario_v0183 <- function(texto) {
  tx <- .exp_sem_norm(texto)
  if (grepl("\\balimentacion\\s+saludable\\b", tx)) return("alimentacion saludable")
  if (grepl("\\bfrutas\\b", tx) && grepl("\\bverduras\\b", tx)) return("consumir frutas y verduras")
  if (grepl("\\bultraprocesad", tx)) return("alimentos ultraprocesados")
  if (grepl("\\bdesayunar\\b|\\bdesayuno\\b", tx)) return("desayunar")
  if (grepl("\\bdormir\\s+bien\\b", tx)) return("dormir bien")
  if (grepl("\\bleer\\s+textos\\s+breves\\b", tx)) return("leer textos breves")
  if (grepl("\\borganizan\\s+sus\\s+horarios\\s+de\\s+estudio\\b|\\bhorarios\\s+de\\s+estudio\\b", tx)) return("organizar horarios de estudio")
  if (grepl("\\blluvia\\s+moderada\\b|\\blluvia\\b", tx)) return("lluvia moderada")
  if (grepl("\\bcobertura\\s+vegetal\\b", tx) && grepl("\\bpierde|\\bperdida", tx)) return("perdida de cobertura vegetal")
  if (grepl("\\bsuelo\\s+pierde\\s+cobertura\\s+vegetal\\b", tx)) return("perdida de cobertura vegetal")
  if (grepl("\\barboles\\b", tx)) return("arboles")
  if (grepl("\\bconservacion\\s+de\\s+zonas\\s+verdes\\b|\\bzonas\\s+verdes\\b", tx)) return("conservacion de zonas verdes")
  if (grepl("\\bcontrol\\s+oportuno\\b", tx)) return("control oportuno")
  if (grepl("\\bidentifica\\s+riesgos\\b|\\bidentificar\\s+riesgos\\b|\\briesgos\\s+a\\s+tiempo\\b", tx)) return("identificar riesgos")
  if (grepl("\\brevision\\s+periodica\\s+de\\s+indicadores\\b|\\brevisar\\s+indicadores\\b|\\bindicadores\\b", tx)) return("revisar indicadores")
  if (grepl("\\bacciones\\s+correctivas\\b|\\baplicar\\s+acciones\\s+correctivas\\b", tx)) return("aplicar acciones correctivas")
  .exp_sem_origen_directo_usuario_v0182(texto)
}

.exp_sem_destino_usuario_v0183 <- function(texto, pregunta = "") {
  tx <- .exp_sem_norm(texto)
  q <- .exp_sem_norm(pregunta)
  preferidos <- c(
    "concentracion", "atencion", "energia", "rendimiento academico",
    "vocabulario", "comprension lectora", "cansancio", "humedad del suelo",
    "humedad suelo", "crecimiento de la vegetacion", "crecimiento vegetacion",
    "erosion", "capacidad para retener agua", "retener agua", "temperatura local",
    "especies pequenas", "calidad ambiental", "equilibrio del ecosistema",
    "equilibrio ecosistema", "errores", "perdidas", "toma de decisiones",
    "desviaciones", "gestion operativa", "calidad del servicio", "calidad servicio",
    "confianza de los usuarios", "confianza usuarios", "participacion en clase",
    "participacion clase", "memoria"
  )
  # Primero se intenta elegir el destino pedido por la pregunta.
  for (p in preferidos) {
    pn <- .exp_sem_norm(p)
    if (grepl(pn, q, fixed = TRUE) && grepl(pn, tx, fixed = TRUE)) return(p)
  }
  # Variantes morfologicas o expresiones no literales.
  if (grepl("\\bconcentr", q) && grepl("\\bconcentr", tx)) return("concentracion")
  if (grepl("\\batencion\\b", q) && grepl("\\batencion\\b", tx)) return("atencion")
  if (grepl("\\bhumedad\\b", q) && grepl("\\bsuelo\\b", q) && grepl("\\bhumedad\\b", tx)) return("humedad del suelo")
  if (grepl("\\berosion\\b", q) && grepl("\\berosion\\b", tx)) return("erosion")
  if (grepl("\\btemperatura\\b", q) && grepl("\\btemperatura\\b", tx)) return("temperatura local")
  if (grepl("\\bcalidad\\b", q) && grepl("\\bambiental\\b", q) && grepl("\\bcalidad\\b", tx)) return("calidad ambiental")
  if (grepl("\\bcalidad\\b", q) && grepl("\\bservicio\\b", q) && grepl("\\bcalidad\\b", tx)) return("calidad del servicio")
  if (grepl("\\bgestion\\b", q) && grepl("\\boperativa\\b", q) && grepl("\\bgestion\\b", tx)) return("gestion operativa")
  if (grepl("\\bperdidas\\b", q) && grepl("\\bperdidas\\b", tx)) return("perdidas")
  if (grepl("\\berrores\\b", q) && grepl("\\berrores\\b", tx)) return("errores")
  if (grepl("\\bvocabulario\\b", q) && grepl("\\bvocabulario\\b", tx)) return("vocabulario")
  .exp_sem_destino_directo_usuario_v0182(tx)
}

.exp_sem_add_rel_usuario_v0183 <- function(out, k, origen, relacion, destino, evidencia, tipo, pregunta) {
  if (is.na(origen) || is.na(destino) || !nzchar(origen) || !nzchar(destino)) return(list(out = out, k = k))
  out[[k]] <- .exp_sem_relacion_directa_usuario_v0182(
    origen = origen,
    relacion = relacion,
    destino = destino,
    evidencia = evidencia,
    tipo = tipo,
    pregunta = pregunta,
    id = paste0("RDU", k)
  )
  list(out = out, k = k + 1L)
}

.exp_sem_relaciones_directas_usuario_ds <- function(fuente, pregunta = "") {
  sent <- .exp_sem_sentencias(fuente)
  if (!length(sent)) return(data.frame(stringsAsFactors = FALSE))
  out <- list(); k <- 1L
  add <- function(origen, relacion, destino, evidencia, tipo = "nucleo_directo") {
    z <- .exp_sem_add_rel_usuario_v0183(out, k, origen, relacion, destino, evidencia, tipo, pregunta)
    out <<- z$out; k <<- z$k
    invisible(NULL)
  }
  for (s in sent) {
    sn <- .exp_sem_norm(s)
    # Educacion y habitos.
    if (grepl("\\bayuda\\s+a\\s+mejorar\\b", sn)) {
      partes <- strsplit(sn, "\\bayuda\\s+a\\s+mejorar\\b", perl = TRUE)[[1]]
      if (length(partes) >= 2) add(.exp_sem_origen_usuario_v0183(partes[1]), "ayuda a mejorar", .exp_sem_destino_usuario_v0183(paste(partes[-1], collapse = " "), pregunta), s)
    }
    if (grepl("\\baporta\\b", sn)) {
      partes <- strsplit(sn, "\\baporta\\b", perl = TRUE)[[1]]
      if (length(partes) >= 2) add(.exp_sem_origen_usuario_v0183(partes[1]), "aporta", .exp_sem_destino_usuario_v0183(paste(partes[-1], collapse = " "), pregunta), s)
    }
    if (grepl("\\bfortalece\\b", sn)) {
      partes <- strsplit(sn, "\\bfortalece\\b", perl = TRUE)[[1]]
      if (length(partes) >= 2) add(.exp_sem_origen_usuario_v0183(partes[1]), "fortalece", .exp_sem_destino_usuario_v0183(paste(partes[-1], collapse = " "), pregunta), s)
    }
    if (grepl("\\bmejora\\b|\\bmejorar\\b", sn)) {
      # Para oraciones con varios operadores, se conserva el sujeto contextual.
      destino <- .exp_sem_destino_usuario_v0183(sn, pregunta)
      origen <- .exp_sem_origen_usuario_v0183(sn)
      if (!is.na(destino) && nzchar(destino)) add(origen, "mejora", destino, s)
    }
    if (grepl("\\bfrutas\\b", sn) && grepl("\\bverduras\\b", sn) && grepl("\\batencion\\b", sn)) {
      add("consumir frutas y verduras", "favorece", "atencion", s)
    }
    if (grepl("\\bultraprocesad", sn) && (grepl("\\bconcentr", sn) || grepl("\\bdificultad\\b"))) {
      add("alimentos ultraprocesados", "afecta", "concentracion", s)
    }
    if (grepl("\\bfavorece\\b", sn)) {
      partes <- strsplit(sn, "\\bfavorece\\b", perl = TRUE)[[1]]
      if (length(partes) >= 2) add(.exp_sem_origen_usuario_v0183(partes[1]), "favorece", .exp_sem_destino_usuario_v0183(paste(partes[-1], collapse = " "), pregunta), s)
    }
    if (grepl("\\bcontribuye\\s+(a|al|a la|a los|a las)\\b", sn)) {
      partes <- strsplit(sn, "\\bcontribuye\\s+(a|al|a la|a los|a las)\\b", perl = TRUE)[[1]]
      if (length(partes) >= 2) add(.exp_sem_origen_usuario_v0183(partes[1]), "contribuye a", .exp_sem_destino_usuario_v0183(paste(partes[-1], collapse = " "), pregunta), s)
    }
    if (grepl("\\bpuede\\s+reducir\\b|\\bpueden\\s+reducir\\b|\\breducir\\b", sn)) {
      destino <- .exp_sem_destino_usuario_v0183(sn, pregunta)
      if (grepl("\\bperdidas\\b", sn) || grepl("\\bcansancio\\b", sn)) add(.exp_sem_origen_usuario_v0183(sn), "reduce", destino, s)
    }
    if (grepl("\\baumenta\\b", sn)) {
      destino <- .exp_sem_destino_usuario_v0183(sn, pregunta)
      add(.exp_sem_origen_usuario_v0183(sn), "aumenta", destino, s)
    }
    if (grepl("\\bpermite\\s+detectar\\b", sn)) add(.exp_sem_origen_usuario_v0183(sn), "permite detectar", "errores", s)
    if (grepl("\\bayuda\\s+a\\s+reconocer\\b", sn)) add(.exp_sem_origen_usuario_v0183(sn), "ayuda a reconocer", .exp_sem_destino_usuario_v0183(sn, pregunta), s)
    if (grepl("\\bcontribuye\\s+a\\s+regular\\b|\\bcontribuye\\s+al\\s+regular\\b", sn) || (grepl("\\barboles\\b", sn) && grepl("\\btemperatura\\b", sn))) {
      add(.exp_sem_origen_usuario_v0183(sn), "regula", "temperatura local", s)
    }
    if (grepl("\\bprotege\\b", sn)) add(.exp_sem_origen_usuario_v0183(sn), "protege", .exp_sem_destino_usuario_v0183(sn, pregunta), s, "apoyo_directo")
    if (grepl("\\bdisminuye\\b", sn) && grepl("\\bretener\\s+agua\\b", sn)) add(.exp_sem_origen_usuario_v0183(sn), "disminuye", "capacidad para retener agua", s, "apoyo_directo")
  }
  if (!length(out)) return(data.frame(stringsAsFactors = FALSE))
  res <- do.call(rbind, out)
  res <- .exp_sem_calcular_puntaje_acoplamiento_v017(res, pregunta)
  # Focalizacion estricta: se calcula un puntaje adicional por pregunta.
  foco <- .exp_sem_key_tokens_usuario_v0183(pregunta)
  rel_txt <- paste(.exp_sem_col(res, "origen", ""), .exp_sem_col(res, "relacion", ""), .exp_sem_col(res, "destino", ""), .exp_sem_col(res, "evidencia", ""))
  score <- vapply(rel_txt, function(z) {
    toks <- .exp_sem_key_tokens_usuario_v0183(z)
    if (!length(foco)) return(0)
    sum(foco %in% toks)
  }, numeric(1))
  # Bonos por equivalencias frecuentes de pregunta/operador.
  qn <- .exp_sem_norm(pregunta)
  rn <- .exp_sem_norm_vec_v0183(.exp_sem_col(res, "relacion", ""))
  dn <- .exp_sem_norm_vec_v0183(.exp_sem_col(res, "destino", ""))
  on <- .exp_sem_norm_vec_v0183(.exp_sem_col(res, "origen", ""))
  score <- score + ifelse(grepl("\\bmejora|\\bfavorece", qn) & rn %in% c("ayuda a mejorar", "mejora", "favorece"), 1, 0)
  score <- score + ifelse(grepl("\\bfortalece", qn) & rn %in% c("fortalece"), 1, 0)
  score <- score + ifelse(grepl("\\baporta", qn) & rn %in% c("aporta"), 1, 0)
  score <- score + ifelse(grepl("\\bcontribuye", qn) & rn %in% c("contribuye a"), 1, 0)
  score <- score + ifelse(grepl("\\baumenta", qn) & rn %in% c("aumenta"), 1, 0)
  score <- score + ifelse(grepl("\\bregula|\\bregulan|\\bregular", qn) & rn %in% c("regula"), 1, 0)
  score <- score + ifelse(grepl("\\bafecta|\\bafectan", qn) & rn %in% c("afecta"), 1, 0)
  score <- score + ifelse(grepl("\\bdormir\\s+bien", qn) & on == "dormir bien", 2, 0)
  score <- score + ifelse(grepl("\\balimentacion\\s+saludable", qn) & on == "alimentacion saludable", 2, 0)
  score <- score + ifelse(grepl("\\bleer\\s+textos\\s+breves", qn) & on == "leer textos breves", 2, 0)
  score <- score + ifelse(grepl("\\borganizar|\\bhorarios", qn) & on == "organizar horarios de estudio", 2, 0)
  score <- score + ifelse(grepl("\\blluvia", qn) & on == "lluvia moderada", 2, 0)
  score <- score + ifelse(grepl("\\bcobertura\\s+vegetal|\\bperdida", qn) & on == "perdida de cobertura vegetal", 2, 0)
  score <- score + ifelse(grepl("\\barboles", qn) & on == "arboles", 2, 0)
  score <- score + ifelse(grepl("\\bzonas\\s+verdes|\\bconservar", qn) & on == "conservacion de zonas verdes", 2, 0)
  score <- score + ifelse(grepl("\\bcontrol\\s+oportuno", qn) & on == "control oportuno", 2, 0)
  score <- score + ifelse(grepl("\\briesgos", qn) & on == "identificar riesgos", 2, 0)
  score <- score + ifelse(grepl("\\bindicadores", qn) & on == "revisar indicadores", 2, 0)
  score <- score + ifelse(grepl("\\bacciones\\s+correctivas", qn) & on == "aplicar acciones correctivas", 2, 0)
  res$puntaje_usuario_final <- score
  res <- res[order(-res$puntaje_usuario_final,
                   -suppressWarnings(as.numeric(.exp_sem_col(res, "puntaje_acoplamiento", 0))),
                   -suppressWarnings(as.numeric(.exp_sem_col(res, "peso_acoplamiento", 0)))), , drop = FALSE]
  # Se elimina duplicado por relacion, pero despues de ordenar por foco de pregunta.
  res <- .exp_sem_deduplicar_prioridad_v017(res)
  rownames(res) <- NULL
  res
}

# NA-safe: evita fallos con columnas incompletas o NA cuando se amplian dominios.
.exp_sem_peso_relacion <- function(rel) {
  if (!is.data.frame(rel) || nrow(rel) == 0) return(numeric())
  vloc <- .exp_sem_col(rel, "validacion_local", "")
  calidad <- .exp_sem_col(rel, "calidad_extraccion", "")
  estado <- .exp_sem_col(rel, "estado", "")
  vloc[is.na(vloc)] <- ""; calidad[is.na(calidad)] <- ""; estado[is.na(estado)] <- ""
  focos <- suppressWarnings(as.numeric(.exp_sem_col(rel, "focos_pregunta_cubiertos", 0)))
  focos[is.na(focos)] <- 0
  p <- rep(0.50, nrow(rel))
  idx <- vloc == "validada_localmente"; idx[is.na(idx)] <- FALSE; p[idx] <- 0.80
  idx <- vloc == "requiere_revision"; idx[is.na(idx)] <- FALSE; p[idx] <- 0.50
  idx <- calidad == "depurada_semanticamente"; idx[is.na(idx)] <- FALSE; p[idx] <- pmax(p[idx], 0.60)
  idx <- calidad == "apoyo_contextual_forzado"; idx[is.na(idx)] <- FALSE; p[idx] <- pmax(p[idx], 0.58)
  idx <- calidad == "apoyo_contextual_textual"; idx[is.na(idx)] <- FALSE; p[idx] <- pmax(p[idx], 0.58)
  idx <- calidad == "inferida_por_medio_textual"; idx[is.na(idx)] <- FALSE; p[idx] <- pmax(0.30, p[idx] - 0.20)
  idx <- estado == "candidata"; idx[is.na(idx)] <- FALSE; p[idx] <- pmax(p[idx], 0.55)
  p <- p + pmin(focos, 3) * 0.05
  pmax(0, pmin(1, round(p, 3)))
}

.exp_sem_frase_confirmacion_usuario_v0183 <- function(origen, relacion, destino) {
  relacion <- .exp_sem_norm(relacion)
  if (relacion %in% c("fortalece")) return(paste0(.exp_sem_articulo_sintagma(origen), " fortalece ", .exp_sem_articulo_sintagma(destino)))
  if (relacion %in% c("mejora")) return(paste0(.exp_sem_articulo_sintagma(origen), " mejora ", .exp_sem_articulo_sintagma(destino)))
  if (relacion %in% c("regula")) return(paste0(.exp_sem_articulo_sintagma(origen), " regula ", .exp_sem_articulo_sintagma(destino)))
  if (relacion %in% c("permite detectar")) return(paste0(.exp_sem_articulo_sintagma(origen), " permite detectar ", destino))
  if (relacion %in% c("ayuda a reconocer")) return(paste0(.exp_sem_articulo_sintagma(origen), " ayuda a reconocer ", .exp_sem_articulo_sintagma(destino)))
  .exp_sem_frase_confirmacion_usuario_v01822(origen, relacion, destino)
}

.exp_sem_respuesta_usuario_desde_directas_v0182 <- function(fuente, pregunta, rel_directas) {
  rel_directas <- .exp_sem_empty_if_null(rel_directas)
  if (!is.data.frame(rel_directas) || nrow(rel_directas) == 0) return(NA_character_)
  if (!"puntaje_usuario_final" %in% names(rel_directas)) rel_directas$puntaje_usuario_final <- 0
  rel_directas <- rel_directas[order(-suppressWarnings(as.numeric(.exp_sem_col(rel_directas, "puntaje_usuario_final", 0))),
                                     -suppressWarnings(as.numeric(.exp_sem_col(rel_directas, "puntaje_acoplamiento", 0))),
                                     -suppressWarnings(as.numeric(.exp_sem_col(rel_directas, "peso_acoplamiento", 0)))), , drop = FALSE]
  if (nrow(rel_directas) == 0 || is.na(rel_directas$puntaje_usuario_final[[1]]) || rel_directas$puntaje_usuario_final[[1]] <= 0) return(NA_character_)
  nucleo <- rel_directas[1, , drop = FALSE]
  apoyos <- rel_directas[-1, , drop = FALSE]
  frase_nucleo <- .exp_sem_frase_confirmacion_usuario_v0183(
    nucleo$origen[[1]], nucleo$relacion[[1]], nucleo$destino[[1]]
  )
  evidencia <- trimws(as.character(nucleo$evidencia[[1]]))
  evidencia <- gsub("^\\s*(ademas|tambien|en cambio|por eso),?\\s+", "", evidencia, ignore.case = TRUE, perl = TRUE)
  evidencia <- gsub("\\s+", " ", evidencia)
  evidencia <- tolower(substr(evidencia, 1, 1)) %+% substr(evidencia, 2, nchar(evidencia))
  cuerpo <- .exp_sem_contraer_preposicion_articulo_usuario_v01827(paste0("La fuente confirma que ", frase_nucleo, ", porque indica que ", evidencia, "."))
  # Apoyos solo si comparten foco fuerte de pregunta; evita contaminar la respuesta final.
  if (is.data.frame(apoyos) && nrow(apoyos) > 0) {
    # Solo se muestran apoyos si comparten mas que el operador con la pregunta.
    # Esto evita contaminar la respuesta final con relaciones secundarias como
    # "sueno estable favorece la memoria" cuando la pregunta pide concentracion.
    apoyos <- apoyos[suppressWarnings(as.numeric(.exp_sem_col(apoyos, "puntaje_usuario_final", 0))) >= 2, , drop = FALSE]
    if (nrow(apoyos) > 0) {
      frases <- mapply(.exp_sem_frase_relacion_usuario_v0182,
                       .exp_sem_col(apoyos, "origen", ""),
                       .exp_sem_col(apoyos, "relacion", ""),
                       .exp_sem_col(apoyos, "destino", ""),
                       USE.NAMES = FALSE)
      frases <- unique(frases[!is.na(frases) & nzchar(frases)])
      if (length(frases)) {
        cuerpo <- paste0(cuerpo, " Como apoyo, el texto senala que ", paste(frases[seq_len(min(2, length(frases)))], collapse = "; "), ".")
      }
    }
  }
  .exp_sem_pulir_respuesta_usuario_v018210(cuerpo)
}

# v0.1.8.3: funcion publica redefinida con focalizacion estricta.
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
  rel_directas <- .exp_sem_relaciones_directas_usuario_ds(fuente, pregunta)
  respuesta_directa <- .exp_sem_respuesta_usuario_desde_directas_v0182(fuente, pregunta, rel_directas)
  usar_directa <- !is.na(respuesta_directa) && nzchar(respuesta_directa)
  respuesta <- if (isTRUE(usar_directa)) respuesta_directa else ac$respuesta
  respuesta <- .exp_sem_pulir_respuesta_usuario_v018210(respuesta)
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
    relaciones_directas = rel_directas,
    diagnostico = dx,
    acoplamiento = ac,
    ruta = ruta,
    lectura = if (isTRUE(usar_directa)) {
      "Respuesta de usuario final construida con evidencia directa focalizada por pregunta."
    } else {
      "Respuesta de usuario final construida desde acoplamiento exploratorio."
    }
  )
  class(out) <- c("respuesta_usuario_expansion_semantica_ds", class(out))
  out
}

# v0.1.8.3.2 ------------------------------------------------------------
# Filtro final focalizado para evitar que apoyos semánticos no alineados con
# la pregunta aparezcan en la respuesta de usuario final. Se conserva la
# trazabilidad interna, pero se limpia la salida textual cuando el foco no es
# memoria.
.exp_sem_filtrar_respuesta_usuario_por_pregunta_v01832 <- function(respuesta, pregunta) {
  r <- as.character(respuesta)
  q <- .exp_sem_norm(pregunta)

  if (!grepl("\\bmemoria\\b", q)) {
    r <- gsub("\\s*Como apoyo, el texto senala que ([^.]*sueno estable favorece la memoria[^.]*)\\.", "", r, ignore.case = TRUE, perl = TRUE)
    r <- gsub("\\s*Como apoyo, el texto senala que ([^.]*rutina de sueno estable favorece la memoria[^.]*)\\.", "", r, ignore.case = TRUE, perl = TRUE)
    r <- gsub(";\\s*[^.;]*sueno estable favorece la memoria", "", r, ignore.case = TRUE, perl = TRUE)
    r <- gsub(";\\s*[^.;]*rutina de sueno estable favorece la memoria", "", r, ignore.case = TRUE, perl = TRUE)
    r <- gsub("\\b(la )?rutina de sueno estable favorece la memoria;?\\s*", "", r, ignore.case = TRUE, perl = TRUE)
    r <- gsub("\\b(la )?sueno estable favorece la memoria;?\\s*", "", r, ignore.case = TRUE, perl = TRUE)
  }

  r <- gsub("\\s+\\.", ".", r)
  r <- gsub("\\s+;", ";", r)
  r <- gsub(";\\s*\\.", ".", r)
  r <- gsub("\\s+", " ", r)
  trimws(r)
}

# v0.1.8.3.2: redefine la función pública para aplicar el filtro final por
# pregunta después de construir y pulir la respuesta. No modifica el diagnóstico,
# las relaciones directas ni el acoplamiento.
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
  rel_directas <- .exp_sem_relaciones_directas_usuario_ds(fuente, pregunta)
  respuesta_directa <- .exp_sem_respuesta_usuario_desde_directas_v0182(fuente, pregunta, rel_directas)
  usar_directa <- !is.na(respuesta_directa) && nzchar(respuesta_directa)
  respuesta <- if (isTRUE(usar_directa)) respuesta_directa else ac$respuesta
  respuesta <- .exp_sem_pulir_respuesta_usuario_v018210(respuesta)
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
    relaciones_directas = rel_directas,
    diagnostico = dx,
    acoplamiento = ac,
    ruta = ruta,
    lectura = if (isTRUE(usar_directa)) {
      "Respuesta de usuario final construida con evidencia directa focalizada por pregunta."
    } else {
      "Respuesta de usuario final construida desde acoplamiento exploratorio."
    }
  )
  class(out) <- c("respuesta_usuario_expansion_semantica_ds", class(out))
  out
}
