# Usuario final v0.1.8.2 ---------------------------------------------------
# Capa final para fuente + pregunta -> respuesta semantica clara.

.exp_sem_destino_directo_usuario_v0182 <- function(texto, relacion = "") {
  tx <- .exp_sem_norm(texto)
  # Focos frecuentes de usuario final. El orden importa: primero se atienden
  # resultados especificos de la pregunta y luego categorias generales.
  if (grepl("\\bdificultad\\s+para\\s+concentr", tx) || grepl("\\bconcentrarse\\b", tx) || grepl("\\bconcentracion\\b", tx)) return("concentracion")
  if (grepl("\\bmayor\\s+atencion\\b", tx) || grepl("\\bmenor\\s+atencion\\b", tx) || grepl("\\batencion\\b", tx)) return("atencion")
  if (grepl("\\benergia\\b", tx)) return("energia")
  if (grepl("\\brendimiento\\s+academico\\b", tx)) return("rendimiento academico")
  if (grepl("\\bparticipacion\\b", tx)) return("participacion clase")
  if (grepl("\\bmemoria\\b", tx)) return("memoria")
  if (grepl("\\brecuerdo\\b", tx)) return("recuerdo")
  if (grepl("\\baprendizaje\\b", tx)) return("aprendizaje")
  if (grepl("\\bcansancio\\b", tx)) return("cansancio")
  d <- .exp_sem_extraer_destinos(tx)
  d <- d[!is.na(d) & nzchar(d)]
  if (!length(d)) return(NA_character_)
  d[[1]]
}

.exp_sem_origen_directo_usuario_v0182 <- function(texto) {
  tx <- .exp_sem_norm(texto)
  if (grepl("\\balimentacion\\s+saludable\\b", tx)) return("alimentacion saludable")
  if (grepl("\\bfrutas\\b", tx) && grepl("\\bverduras\\b", tx)) return("consumir frutas y verduras")
  if (grepl("\\bultraprocesad", tx)) return("alimentos ultraprocesados")
  if (grepl("\\bdesayunar\\b", tx) || grepl("\\bdesayuno\\b", tx)) return("desayunar")
  if (grepl("\\bdormir\\s+bien\\b", tx)) return("dormir bien")
  if (grepl("\\bdescans", tx) && grepl("\\bpocas\\s+horas\\b", tx)) return("descansar pocas horas")
  if (grepl("\\brutina\\s+de\\s+sueno\\s+estable\\b", tx) || grepl("\\bsueno\\s+estable\\b", tx)) return("rutina de sueno estable")
  if (grepl("\\bhorarios\\s+regulares\\s+de\\s+descanso\\b", tx)) return("horarios regulares de descanso")
  if (grepl("\\bjornada\\s+escolar\\b", tx)) return("jornada escolar")
  o <- .exp_sem_extraer_origen(tx)
  if (is.na(o) || !nzchar(o)) return(NA_character_)
  o
}

.exp_sem_relacion_directa_usuario_v0182 <- function(origen, relacion, destino, evidencia, tipo = "nucleo_directo", pregunta = "", id = "RDU1") {
  foco <- setdiff(.exp_sem_tokenizar(pregunta), .exp_sem_stopwords())
  toks <- unique(c(.exp_sem_tokenizar(origen), .exp_sem_tokenizar(relacion), .exp_sem_tokenizar(destino), .exp_sem_tokenizar(evidencia)))
  cubre <- sum(toks %in% foco)
  data.frame(
    id_relacion = id,
    origen = origen,
    relacion = relacion,
    destino = destino,
    tipo_relacion = tipo,
    evidencia = evidencia,
    focos_pregunta_cubiertos = cubre,
    puntaje_pertinencia = if (length(foco)) round(cubre / length(foco), 3) else 0,
    estado = "derivada_de_fuente",
    validacion_local = "evidencia_directa",
    calidad_extraccion = "respuesta_usuario_final",
    origen_crudo = origen,
    destino_crudo = destino,
    origen_presente = TRUE,
    destino_presente = TRUE,
    operador_presente = TRUE,
    peso_acoplamiento = ifelse(tipo == "nucleo_directo", 0.95, 0.65),
    estado_acoplamiento = ifelse(tipo == "nucleo_directo", "evidencia_directa", "apoyo_usuario"),
    stringsAsFactors = FALSE
  )
}

.exp_sem_relaciones_directas_usuario_ds <- function(fuente, pregunta = "") {
  sent <- .exp_sem_sentencias(fuente)
  if (!length(sent)) return(data.frame(stringsAsFactors = FALSE))
  out <- list(); k <- 1L
  add <- function(origen, relacion, destino, evidencia, tipo = "nucleo_directo") {
    if (is.na(origen) || is.na(destino) || !nzchar(origen) || !nzchar(destino)) return(NULL)
    out[[k]] <<- .exp_sem_relacion_directa_usuario_v0182(
      origen = origen,
      relacion = relacion,
      destino = destino,
      evidencia = evidencia,
      tipo = tipo,
      pregunta = pregunta,
      id = paste0("RDU", k)
    )
    k <<- k + 1L
    invisible(NULL)
  }
  for (s in sent) {
    sn <- .exp_sem_norm(s)
    # Patron principal: X ayuda a mejorar Y.
    if (grepl("\\bayuda\\s+a\\s+mejorar\\b", sn)) {
      partes <- strsplit(sn, "\\bayuda\\s+a\\s+mejorar\\b", perl = TRUE)[[1]]
      if (length(partes) >= 2) {
        add(.exp_sem_origen_directo_usuario_v0182(partes[1]), "ayuda a mejorar", .exp_sem_destino_directo_usuario_v0182(paste(partes[-1], collapse = " ")), s, "nucleo_directo")
      }
    }
    # Patron: X aporta Y.
    if (grepl("\\baporta\\b", sn)) {
      partes <- strsplit(sn, "\\baporta\\b", perl = TRUE)[[1]]
      if (length(partes) >= 2) {
        add(.exp_sem_origen_directo_usuario_v0182(partes[1]), "aporta", .exp_sem_destino_directo_usuario_v0182(paste(partes[-1], collapse = " ")), s, "nucleo_directo")
      }
    }
    # Patron de atencion: consumir frutas/verduras/agua mantiene mayor atencion.
    if (grepl("\\bfrutas\\b", sn) && grepl("\\bverduras\\b", sn) && grepl("\\batencion\\b", sn)) {
      add("consumir frutas y verduras", "favorece", "atencion", s, "nucleo_directo")
    }
    # Patron negativo: ultraprocesados afectan la concentracion.
    if (grepl("\\bultraprocesad", sn) && (grepl("\\bconcentr", sn) || grepl("\\bdificultad\\b", sn))) {
      add("alimentos ultraprocesados", "afecta", "concentracion", s, "nucleo_directo")
    }
    # Patron: X contribuye a/al Y.
    if (grepl("\\bcontribuye\\s+(a|al|a la|a los|a las)\\b", sn)) {
      partes <- strsplit(sn, "\\bcontribuye\\s+(a|al|a la|a los|a las)\\b", perl = TRUE)[[1]]
      if (length(partes) >= 2) {
        add(.exp_sem_origen_directo_usuario_v0182(partes[1]), "contribuye a", .exp_sem_destino_directo_usuario_v0182(paste(partes[-1], collapse = " ")), s, "apoyo_directo")
      }
    }
    # Patron negativo contextual: descansar pocas horas reduce atencion o genera cansancio.
    if (grepl("\\bpocas\\s+horas\\b", sn) && grepl("\\bmenor\\s+atencion\\b", sn)) {
      add("descansar pocas horas", "reduce", "atencion", s, "apoyo_contextual")
    }
    if (grepl("\\bpocas\\s+horas\\b", sn) && grepl("\\bcansancio\\b", sn)) {
      add("descansar pocas horas", "genera", "cansancio", s, "apoyo_contextual")
    }
    # Patron favorable ya conocido pero orientado a usuario final.
    if (grepl("\\bfavorece\\b", sn)) {
      partes <- strsplit(sn, "\\bfavorece\\b", perl = TRUE)[[1]]
      if (length(partes) >= 2) {
        add(.exp_sem_origen_directo_usuario_v0182(partes[1]), "favorece", .exp_sem_destino_directo_usuario_v0182(paste(partes[-1], collapse = " ")), s, "apoyo_directo")
      }
    }
  }
  if (!length(out)) return(data.frame(stringsAsFactors = FALSE))
  res <- do.call(rbind, out)
  res <- .exp_sem_calcular_puntaje_acoplamiento_v017(res, pregunta)
  res <- .exp_sem_deduplicar_prioridad_v017(res)
  res <- res[order(-suppressWarnings(as.numeric(.exp_sem_col(res, "puntaje_acoplamiento", 0))),
                   -suppressWarnings(as.numeric(.exp_sem_col(res, "peso_acoplamiento", 0)))), , drop = FALSE]
  rownames(res) <- NULL
  res
}


.exp_sem_contraer_preposicion_articulo_usuario_v01827 <- function(x) {
  x <- gsub("\\ba el\\b", "al", x)
  x <- gsub("\\bde el\\b", "del", x)
  x <- gsub("\\s+", " ", x)
  trimws(x)
}

.exp_sem_es_sujeto_plural_usuario_v01827 <- function(origen) {
  on <- .exp_sem_norm(origen)
  grepl("(^| )alimentos( |$)", on) || grepl("(^| )ultraprocesados( |$)", on) ||
    grepl("(^| )poemas( |$)", on) || grepl("(^| )estudiantes( |$)", on) ||
    grepl("(^| )frutas( |$)", on) || grepl("(^| )verduras( |$)", on)
}

.exp_sem_frase_relacion_usuario_v0182 <- function(origen, relacion, destino) {
  origen <- trimws(as.character(origen)); relacion <- .exp_sem_norm(relacion); destino <- trimws(as.character(destino))
  if (!nzchar(origen) || !nzchar(destino)) return(NA_character_)
  sujeto <- .exp_sem_articulo_sintagma(origen)
  objeto <- .exp_sem_articulo_sintagma(destino)
  verbo <- .exp_sem_verbo_frase(origen, relacion)
  if (relacion %in% c("ayuda a mejorar", "ayuda_mejorar")) return(paste0(sujeto, " ayuda a mejorar ", objeto))
  if (relacion %in% c("aporta")) return(paste0(sujeto, " aporta ", objeto))
  if (relacion %in% c("favorece")) return(paste0(sujeto, " favorece ", objeto))
  if (relacion %in% c("afecta")) return(.exp_sem_contraer_preposicion_articulo_usuario_v01827(paste0(sujeto, ifelse(.exp_sem_es_sujeto_plural_usuario_v01827(origen), " afectan ", " afecta "), objeto)))
  if (relacion %in% c("contribuye a", "contribuye")) return(.exp_sem_contraer_preposicion_articulo_usuario_v01827(paste0(sujeto, ifelse(.exp_sem_es_sujeto_plural_usuario_v01827(origen), " contribuyen a ", " contribuye a "), objeto)))
  if (relacion %in% c("reduce")) return(paste0(sujeto, " se asocia con menor ", destino))
  if (relacion %in% c("genera")) return(paste0(sujeto, " se asocia con ", objeto))
  paste0(sujeto, " ", verbo, " ", objeto)
}


.exp_sem_frase_confirmacion_usuario_v01822 <- function(origen, relacion, destino) {
  origen <- trimws(as.character(origen))
  relacion <- .exp_sem_norm(relacion)
  destino <- trimws(as.character(destino))
  if (!nzchar(origen) || !nzchar(destino)) return(NA_character_)
  sujeto <- .exp_sem_articulo_sintagma(origen)
  objeto <- .exp_sem_articulo_sintagma(destino)
  # Para usuario final, cuando la evidencia textual dice "ayuda a mejorar",
  # la respuesta a una pregunta con "favorece" se expresa como confirmacion
  # semantica: X favorece Y. La evidencia conserva el operador original.
  if (relacion %in% c("ayuda a mejorar", "ayuda_mejorar")) {
    return(paste0(sujeto, " favorece ", objeto))
  }
  if (relacion %in% c("aporta")) {
    return(paste0(sujeto, " aporta ", objeto))
  }
  if (relacion %in% c("favorece")) {
    return(paste0(sujeto, " favorece ", objeto))
  }
  if (relacion %in% c("afecta")) {
    return(.exp_sem_contraer_preposicion_articulo_usuario_v01827(paste0(sujeto, ifelse(.exp_sem_es_sujeto_plural_usuario_v01827(origen), " afectan ", " afecta "), objeto)))
  }
  if (relacion %in% c("contribuye a", "contribuye")) {
    return(.exp_sem_contraer_preposicion_articulo_usuario_v01827(paste0(sujeto, ifelse(.exp_sem_es_sujeto_plural_usuario_v01827(origen), " contribuyen a ", " contribuye a "), objeto)))
  }
  .exp_sem_frase_relacion_usuario_v0182(origen, relacion, destino)
}

.exp_sem_respuesta_usuario_desde_directas_v0182 <- function(fuente, pregunta, rel_directas) {
  rel_directas <- .exp_sem_empty_if_null(rel_directas)
  if (!is.data.frame(rel_directas) || nrow(rel_directas) == 0) return(NA_character_)
  rel_directas <- rel_directas[order(-suppressWarnings(as.numeric(.exp_sem_col(rel_directas, "puntaje_acoplamiento", 0))),
                                     -suppressWarnings(as.numeric(.exp_sem_col(rel_directas, "peso_acoplamiento", 0)))), , drop = FALSE]
  nucleo <- rel_directas[1, , drop = FALSE]
  apoyos <- rel_directas[-1, , drop = FALSE]
  # v0.1.8.2.4: la tesis de usuario final debe parafrasear el operador
  # cuando la evidencia usa "ayuda a mejorar", evitando repetir la misma
  # estructura en tesis y evidencia.
  frase_nucleo <- .exp_sem_frase_confirmacion_usuario_v01822(
    nucleo$origen[[1]],
    nucleo$relacion[[1]],
    nucleo$destino[[1]]
  )
  evidencia <- trimws(as.character(nucleo$evidencia[[1]]))
  evidencia <- gsub("\\s+", " ", evidencia)
  evidencia <- tolower(substr(evidencia, 1, 1)) %+% substr(evidencia, 2, nchar(evidencia))
  cuerpo <- .exp_sem_contraer_preposicion_articulo_usuario_v01827(paste0("La fuente confirma que ", frase_nucleo, ", porque indica que ", evidencia, "."))
  if (is.data.frame(apoyos) && nrow(apoyos) > 0) {
    # v0.1.8.2.1: para usuario final, los apoyos no deben desplazar ni
    # contaminar el nucleo de la pregunta. Se priorizan apoyos contextuales
    # directamente vinculados con los focos de la pregunta o con contraste
    # explicativo (por ejemplo, pocas horas -> cansancio/menor atencion).
    foco <- setdiff(.exp_sem_tokenizar(pregunta), .exp_sem_stopwords())
    destino_apoyo <- .exp_sem_col(apoyos, "destino", "")
    tipo_apoyo <- .exp_sem_norm(.exp_sem_col(apoyos, "tipo_relacion", ""))
    rel_apoyo <- .exp_sem_norm(.exp_sem_col(apoyos, "relacion", ""))
    calidad_apoyo <- .exp_sem_norm(.exp_sem_col(apoyos, "calidad_extraccion", ""))

    comparte_foco <- vapply(destino_apoyo, function(x) {
      toks <- .exp_sem_tokenizar(x)
      if (!length(foco)) return(TRUE)
      any(toks %in% foco)
    }, logical(1))

    es_contextual_contraste <- tipo_apoyo %in% c("apoyo_contextual") |
      rel_apoyo %in% c("reduce", "genera")

    es_mismo_destino_nucleo <- .exp_sem_norm(destino_apoyo) == .exp_sem_norm(nucleo$destino[[1]])

    mantener_apoyo <- comparte_foco | es_contextual_contraste | es_mismo_destino_nucleo

    # Si el foco de la pregunta no es memoria, se evita mostrar como apoyo final
    # la relacion secundaria "sueno estable favorece la memoria", aunque quede
    # disponible en la trazabilidad interna. Esto mejora la precision de usuario.
    if (!("memoria" %in% foco)) {
      es_memoria_secundaria <- .exp_sem_norm(destino_apoyo) == "memoria" &
        rel_apoyo %in% c("favorece", "apoya") &
        !(es_mismo_destino_nucleo)
      mantener_apoyo[es_memoria_secundaria] <- FALSE
    }

    apoyos <- apoyos[mantener_apoyo, , drop = FALSE]

    frases_apoyo <- character(0)
    if (is.data.frame(apoyos) && nrow(apoyos) > 0) {
      frases_apoyo <- mapply(.exp_sem_frase_relacion_usuario_v0182,
                             .exp_sem_col(apoyos, "origen", ""),
                             .exp_sem_col(apoyos, "relacion", ""),
                             .exp_sem_col(apoyos, "destino", ""),
                             USE.NAMES = FALSE)
      frases_apoyo <- unique(frases_apoyo[!is.na(frases_apoyo) & nzchar(frases_apoyo)])
    }
    if (length(frases_apoyo)) {
      cuerpo <- .exp_sem_contraer_preposicion_articulo_usuario_v01827(paste0(cuerpo, " Como apoyo, el texto senala que ", paste(frases_apoyo[seq_len(min(2, length(frases_apoyo)))], collapse = "; "), "."))
    }
  }
  cuerpo
}

`%+%` <- function(a, b) paste0(a, b)

#' Responder semanticamente para usuario final
#'
#' Recibe una fuente textual y una pregunta, y devuelve una respuesta clara para
#' usuario final. Internamente usa el diagnostico de expansion, el acoplamiento
#' exploratorio y una deteccion de evidencia directa cuando la fuente contiene
#' patrones como `X ayuda a mejorar Y` o `X contribuye a Y`. Por defecto no
#' expone tablas internas; puede devolver detalle para auditoria semantica.
#'
#' @param fuente Texto fuente.
#' @param pregunta Pregunta del usuario.
#' @param devolver_detalle Si `TRUE`, devuelve lista con respuesta, diagnostico,
#'   acoplamiento, ruta y relaciones directas.
#' @param diccionarios Diccionarios opcionales.
#' @return Cadena de respuesta o lista detallada.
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
  rel_directas <- .exp_sem_relaciones_directas_usuario_ds(fuente, pregunta)
  respuesta_directa <- .exp_sem_respuesta_usuario_desde_directas_v0182(fuente, pregunta, rel_directas)
  usar_directa <- !is.na(respuesta_directa) && nzchar(respuesta_directa)
  respuesta <- if (isTRUE(usar_directa)) respuesta_directa else ac$respuesta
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
      "Respuesta de usuario final construida con evidencia directa de la fuente y apoyo semantico interno."
    } else {
      "Respuesta de usuario final construida desde acoplamiento exploratorio."
    }
  )
  class(out) <- c("respuesta_usuario_expansion_semantica_ds", class(out))
  out
}

.exp_sem_fuente_demo_sueno_v0182 <- function() {
  paste(
    "Dormir bien ayuda a mejorar la concentracion durante las actividades escolares.",
    "Cuando los estudiantes descansan pocas horas, suelen presentar cansancio y menor atencion en clase.",
    "Ademas, una rutina de sueno estable favorece la memoria y permite organizar mejor lo aprendido.",
    "Por eso, mantener horarios regulares de descanso contribuye al rendimiento academico.",
    sep = "\n"
  )
}

#' Catalogo de ejemplos demostrativos de expansion semantica
#'
#' @return `data.frame` con identificador, titulo, dominio, pregunta y lectura.
#' @export
catalogo_ejemplos_demostrativos_expansion_semantica_ds <- function() {
  data.frame(
    id = c("poesia_memoria", "poesia_recuerdo", "poesia_aprendizaje", "sueno_concentracion"),
    titulo = c(
      "Poesia infantil y memoria",
      "Poemas infantiles y recuerdo",
      "Poesia y aprendizaje",
      "Sueno y concentracion escolar"
    ),
    dominio = c("literatura_educativa", "literatura_educativa", "literatura_educativa", "habitos_de_estudio"),
    pregunta = c(
      "Que evidencia confirma que la poesia favorece la memoria?",
      "Que evidencia confirma que los poemas infantiles favorecen el recuerdo?",
      "Que evidencia confirma que la poesia estimula el aprendizaje?",
      "Que evidencia confirma que dormir bien favorece la concentracion?"
    ),
    lectura = c(
      "Ejemplo principal usado para mostrar nucleo semantico y apoyos contextuales.",
      "Ejemplo de especificacion: el foco pasa de memoria a recuerdo.",
      "Ejemplo de generalidad: el foco pasa de memoria al aprendizaje.",
      "Ejemplo para usuario final: evidencia directa con patron ayuda a mejorar."
    ),
    stringsAsFactors = FALSE
  )
}

#' Obtener un ejemplo demostrativo de expansion semantica
#'
#' @param id Identificador del ejemplo. Consulte el catalogo.
#' @return Lista con `id`, `titulo`, `fuente`, `pregunta` y `lectura`.
#' @export
obtener_ejemplo_demostrativo_expansion_semantica_ds <- function(id = "poesia_memoria") {
  cat <- catalogo_ejemplos_demostrativos_expansion_semantica_ds()
  id <- as.character(id[[1]])
  if (!id %in% cat$id) {
    stop("id no reconocido. Use catalogo_ejemplos_demostrativos_expansion_semantica_ds().")
  }
  fila <- cat[cat$id == id, , drop = FALSE]
  fuente <- if (id == "sueno_concentracion") .exp_sem_fuente_demo_sueno_v0182() else .exp_sem_fuente_demo_poesia_v0181()
  list(
    id = fila$id[[1]],
    titulo = fila$titulo[[1]],
    dominio = fila$dominio[[1]],
    fuente = fuente,
    pregunta = fila$pregunta[[1]],
    lectura = fila$lectura[[1]]
  )
}

# Redaccion final usuario v0.1.8.2.8 -------------------------------------
# Refuerzo posterior para articulos, concordancia y contracciones frecuentes.
.exp_sem_pulir_respuesta_usuario_v01828 <- function(x) {
  x <- as.character(x)
  x <- gsub("\\balimentacion saludable aporta\\b", "la alimentacion saludable aporta", x)
  x <- gsub("\\bque alimentacion saludable aporta\\b", "que la alimentacion saludable aporta", x)
  x <- gsub("\\balimentos ultraprocesados afecta\\b", "los alimentos ultraprocesados afectan", x)
  x <- gsub("\\bque alimentos ultraprocesados afecta\\b", "que los alimentos ultraprocesados afectan", x)
  x <- gsub("\\bcontribuye a el\\b", "contribuye al", x)
  x <- gsub("\\bcontribuyen a el\\b", "contribuyen al", x)
  x <- gsub("\\bcontribuye a la rendimiento\\b", "contribuye al rendimiento", x)
  x <- gsub("\\s+", " ", x)
  trimws(x)
}

# v0.1.8.2.8: se redefine la funcion publica para aplicar el pulido final sin
# alterar el diagnostico, acoplamiento ni relaciones internas.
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
  respuesta <- .exp_sem_pulir_respuesta_usuario_v01828(respuesta)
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
      "Respuesta de usuario final construida con evidencia directa de la fuente y apoyo semantico interno."
    } else {
      "Respuesta de usuario final construida desde acoplamiento exploratorio."
    }
  )
  class(out) <- c("respuesta_usuario_expansion_semantica_ds", class(out))
  out
}

# Redaccion final usuario v0.1.8.2.10 ------------------------------------
# Corrige duplicacion de articulos producida por pulidos sucesivos y evita
# formular "aporta la energia" cuando la respuesta natural es "aporta energia".
.exp_sem_pulir_respuesta_usuario_v018210 <- function(x) {
  x <- .exp_sem_pulir_respuesta_usuario_v01828(x)
  x <- as.character(x)
  # Duplicaciones de articulos por reemplazos sobre frases ya articuladas.
  x <- gsub("\\bla la alimentacion\\b", "la alimentacion", x)
  x <- gsub("\\buna la alimentacion\\b", "una alimentacion", x)
  x <- gsub("\\bel el rendimiento\\b", "el rendimiento", x)
  x <- gsub("\\blos los alimentos\\b", "los alimentos", x)
  x <- gsub("\\bla la atencion\\b", "la atencion", x)
  x <- gsub("\\bla la concentracion\\b", "la concentracion", x)
  # Uso natural para energia en el patron de aporte.
  x <- gsub("\\baporta la energia\\b", "aporta energia", x)
  x <- gsub("\\baportar la energia\\b", "aportar energia", x)
  # Contracciones y espacios.
  x <- .exp_sem_contraer_preposicion_articulo_usuario_v01827(x)
  x <- gsub("\\s+", " ", x)
  trimws(x)
}

# v0.1.8.2.10: se redefine la funcion publica para aplicar el pulido final
# posterior a v0.1.8.2.8, sin modificar relaciones internas ni trazabilidad.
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
      "Respuesta de usuario final construida con evidencia directa de la fuente y apoyo semantico interno."
    } else {
      "Respuesta de usuario final construida desde acoplamiento exploratorio."
    }
  )
  class(out) <- c("respuesta_usuario_expansion_semantica_ds", class(out))
  out
}
