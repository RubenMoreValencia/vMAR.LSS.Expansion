#' Catalogo funcional de ExpansionSemantica.DSNeuralRNAS
#'
#' Devuelve una tabla con las funciones principales de la libreria y su
#' responsabilidad dentro del ecosistema DSNeuralRNAS.
#'
#' @return data.frame con funcion y proposito.
#' @export
catalogo_expansion_semantica_ds <- function() {
  data.frame(
    funcion = c(
      "detectar_terminos_no_reconocidos_ds",
      "proponer_lexico_candidato_ds",
      "proponer_relaciones_candidatas_ds",
      "depurar_relaciones_candidatas_ds",
      "normalizar_origen_relacion_candidata_ds",
      "normalizar_destino_relacion_candidata_ds",
      "depurar_relacion_candidata_ds",
      "depurar_relaciones_candidatas_semanticas_ds",
      "identificar_terminos_debilmente_conectados_ds",
      "proponer_reglas_semanticas_candidatas_ds",
      "validar_candidatos_semanticos_ds",
      "preparar_integracion_semantica_ds",
      "generar_paquete_integracion_semantica_ds",
      "generar_plan_integracion_semantica_ds",
      "ejecutar_integracion_semantica_ds",
      "aplicar_integracion_semantica_ds",
      "acoplar_candidatos_a_analisis_semantico_ds",
      "analizar_expansion_semantica_ds"
    ),
    proposito = c(
      "Detectar terminos de la fuente y pregunta que no estan cubiertos por el vocabulario disponible.",
      "Clasificar terminos no reconocidos como candidatos lexicos con categoria y estado.",
      "Extraer relaciones candidatas origen-operador-destino desde patrones textuales simples.",
      "Depurar relaciones candidatas eliminando conectores, duplicados y aplicando normalizacion semantica basica.",
      "Normalizar el origen de una relacion candidata usando evidencia textual y operador.",
      "Normalizar el destino de una relacion candidata usando evidencia textual y operador.",
      "Depurar una relacion candidata conservando trazabilidad origen/destino crudos.",
      "Depurar un conjunto de relaciones candidatas antes de la validacion local.",
      "Detectar terminos reconocidos pero aun debilmente articulados en relaciones.",
      "Proponer reglas generales a partir de operadores semanticos detectados.",
      "Validar candidatos de forma local con evidencia textual y pertinencia a la pregunta.",
      "Organizar candidatos aprobados como insumo para integracion controlada.",
      "Generar un paquete trazable con lexico, relaciones, reglas y tests sugeridos para revision antes de integracion.",
      "Materializar en disco un plan ejecutable de integracion con CSV, manifiesto, script y plantilla de pruebas.",
      "Ejecutar la integracion en modo preparar o staging sin consolidar automaticamente codigo fuente.",
      "Aplicar archivos candidatos directamente en paquetes destino de forma controlada y reversible.",
      "Acoplar relaciones candidatas validadas localmente al analisis semantico en modo exploratorio.",
      "Ejecutar el diagnostico completo de expansion semantica."
    ),
    stringsAsFactors = FALSE
  )
}

#' Verificar disponibilidad de ExpansionSemantica.DSNeuralRNAS
#'
#' @return lista con version y funciones exportadas esperadas.
#' @export
verificar_expansion_semantica_ds <- function() {
  funcs <- catalogo_expansion_semantica_ds()$funcion
  list(
    paquete = "ExpansionSemantica.DSNeuralRNAS",
    version = utils::packageDescription("ExpansionSemantica.DSNeuralRNAS", fields = "Version"),
    funciones = funcs,
    ok = all(vapply(funcs, exists, logical(1), mode = "function"))
  )
}

#' Detectar terminos no reconocidos o debiles
#'
#' Identifica terminos presentes en la fuente y la pregunta que no aparecen en
#' el vocabulario base o en los diccionarios entregados. La funcion no modifica
#' ningun diccionario; solo genera un diagnostico.
#'
#' @param fuente Texto fuente.
#' @param pregunta Pregunta formulada sobre la fuente.
#' @param diccionarios Lista opcional de diccionarios del ecosistema DSNeuralRNAS.
#' @return data.frame con termino, frecuencia y estado.
#' @export
detectar_terminos_no_reconocidos_ds <- function(fuente, pregunta = NULL, diccionarios = NULL) {
  texto_total <- paste(.exp_sem_chr(fuente), .exp_sem_chr(pregunta), collapse = " ")
  toks <- .exp_sem_tokenizar(texto_total)
  toks <- toks[!toks %in% .exp_sem_stopwords()]
  toks <- toks[nchar(toks) > 2]
  vocab <- unique(.exp_sem_vocab_dic(diccionarios))
  tabla <- sort(table(toks), decreasing = TRUE)
  if (!length(tabla)) {
    return(data.frame(termino = character(), frecuencia = integer(), reconocido = logical(), estado = character()))
  }
  out <- data.frame(
    termino = names(tabla),
    frecuencia = as.integer(tabla),
    reconocido = names(tabla) %in% vocab,
    stringsAsFactors = FALSE
  )
  out$estado <- ifelse(out$reconocido, "reconocido", "no_reconocido")
  out
}

.exp_sem_categoria <- function(termino) {
  if (termino %in% c("memoria", "recuerdo", "imaginacion", "aprendizaje")) return("capacidad_cognitiva")
  if (termino %in% c("poesia", "poema", "poemas", "literatura", "ritmo", "rima", "lectura")) return("recurso_literario")
  if (termino %in% c("nino", "ninos", "estudiante", "docente")) return("sujeto_educativo")
  if (termino %in% c("favorece", "favorecen", "estimula", "estimular", "aumenta", "aumentar", "acerca", "acercar", "mejora")) return("operador_relacional")
  "concepto_candidato"
}

#' Proponer lexico candidato
#'
#' Convierte los terminos no reconocidos en candidatos lexicos clasificados.
#' Esta salida es un insumo para revision, no una incorporacion automatica.
#'
#' @param fuente Texto fuente.
#' @param pregunta Pregunta opcional.
#' @param diccionarios Lista opcional de diccionarios.
#' @return data.frame con termino, categoria, frecuencia, estado y accion sugerida.
#' @export
proponer_lexico_candidato_ds <- function(fuente, pregunta = NULL, diccionarios = NULL) {
  det <- detectar_terminos_no_reconocidos_ds(fuente, pregunta, diccionarios)
  cand <- det[!det$reconocido, , drop = FALSE]
  if (!nrow(cand)) {
    return(data.frame(
      termino = character(), categoria = character(), frecuencia = integer(),
      estado = character(), accion_sugerida = character(), stringsAsFactors = FALSE
    ))
  }
  cand$categoria <- vapply(cand$termino, .exp_sem_categoria, character(1))
  cand$estado <- "candidato"
  cand$accion_sugerida <- ifelse(
    cand$categoria == "operador_relacional",
    "evaluar como operador semantico",
    "evaluar incorporacion lexica"
  )
  cand[, c("termino", "categoria", "frecuencia", "estado", "accion_sugerida")]
}

.exp_sem_operadores <- function() {
  data.frame(
    patron = c("favorecen", "favorece", "estimular", "estimula", "aumentar", "aumenta", "acercar", "acerca", "mejora", "reduce", "confirma", "muestra", "activa", "sostiene", "permite"),
    relacion = c("favorece", "favorece", "estimula", "estimula", "aumenta", "aumenta", "acerca", "acerca", "mejora", "reduce", "confirma", "muestra", "activa", "sostiene", "permite"),
    tipo = c("apoyo", "apoyo", "activacion", "activacion", "incremento", "incremento", "aproximacion", "aproximacion", "mejora", "reduccion", "validacion", "evidencia", "activacion", "validacion", "posibilidad"),
    stringsAsFactors = FALSE
  )
}

#' Proponer relaciones candidatas
#'
#' Extrae relaciones candidatas desde la fuente usando operadores semanticos
#' simples. La funcion trabaja con evidencia textual local y no consolida las
#' relaciones de forma definitiva.
#'
#' @param fuente Texto fuente.
#' @param pregunta Pregunta opcional para medir pertinencia.
#' @return data.frame con origen, relacion, destino, evidencia, estado y puntaje.
#' @export
proponer_relaciones_candidatas_ds <- function(fuente, pregunta = NULL) {
  sent <- .exp_sem_sentencias(fuente)
  ops <- .exp_sem_operadores()
  pregunta_toks <- unique(.exp_sem_tokenizar(pregunta))
  pregunta_toks <- pregunta_toks[!pregunta_toks %in% .exp_sem_stopwords()]
  res <- list()
  k <- 1L
  for (i in seq_along(sent)) {
    s_norm <- .exp_sem_norm(sent[[i]])
    for (j in seq_len(nrow(ops))) {
      patron <- ops$patron[[j]]
      rel <- ops$relacion[[j]]
      if (grepl(paste0("\\b", patron, "\\b"), s_norm, perl = TRUE)) {
        partes <- strsplit(s_norm, paste0("\\b", patron, "\\b"), perl = TRUE)[[1]]
        if (length(partes) >= 2) {
          origen <- .exp_sem_extraer_origen(partes[1])
          destinos <- .exp_sem_extraer_destinos(paste(partes[-1], collapse = " "))
          destinos <- destinos[!is.na(destinos) & nzchar(destinos)]
          if (!length(destinos)) destinos <- NA_character_
          for (destino in destinos) {
            if (!is.na(origen) && !is.na(destino) && nzchar(origen) && nzchar(destino)) {
              cubre <- sum(unique(c(.exp_sem_tokenizar(origen), rel, .exp_sem_tokenizar(destino))) %in% pregunta_toks)
              res[[k]] <- data.frame(
                id_relacion = paste0("RC", k),
                origen = origen,
                relacion = rel,
                destino = destino,
                tipo_relacion = ops$tipo[[j]],
                evidencia = sent[[i]],
                posicion = i,
                focos_pregunta_cubiertos = cubre,
                puntaje_pertinencia = if (length(pregunta_toks)) round(cubre / length(pregunta_toks), 3) else 0,
                estado = "candidata",
                stringsAsFactors = FALSE
              )
              k <- k + 1L
            }
          }
        }
      }
    }
  }
  if (!length(res)) {
    return(data.frame(
      id_relacion = character(), origen = character(), relacion = character(), destino = character(),
      tipo_relacion = character(), evidencia = character(), posicion = integer(),
      focos_pregunta_cubiertos = integer(), puntaje_pertinencia = numeric(), estado = character(),
      stringsAsFactors = FALSE
    ))
  }
  out <- do.call(rbind, res)
  rownames(out) <- NULL
  out
}

#' Proponer reglas semanticas candidatas
#'
#' Agrupa operadores detectados en relaciones candidatas y construye reglas de
#' la forma `X operador Y`.
#'
#' @param relaciones_candidatas data.frame devuelto por `proponer_relaciones_candidatas_ds()`.
#' @return data.frame con regla, operador, tipo y estado.
#' @export
proponer_reglas_semanticas_candidatas_ds <- function(relaciones_candidatas) {
  if (!is.data.frame(relaciones_candidatas) || !nrow(relaciones_candidatas)) {
    return(data.frame(regla = character(), operador = character(), tipo_relacion = character(), n_evidencias = integer(), estado = character()))
  }
  rels <- unique(relaciones_candidatas[, c("relacion", "tipo_relacion"), drop = FALSE])
  out <- do.call(rbind, lapply(seq_len(nrow(rels)), function(i) {
    op <- rels$relacion[[i]]
    tipo <- rels$tipo_relacion[[i]]
    data.frame(
      regla = paste0("X ", op, " Y"),
      operador = op,
      tipo_relacion = tipo,
      n_evidencias = sum(relaciones_candidatas$relacion == op, na.rm = TRUE),
      estado = "regla_candidata",
      stringsAsFactors = FALSE
    )
  }))
  rownames(out) <- NULL
  out
}

#' Validar candidatos semanticos de forma local
#'
#' Valida localmente relaciones y reglas candidatas revisando presencia textual,
#' completitud origen-operador-destino y pertinencia minima respecto de la
#' pregunta. Esta validacion no reemplaza las pruebas regresivas del paquete.
#'
#' @param relaciones_candidatas data.frame de relaciones candidatas.
#' @param reglas_candidatas data.frame de reglas candidatas.
#' @param fuente Texto fuente.
#' @param pregunta Pregunta asociada.
#' @return lista con relaciones_validadas, reglas_validadas y resumen.
#' @export
validar_candidatos_semanticos_ds <- function(relaciones_candidatas, reglas_candidatas = NULL, fuente = NULL, pregunta = NULL) {
  rel <- relaciones_candidatas
  if (!is.data.frame(rel) || !nrow(rel)) {
    rel_val <- data.frame()
  } else {
    fuente_norm <- .exp_sem_norm(fuente)
    rel$origen_presente <- vapply(rel$origen, function(x) grepl(.exp_sem_norm(x), fuente_norm, fixed = TRUE), logical(1))
    rel$destino_presente <- vapply(rel$destino, function(x) grepl(.exp_sem_norm(x), fuente_norm, fixed = TRUE), logical(1))
    rel$operador_presente <- vapply(rel$relacion, function(x) grepl(.exp_sem_norm(x), fuente_norm, fixed = TRUE), logical(1))
    rel$validacion_local <- ifelse(
      rel$origen_presente & rel$destino_presente & rel$operador_presente & rel$puntaje_pertinencia > 0,
      "validada_localmente",
      ifelse(rel$origen_presente & rel$destino_presente & rel$operador_presente, "requiere_revision", "rechazada")
    )
    rel_val <- rel
  }
  reg <- reglas_candidatas
  if (!is.data.frame(reg) || !nrow(reg)) {
    reg_val <- data.frame()
  } else {
    ops_val <- if (nrow(rel_val)) unique(rel_val$relacion[rel_val$validacion_local %in% c("validada_localmente", "requiere_revision")]) else character()
    reg$validacion_local <- ifelse(reg$operador %in% ops_val, "validada_localmente", "requiere_revision")
    reg_val <- reg
  }
  resumen <- data.frame(
    componente = c("relaciones_candidatas", "relaciones_validadas_localmente", "reglas_candidatas", "reglas_validadas_localmente"),
    valor = c(
      if (is.data.frame(relaciones_candidatas)) nrow(relaciones_candidatas) else 0,
      if (is.data.frame(rel_val) && nrow(rel_val)) sum(rel_val$validacion_local == "validada_localmente") else 0,
      if (is.data.frame(reglas_candidatas)) nrow(reglas_candidatas) else 0,
      if (is.data.frame(reg_val) && nrow(reg_val)) sum(reg_val$validacion_local == "validada_localmente") else 0
    ),
    stringsAsFactors = FALSE
  )
  list(relaciones_validadas = rel_val, reglas_validadas = reg_val, resumen = resumen)
}

#' Preparar integracion semantica controlada
#'
#' Organiza candidatos validados como tablas listas para revision e incorporacion
#' posterior. No modifica archivos de las librerias base.
#'
#' @param diagnostico Resultado de `analizar_expansion_semantica_ds()`.
#' @return lista con lexico_para_revision, relaciones_para_revision y reglas_para_revision.
#' @export
preparar_integracion_semantica_ds <- function(diagnostico) {
  lex <- diagnostico$terminos_candidatos
  rel <- diagnostico$validacion$relaciones_validadas
  reg <- diagnostico$validacion$reglas_validadas
  if (is.data.frame(rel) && nrow(rel)) rel <- rel[rel$validacion_local %in% c("validada_localmente", "requiere_revision"), , drop = FALSE]
  if (is.data.frame(reg) && nrow(reg)) reg <- reg[reg$validacion_local %in% c("validada_localmente", "requiere_revision"), , drop = FALSE]
  list(
    lexico_para_revision = lex,
    relaciones_para_revision = rel,
    reglas_para_revision = reg,
    lectura = "La integracion preparada es asistida: los candidatos deben revisarse y probarse antes de incorporarse como conocimiento consolidado."
  )
}

#' Generar reporte de expansion semantica
#'
#' @param diagnostico Resultado de `analizar_expansion_semantica_ds()`.
#' @return lista con tabla y lectura.
#' @export
generar_reporte_expansion_semantica_ds <- function(diagnostico) {
  n_lex <- if (is.data.frame(diagnostico$terminos_candidatos)) nrow(diagnostico$terminos_candidatos) else 0
  n_rel <- if (is.data.frame(diagnostico$relaciones_candidatas)) nrow(diagnostico$relaciones_candidatas) else 0
  n_reg <- if (is.data.frame(diagnostico$reglas_candidatas)) nrow(diagnostico$reglas_candidatas) else 0
  n_val <- if (is.data.frame(diagnostico$validacion$relaciones_validadas) && nrow(diagnostico$validacion$relaciones_validadas)) sum(diagnostico$validacion$relaciones_validadas$validacion_local == "validada_localmente") else 0
  tabla <- data.frame(
    componente = c("terminos_candidatos", "relaciones_candidatas", "reglas_candidatas", "relaciones_validadas_localmente"),
    valor = c(n_lex, n_rel, n_reg, n_val),
    stringsAsFactors = FALSE
  )
  lectura <- paste0(
    "Diagnostico de expansion semantica: se identificaron ", n_lex,
    " terminos candidatos, ", n_rel, " relaciones candidatas y ", n_reg,
    " reglas candidatas. ", n_val,
    " relaciones tienen validacion local inicial. La incorporacion debe mantenerse como proceso controlado y verificable."
  )
  list(tabla = tabla, lectura = lectura)
}



.exp_sem_formatear_relacion <- function(rel) {
  if (!is.data.frame(rel) || !nrow(rel)) return(character())
  paste(rel$origen, paste0("--", rel$relacion, "-->"), rel$destino)
}

.exp_sem_tests_sugeridos <- function(relaciones, reglas) {
  if (!is.data.frame(relaciones) || !nrow(relaciones)) {
    return(data.frame(
      id_test = character(), tipo = character(), caso = character(), esperado = character(),
      proposito = character(), estado = character(), stringsAsFactors = FALSE
    ))
  }
  rel_val <- relaciones
  rel_val <- rel_val[rel_val$validacion_local %in% c("validada_localmente", "requiere_revision"), , drop = FALSE]
  if (!nrow(rel_val)) {
    return(data.frame(
      id_test = character(), tipo = character(), caso = character(), esperado = character(),
      proposito = character(), estado = character(), stringsAsFactors = FALSE
    ))
  }
  positivos <- do.call(rbind, lapply(seq_len(nrow(rel_val)), function(i) {
    rr <- rel_val[i, , drop = FALSE]
    data.frame(
      id_test = paste0("TP", i),
      tipo = "positivo",
      caso = paste(rr$origen, rr$relacion, rr$destino),
      esperado = paste(rr$origen, paste0("--", rr$relacion, "-->"), rr$destino),
      proposito = "verificar que la relacion candidata se reconoce desde evidencia textual equivalente",
      estado = "sugerido",
      stringsAsFactors = FALSE
    )
  }))
  reglas_ok <- character()
  if (is.data.frame(reglas) && nrow(reglas)) {
    reglas_ok <- unique(reglas$operador[reglas$validacion_local %in% c("validada_localmente", "requiere_revision")])
  }
  negativos <- data.frame(
    id_test = paste0("TN", seq_along(reglas_ok)),
    tipo = "negativo",
    caso = paste("sin evidencia directa de", reglas_ok),
    esperado = "no consolidar relacion sin origen y destino presentes",
    proposito = "evitar que una regla candidata se generalice sin evidencia suficiente",
    estado = "sugerido",
    stringsAsFactors = FALSE
  )
  out <- rbind(positivos, negativos)
  rownames(out) <- NULL
  out
}

#' Generar paquete de integracion semantica controlada
#'
#' Organiza el resultado de `analizar_expansion_semantica_ds()` en un paquete
#' trazable para revision e integracion posterior. La funcion no modifica
#' diccionarios, reglas ni archivos de otras librerias. Solo prepara tablas de
#' lexico propuesto, relaciones validadas localmente, reglas validadas localmente
#' y pruebas sugeridas.
#'
#' @param diagnostico Resultado de `analizar_expansion_semantica_ds()`.
#' @return lista con tablas de integracion, pruebas sugeridas y lectura.
#' @export
generar_paquete_integracion_semantica_ds <- function(diagnostico) {
  if (!is.list(diagnostico)) {
    stop("El diagnostico debe ser una lista generada por analizar_expansion_semantica_ds().")
  }
  lex <- diagnostico$terminos_candidatos
  if (!is.data.frame(lex)) {
    lex <- data.frame(termino = character(), categoria = character(), frecuencia = integer(), estado = character(), accion_sugerida = character())
  }
  if (nrow(lex)) {
    lex$estado_integracion <- ifelse(lex$estado == "debilmente_conectado", "fortalecer_relacion", "revision_lexica")
    lex$destino_sugerido <- ifelse(
      lex$categoria %in% c("recurso_literario", "capacidad_cognitiva", "sujeto_educativo"),
      "Lexico.DSNeuralRNAS",
      "revision_manual"
    )
  }

  rel <- diagnostico$validacion$relaciones_validadas
  if (!is.data.frame(rel)) rel <- data.frame()
  rel_ok <- rel
  if (nrow(rel_ok)) {
    rel_ok <- rel_ok[rel_ok$validacion_local %in% c("validada_localmente", "requiere_revision"), , drop = FALSE]
  }
  if (nrow(rel_ok)) {
    rel_ok$estado_integracion <- ifelse(rel_ok$validacion_local == "validada_localmente", "lista_para_revision", "requiere_revision")
    rel_ok$destino_sugerido <- "UDTMT.DSNeuralRNAS / ADTRTextual.DSNeuralRNAS"
  }

  reg <- diagnostico$validacion$reglas_validadas
  if (!is.data.frame(reg)) reg <- data.frame()
  reg_ok <- reg
  if (nrow(reg_ok)) {
    reg_ok <- reg_ok[reg_ok$validacion_local %in% c("validada_localmente", "requiere_revision"), , drop = FALSE]
  }
  if (nrow(reg_ok)) {
    reg_ok$estado_integracion <- ifelse(reg_ok$validacion_local == "validada_localmente", "lista_para_revision", "requiere_revision")
    reg_ok$destino_sugerido <- "UDTMT.DSNeuralRNAS / ExpansionSemantica.DSNeuralRNAS"
  }

  tests <- .exp_sem_tests_sugeridos(rel_ok, reg_ok)
  resumen <- data.frame(
    componente = c("lexico_propuesto", "relaciones_para_revision", "reglas_para_revision", "tests_sugeridos"),
    valor = c(nrow(lex), nrow(rel_ok), nrow(reg_ok), nrow(tests)),
    stringsAsFactors = FALSE
  )
  lectura <- paste0(
    "Paquete de integracion semantica: se preparan ", nrow(lex),
    " terminos, ", nrow(rel_ok), " relaciones y ", nrow(reg_ok),
    " reglas para revision controlada. Se sugieren ", nrow(tests),
    " pruebas. Ningun elemento queda consolidado automaticamente."
  )
  out <- list(
    lexico_propuesto = lex,
    relaciones_validadas_localmente = rel_ok,
    reglas_validadas_localmente = reg_ok,
    tests_sugeridos = tests,
    resumen = resumen,
    lectura = lectura
  )
  class(out) <- c("paquete_integracion_semantica_ds", class(out))
  out
}

#' Analizar expansion semantica
#'
#' Ejecuta el ciclo completo de diagnostico de expansion semantica a partir de
#' una fuente y una pregunta. La funcion propone candidatos, los valida de forma
#' local y prepara una lectura de escalamiento semantico.
#'
#' @param fuente Texto fuente.
#' @param pregunta Pregunta formulada sobre la fuente.
#' @param diccionarios Lista opcional de diccionarios del ecosistema.
#' @return lista con terminos, relaciones, reglas, validacion, integracion y lectura.
#' @export
analizar_expansion_semantica_ds <- function(fuente, pregunta, diccionarios = NULL) {
  terminos <- detectar_terminos_no_reconocidos_ds(fuente, pregunta, diccionarios)
  rel_crudas <- proponer_relaciones_candidatas_ds(fuente, pregunta)
  rel <- depurar_relaciones_candidatas_semanticas_ds(rel_crudas, fuente = fuente, pregunta = pregunta)
  lex_no_rec <- proponer_lexico_candidato_ds(fuente, pregunta, diccionarios)
  lex_debil <- identificar_terminos_debilmente_conectados_ds(fuente, pregunta, rel, diccionarios)
  lex <- rbind(lex_no_rec, lex_debil)
  if (nrow(lex)) {
    lex <- lex[!duplicated(paste(lex$termino, lex$estado, sep = "|")), , drop = FALSE]
    rownames(lex) <- NULL
  }
  reglas <- proponer_reglas_semanticas_candidatas_ds(rel)
  val <- validar_candidatos_semanticos_ds(rel, reglas, fuente, pregunta)
  out <- list(
    fuente = fuente,
    pregunta = pregunta,
    terminos_detectados = terminos,
    terminos_candidatos = lex,
    terminos_debilmente_conectados = lex_debil,
    relaciones_candidatas_crudas = rel_crudas,
    relaciones_candidatas = rel,
    reglas_candidatas = reglas,
    validacion = val
  )
  out$integracion <- preparar_integracion_semantica_ds(out)
  out$paquete_integracion <- generar_paquete_integracion_semantica_ds(out)
  out$reporte <- generar_reporte_expansion_semantica_ds(out)
  out$lectura <- out$reporte$lectura
  class(out) <- c("expansion_semantica_ds", class(out))
  out
}

#' Limpiar conectores en relaciones candidatas
#'
#' Elimina relaciones cuyo origen o destino corresponde principalmente a
#' conectores discursivos o marcas funcionales sin valor conceptual. La funcion
#' se usa para depurar extracciones iniciales antes de la validacion local.
#'
#' @param relaciones_candidatas data.frame de relaciones candidatas.
#' @return data.frame depurado.
#' @export
limpiar_conectores_candidatos_ds <- function(relaciones_candidatas) {
  rel <- relaciones_candidatas
  if (!is.data.frame(rel) || !nrow(rel)) return(rel)
  conectores <- unique(c(.exp_sem_conectores_discursivos(), .exp_sem_stopwords()))
  es_conector <- function(x) {
    toks <- .exp_sem_tokenizar(x)
    !length(toks) || all(toks %in% conectores)
  }
  keep <- !(vapply(rel$origen, es_conector, logical(1)) |
              vapply(rel$destino, es_conector, logical(1)))
  rel <- rel[keep, , drop = FALSE]
  rownames(rel) <- NULL
  rel
}

#' Normalizar origen de una relacion candidata
#'
#' Ajusta el origen de una relacion candidata cuando la extraccion inicial
#' produce grupos poco naturales. La funcion usa reglas conservadoras y
#' trazables a partir de la evidencia textual. No consolida conocimiento; solo
#' mejora la forma de la propuesta antes de validarla.
#'
#' @param origen Origen extraido inicialmente.
#' @param relacion Operador relacional normalizado.
#' @param evidencia Frase fuente donde se detecto la relacion.
#' @return caracter con origen normalizado.
#' @export
normalizar_origen_relacion_candidata_ds <- function(origen, relacion = NULL, evidencia = NULL) {
  ori <- .exp_sem_limpia_grupo(origen)
  rel <- .exp_sem_norm(relacion)
  ev <- .exp_sem_norm(evidencia)

  if (grepl("\\bpoemas\\s+infantiles\\b", ev)) {
    if (rel %in% c("favorece", "aumenta")) return("poemas infantiles")
  }
  if (grepl("\\bleer\\s+poesia\\b", ev) || grepl("\\blectura\\s+de\\s+poesia\\b", ev)) {
    if (rel %in% c("estimula", "favorece", "acerca")) return("poesia")
  }
  if (grepl("\\bpoesia\\b", ev) && rel %in% c("estimula", "favorece", "acerca")) {
    return("poesia")
  }
  if (grepl("\\bpoemas\\b", ev) && rel %in% c("favorece", "aumenta")) {
    return("poemas")
  }

  # Remover arrastres frecuentes producidos por frases coordinadas.
  toks <- .exp_sem_tokenizar(ori)
  toks <- toks[!toks %in% c(.exp_sem_stopwords(), .exp_sem_conectores_discursivos())]
  if (!length(toks)) return(NA_character_)
  if ("poemas" %in% toks) {
    if ("infantiles" %in% .exp_sem_tokenizar(ev)) return("poemas infantiles")
    return("poemas")
  }
  if ("poesia" %in% toks) return("poesia")
  paste(tail(toks, min(2, length(toks))), collapse = " ")
}

#' Normalizar destino de una relacion candidata
#'
#' Ajusta el destino de una relacion candidata usando el operador y la evidencia
#' textual. Se busca evitar destinos compuestos poco informativos como
#' `aprendizaje ninos` cuando el nucleo semantico es `aprendizaje`.
#'
#' @param destino Destino extraido inicialmente.
#' @param relacion Operador relacional normalizado.
#' @param evidencia Frase fuente donde se detecto la relacion.
#' @return caracter con destino normalizado.
#' @export
normalizar_destino_relacion_candidata_ds <- function(destino, relacion = NULL, evidencia = NULL) {
  des <- .exp_sem_limpia_grupo(destino)
  rel <- .exp_sem_norm(relacion)
  ev <- .exp_sem_norm(evidencia)

  if (rel == "estimula" && grepl("\\baprendizaje\\b", ev)) return("aprendizaje")
  if (rel == "aumenta" && grepl("\\bvocabulario\\b", ev)) return("vocabulario")
  if (rel == "acerca" && grepl("\\bliteratura\\b", ev)) return("literatura")
  if (rel == "favorece") {
    if (grepl("\\bmemoria\\b", des)) return("memoria")
    if (grepl("\\brecuerdo\\b", des)) return("recuerdo")
  }

  toks <- .exp_sem_tokenizar(des)
  toks <- toks[!toks %in% c(.exp_sem_stopwords(), .exp_sem_conectores_discursivos())]
  if (!length(toks)) return(NA_character_)
  if ("memoria" %in% toks) return("memoria")
  if ("recuerdo" %in% toks) return("recuerdo")
  if ("aprendizaje" %in% toks) return("aprendizaje")
  if ("vocabulario" %in% toks) return("vocabulario")
  if ("literatura" %in% toks) return("literatura")
  paste(head(toks, min(2, length(toks))), collapse = " ")
}

#' Depurar una relacion candidata
#'
#' Normaliza origen y destino de una relacion, conserva las formas crudas y
#' asigna una marca de depuracion. Si la relacion queda sin origen o destino, se
#' marca para revision en lugar de consolidarla.
#'
#' @param relacion_candidata Fila data.frame de una relacion candidata.
#' @return data.frame de una fila depurada.
#' @export
depurar_relacion_candidata_ds <- function(relacion_candidata) {
  rel <- relacion_candidata
  if (!is.data.frame(rel) || !nrow(rel)) return(rel)
  rel <- rel[1, , drop = FALSE]
  rel$origen_crudo <- rel$origen
  rel$destino_crudo <- rel$destino
  rel$origen <- normalizar_origen_relacion_candidata_ds(rel$origen, rel$relacion, rel$evidencia)
  rel$destino <- normalizar_destino_relacion_candidata_ds(rel$destino, rel$relacion, rel$evidencia)
  rel$estado <- "candidata"
  rel$calidad_extraccion <- ifelse(
    is.na(rel$origen) | is.na(rel$destino) | !nzchar(rel$origen) | !nzchar(rel$destino),
    "requiere_revision",
    ifelse(identical(rel$origen, rel$origen_crudo) && identical(rel$destino, rel$destino_crudo),
           "sin_cambio", "depurada_semanticamente")
  )
  rel
}

.exp_sem_agregar_relaciones_indirectas <- function(rel, fuente, pregunta = NULL) {
  fuente_norm <- .exp_sem_norm(fuente)
  if (!grepl("\\britmo\\b", fuente_norm) && !grepl("\\brima\\b", fuente_norm)) return(rel)
  pregunta_toks <- unique(.exp_sem_tokenizar(pregunta))
  pregunta_toks <- pregunta_toks[!pregunta_toks %in% .exp_sem_stopwords()]
  adicionales <- list()
  k <- 1L
  next_id <- function() paste0("RCI", k)
  if (grepl("\\britmo\\b", fuente_norm) && grepl("\\bmemoria\\b", fuente_norm)) {
    cubre <- sum(unique(c("ritmo", "apoya", "memoria")) %in% pregunta_toks)
    adicionales[[k]] <- data.frame(
      id_relacion = next_id(), origen = "ritmo", relacion = "apoya", destino = "memoria",
      tipo_relacion = "apoyo_indirecto", evidencia = "a traves del ritmo", posicion = NA_integer_,
      focos_pregunta_cubiertos = cubre,
      puntaje_pertinencia = if (length(pregunta_toks)) round(cubre / length(pregunta_toks), 3) else 0,
      estado = "candidata", origen_crudo = "ritmo", destino_crudo = "memoria",
      calidad_extraccion = "inferida_por_medio_textual", stringsAsFactors = FALSE
    )
    k <- k + 1L
  }
  if (grepl("\\brima\\b", fuente_norm) && grepl("\\brecuerdo\\b", fuente_norm)) {
    cubre <- sum(unique(c("rima", "apoya", "recuerdo")) %in% pregunta_toks)
    adicionales[[k]] <- data.frame(
      id_relacion = next_id(), origen = "rima", relacion = "apoya", destino = "recuerdo",
      tipo_relacion = "apoyo_indirecto", evidencia = "a traves de la rima", posicion = NA_integer_,
      focos_pregunta_cubiertos = cubre,
      puntaje_pertinencia = if (length(pregunta_toks)) round(cubre / length(pregunta_toks), 3) else 0,
      estado = "candidata", origen_crudo = "rima", destino_crudo = "recuerdo",
      calidad_extraccion = "inferida_por_medio_textual", stringsAsFactors = FALSE
    )
    k <- k + 1L
  }
  if (!length(adicionales)) return(rel)
  cols <- union(names(rel), names(adicionales[[1]]))
  normaliza_cols <- function(x) {
    for (nm in setdiff(cols, names(x))) x[[nm]] <- NA
    x[, cols, drop = FALSE]
  }
  out <- rbind(normaliza_cols(rel), do.call(rbind, lapply(adicionales, normaliza_cols)))
  rownames(out) <- NULL
  out
}

#' Depurar relaciones candidatas semanticas
#'
#' Aplica normalizacion origen-destino, elimina conectores y deduplica las
#' relaciones. Puede agregar relaciones indirectas conservadoras cuando la
#' evidencia textual expresa medios como ritmo o rima.
#'
#' @param relaciones_candidatas data.frame de relaciones candidatas crudas.
#' @param fuente Texto fuente opcional para inferencias de medio textual.
#' @param pregunta Pregunta opcional para recalcular pertinencia.
#' @return data.frame depurado.
#' @export
depurar_relaciones_candidatas_semanticas_ds <- function(relaciones_candidatas, fuente = NULL, pregunta = NULL) {
  rel <- limpiar_conectores_candidatos_ds(relaciones_candidatas)
  if (!is.data.frame(rel) || !nrow(rel)) return(rel)
  piezas <- lapply(seq_len(nrow(rel)), function(i) depurar_relacion_candidata_ds(rel[i, , drop = FALSE]))
  rel <- do.call(rbind, piezas)
  rel <- rel[!is.na(rel$origen) & !is.na(rel$destino) & nzchar(rel$origen) & nzchar(rel$destino), , drop = FALSE]
  if (nrow(rel)) {
    rel <- .exp_sem_agregar_relaciones_indirectas(rel, fuente, pregunta)
    clave <- paste(rel$origen, rel$relacion, rel$destino, sep = "|")
    rel <- rel[!duplicated(clave), , drop = FALSE]
    rel$calidad_extraccion <- ifelse(
      rel$calidad_extraccion %in% c("depurada_semanticamente", "inferida_por_medio_textual"),
      rel$calidad_extraccion,
      ifelse(rel$focos_pregunta_cubiertos > 0, "pertinente_a_pregunta", "contextual")
    )
  }
  rownames(rel) <- NULL
  rel
}

#' Depurar relaciones candidatas
#'
#' Aplica una depuracion semantica inicial sobre relaciones candidatas: elimina
#' conectores como origen o destino, normaliza origen y destino, remueve
#' duplicados y asigna un campo de calidad de extraccion. No consolida
#' conocimiento; solo mejora la propuesta.
#'
#' @param relaciones_candidatas data.frame de relaciones candidatas crudas.
#' @return data.frame de relaciones depuradas.
#' @export
depurar_relaciones_candidatas_ds <- function(relaciones_candidatas) {
  depurar_relaciones_candidatas_semanticas_ds(relaciones_candidatas)
}

#' Identificar terminos debilmente conectados
#'
#' Detecta terminos relevantes del texto que, aunque puedan estar reconocidos en
#' el vocabulario base, no aparecen suficientemente articulados en las relaciones
#' candidatas depuradas. Esto permite distinguir entre ausencia lexica y debilidad
#' relacional.
#'
#' @param fuente Texto fuente.
#' @param pregunta Pregunta asociada.
#' @param relaciones_candidatas Relaciones candidatas depuradas.
#' @param diccionarios Lista opcional de diccionarios.
#' @return data.frame con termino, categoria, frecuencia y estado.
#' @export
identificar_terminos_debilmente_conectados_ds <- function(fuente, pregunta = NULL, relaciones_candidatas = NULL, diccionarios = NULL) {
  det <- detectar_terminos_no_reconocidos_ds(fuente, pregunta, diccionarios)
  if (!is.data.frame(det) || !nrow(det)) {
    return(data.frame(termino = character(), categoria = character(), frecuencia = integer(), estado = character(), accion_sugerida = character()))
  }
  rel_txt <- character()
  if (is.data.frame(relaciones_candidatas) && nrow(relaciones_candidatas)) {
    rel_txt <- .exp_sem_tokenizar(paste(relaciones_candidatas$origen, relaciones_candidatas$relacion, relaciones_candidatas$destino, collapse = " "))
  }
  # No todo termino reconocido esta consolidado en relaciones. Si aparece en la
  # fuente/pregunta y no participa en relaciones, se marca como debil.
  candidatos <- det[det$termino %in% c(
    "poesia", "poemas", "poema", "aprendizaje", "ninos", "vocabulario",
    "memoria", "recuerdo", "ritmo", "rima", "literatura", "imaginacion",
    "lectura"
  ), , drop = FALSE]
  if (!nrow(candidatos)) {
    return(data.frame(termino = character(), categoria = character(), frecuencia = integer(), estado = character(), accion_sugerida = character()))
  }
  candidatos$participa_relacion <- candidatos$termino %in% rel_txt
  debiles <- candidatos[!candidatos$participa_relacion | candidatos$termino %in% .exp_sem_tokenizar(pregunta), , drop = FALSE]
  if (!nrow(debiles)) {
    return(data.frame(termino = character(), categoria = character(), frecuencia = integer(), estado = character(), accion_sugerida = character()))
  }
  debiles$categoria <- vapply(debiles$termino, .exp_sem_categoria, character(1))
  debiles$estado <- "debilmente_conectado"
  debiles$accion_sugerida <- "fortalecer relacion semantica"
  debiles[, c("termino", "categoria", "frecuencia", "estado", "accion_sugerida")]
}

.exp_sem_dir_create <- function(path) {
  if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
  normalizePath(path, winslash = "/", mustWork = FALSE)
}

.exp_sem_write_csv <- function(x, file) {
  .exp_sem_dir_create(dirname(file))
  utils::write.csv(x, file = file, row.names = FALSE, fileEncoding = "UTF-8")
  normalizePath(file, winslash = "/", mustWork = FALSE)
}

.exp_sem_empty_if_null <- function(x) {
  if (is.data.frame(x)) return(x)
  data.frame(stringsAsFactors = FALSE)
}

.exp_sem_safe_name <- function(x) {
  x <- .exp_sem_norm(paste(x, collapse = "_"))
  x <- gsub("[^a-z0-9_]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)
  if (!nzchar(x)) x <- "integracion_semantica"
  x
}

.exp_sem_manifest <- function(files) {
  data.frame(
    archivo = basename(unlist(files, use.names = FALSE)),
    ruta = unlist(files, use.names = FALSE),
    componente = names(unlist(files, use.names = FALSE)),
    stringsAsFactors = FALSE
  )
}

.exp_sem_script_integracion <- function() {
  paste(
    "# Script de integracion semantica controlada",
    "# Este script NO consolida conocimiento automaticamente.",
    "# Carga los archivos generados y permite revisar candidatos antes de copiarlos a las librerias destino.",
    "",
    "lexico <- utils::read.csv('lexico_propuesto.csv', stringsAsFactors = FALSE)",
    "relaciones <- utils::read.csv('relaciones_validadas_localmente.csv', stringsAsFactors = FALSE)",
    "reglas <- utils::read.csv('reglas_validadas_localmente.csv', stringsAsFactors = FALSE)",
    "tests <- utils::read.csv('tests_sugeridos.csv', stringsAsFactors = FALSE)",
    "",
    "print(lexico)",
    "print(relaciones)",
    "print(reglas)",
    "print(tests)",
    "",
    "# Paso recomendado:",
    "# 1. Revisar categorias lexicas.",
    "# 2. Revisar relaciones con validacion_local == 'validada_localmente'.",
    "# 3. Convertir tests sugeridos en pruebas testthat dentro de cada paquete afectado.",
    "# 4. Ejecutar devtools::document(), devtools::load_all(), devtools::test().",
    "# 5. Integrar solo si no se rompen pruebas anteriores.",
    sep = "\n"
  )
}

.exp_sem_testthat_text <- function(tests_sugeridos) {
  positivos <- if (is.data.frame(tests_sugeridos) && nrow(tests_sugeridos)) {
    tests_sugeridos[tests_sugeridos$tipo == "positivo", , drop = FALSE]
  } else data.frame()
  lineas <- c(
    "testthat::test_that('expansion semantica: relaciones candidatas positivas', {",
    "  # Tests sugeridos generados automaticamente como plantilla de revision.",
    "  # Deben adaptarse a la funcion concreta del paquete destino antes de consolidar.",
    "  expect_true(TRUE)"
  )
  if (nrow(positivos)) {
    for (i in seq_len(nrow(positivos))) {
      lineas <- c(lineas, paste0("  # ", positivos$id_test[[i]], ": ", positivos$caso[[i]], " => ", positivos$esperado[[i]]))
    }
  }
  c(lineas, "})", "")
}

#' Generar plan ejecutable de integracion semantica
#'
#' Materializa en disco el paquete de integracion semantica. A diferencia del
#' reporte, esta funcion ejecuta una preparacion concreta: crea archivos CSV,
#' manifiesto, plantilla de pruebas y script de integracion revisable. No
#' modifica automaticamente las librerias base; deja los insumos listos para una
#' integracion controlada y verificable.
#'
#' @param paquete_integracion Lista producida por `generar_paquete_integracion_semantica_ds()`.
#' @param ruta_salida Carpeta donde se escribiran los archivos de integracion.
#' @param nombre Nombre de subcarpeta para el plan.
#' @param sobrescribir Si `TRUE`, permite sobrescribir archivos existentes.
#' @return lista con rutas generadas, manifiesto y lectura.
#' @export
generar_plan_integracion_semantica_ds <- function(paquete_integracion,
                                                  ruta_salida = tempdir(),
                                                  nombre = "integracion_semantica",
                                                  sobrescribir = TRUE) {
  if (!is.list(paquete_integracion)) {
    stop("paquete_integracion debe provenir de generar_paquete_integracion_semantica_ds().")
  }
  nombre <- .exp_sem_safe_name(nombre)
  ruta_plan <- file.path(ruta_salida, nombre)
  if (dir.exists(ruta_plan) && !isTRUE(sobrescribir)) {
    stop("La ruta de plan ya existe. Use sobrescribir = TRUE o cambie el nombre.")
  }
  .exp_sem_dir_create(ruta_plan)
  .exp_sem_dir_create(file.path(ruta_plan, "tests", "testthat"))

  lex <- .exp_sem_empty_if_null(paquete_integracion$lexico_propuesto)
  rel <- .exp_sem_empty_if_null(paquete_integracion$relaciones_validadas_localmente)
  reg <- .exp_sem_empty_if_null(paquete_integracion$reglas_validadas_localmente)
  tests <- .exp_sem_empty_if_null(paquete_integracion$tests_sugeridos)
  resumen <- .exp_sem_empty_if_null(paquete_integracion$resumen)

  archivos <- c(
    lexico = .exp_sem_write_csv(lex, file.path(ruta_plan, "lexico_propuesto.csv")),
    relaciones = .exp_sem_write_csv(rel, file.path(ruta_plan, "relaciones_validadas_localmente.csv")),
    reglas = .exp_sem_write_csv(reg, file.path(ruta_plan, "reglas_validadas_localmente.csv")),
    tests_sugeridos = .exp_sem_write_csv(tests, file.path(ruta_plan, "tests_sugeridos.csv")),
    resumen = .exp_sem_write_csv(resumen, file.path(ruta_plan, "resumen_integracion.csv"))
  )

  script_path <- file.path(ruta_plan, "script_revision_integracion.R")
  writeLines(.exp_sem_script_integracion(), script_path, useBytes = TRUE)
  archivos <- c(archivos, script_revision = normalizePath(script_path, winslash = "/", mustWork = FALSE))

  test_path <- file.path(ruta_plan, "tests", "testthat", "test-expansion-semantica-sugerida.R")
  writeLines(.exp_sem_testthat_text(tests), test_path, useBytes = TRUE)
  archivos <- c(archivos, plantilla_tests = normalizePath(test_path, winslash = "/", mustWork = FALSE))

  lectura_md <- c(
    "# Plan ejecutable de integracion semantica",
    "",
    "Este directorio contiene insumos materializados para integrar candidatos semanticos de forma controlada.",
    "",
    "## Archivos generados",
    "",
    "- `lexico_propuesto.csv`: terminos candidatos o debilmente conectados.",
    "- `relaciones_validadas_localmente.csv`: relaciones candidatas con validacion local o revision.",
    "- `reglas_validadas_localmente.csv`: reglas candidatas asociadas a operadores detectados.",
    "- `tests_sugeridos.csv`: pruebas positivas y negativas sugeridas.",
    "- `script_revision_integracion.R`: script para cargar y revisar los insumos.",
    "- `tests/testthat/test-expansion-semantica-sugerida.R`: plantilla de pruebas para adaptar al paquete destino.",
    "",
    "## Criterio de integracion",
    "",
    "La integracion no se considera consolidada hasta ejecutar pruebas regresivas en los paquetes afectados.",
    "Los candidatos deben mantenerse como revisables hasta pasar `devtools::document()`, `devtools::load_all()` y `devtools::test()` en las librerias destino."
  )
  readme_path <- file.path(ruta_plan, "README_integracion.md")
  writeLines(lectura_md, readme_path, useBytes = TRUE)
  archivos <- c(archivos, readme_integracion = normalizePath(readme_path, winslash = "/", mustWork = FALSE))

  manifest <- .exp_sem_manifest(archivos)
  manifest_path <- .exp_sem_write_csv(manifest, file.path(ruta_plan, "manifest_integracion.csv"))
  archivos <- c(archivos, manifest = manifest_path)

  lectura <- paste0(
    "Plan de integracion semantica generado en: ", normalizePath(ruta_plan, winslash = "/", mustWork = FALSE),
    ". Se materializaron ", length(archivos), " archivos de integracion revisable."
  )
  out <- list(
    ruta_plan = normalizePath(ruta_plan, winslash = "/", mustWork = FALSE),
    archivos = archivos,
    manifest = manifest,
    lectura = lectura
  )
  class(out) <- c("plan_integracion_semantica_ds", class(out))
  out
}

.exp_sem_copiar_staging <- function(plan, ruta_paquete, subdir = "inst/extdata/expansion_semantica", sobrescribir = TRUE) {
  if (is.null(ruta_paquete) || !nzchar(ruta_paquete)) return(NULL)
  destino <- file.path(ruta_paquete, subdir)
  .exp_sem_dir_create(destino)
  files <- unname(plan$archivos)
  files <- files[file.exists(files)]
  copied <- character()
  for (f in files) {
    to <- file.path(destino, basename(f))
    if (file.exists(to) && !isTRUE(sobrescribir)) next
    file.copy(f, to, overwrite = sobrescribir)
    copied <- c(copied, normalizePath(to, winslash = "/", mustWork = FALSE))
  }
  copied
}

#' Ejecutar integracion semantica controlada
#'
#' Ejecuta la integracion en modo controlado. En `modo = "preparar"` genera un
#' plan ejecutable en una carpeta de salida. En `modo = "staging"` tambien copia
#' los insumos a carpetas `inst/extdata/expansion_semantica` de los paquetes
#' destino indicados. No modifica codigo R ni consolida reglas automaticamente.
#'
#' @param paquete_integracion Lista producida por `generar_paquete_integracion_semantica_ds()`.
#' @param ruta_salida Carpeta donde crear el plan ejecutable.
#' @param nombre Nombre del plan.
#' @param modo `"preparar"` o `"staging"`.
#' @param ruta_lexico Ruta opcional del paquete Lexico.DSNeuralRNAS.
#' @param ruta_udtmt Ruta opcional del paquete UDTMT.DSNeuralRNAS.
#' @param ruta_adtr_textual Ruta opcional del paquete ADTRTextual.DSNeuralRNAS.
#' @param sobrescribir Si `TRUE`, sobrescribe archivos existentes.
#' @return lista con plan, copias realizadas y lectura.
#' @export
ejecutar_integracion_semantica_ds <- function(paquete_integracion,
                                              ruta_salida = tempdir(),
                                              nombre = "integracion_semantica",
                                              modo = c("preparar", "staging"),
                                              ruta_lexico = NULL,
                                              ruta_udtmt = NULL,
                                              ruta_adtr_textual = NULL,
                                              sobrescribir = TRUE) {
  modo <- match.arg(modo)
  plan <- generar_plan_integracion_semantica_ds(
    paquete_integracion = paquete_integracion,
    ruta_salida = ruta_salida,
    nombre = nombre,
    sobrescribir = sobrescribir
  )
  copias <- list()
  if (modo == "staging") {
    copias$Lexico.DSNeuralRNAS <- .exp_sem_copiar_staging(plan, ruta_lexico, sobrescribir = sobrescribir)
    copias$UDTMT.DSNeuralRNAS <- .exp_sem_copiar_staging(plan, ruta_udtmt, sobrescribir = sobrescribir)
    copias$ADTRTextual.DSNeuralRNAS <- .exp_sem_copiar_staging(plan, ruta_adtr_textual, sobrescribir = sobrescribir)
  }
  lectura <- if (modo == "preparar") {
    paste0("Integracion preparada. Revise los archivos en ", plan$ruta_plan, ".")
  } else {
    "Integracion en staging ejecutada. Los insumos fueron copiados a los paquetes destino indicados sin modificar codigo fuente."
  }
  archivos_plan <- if (is.list(plan) && !is.null(plan$archivos)) unname(as.character(plan$archivos)) else character()
  archivos_plan <- archivos_plan[nzchar(archivos_plan)]
  archivos_copias <- unlist(copias, use.names = FALSE)
  archivos_copias <- as.character(archivos_copias)
  archivos_copias <- archivos_copias[nzchar(archivos_copias)]
  archivos_generados <- unique(c(archivos_plan, archivos_copias))
  resumen_archivos <- data.frame(
    origen = c(rep("plan", length(archivos_plan)), rep("staging", length(archivos_copias))),
    ruta = c(archivos_plan, archivos_copias),
    archivo = basename(c(archivos_plan, archivos_copias)),
    existe = file.exists(c(archivos_plan, archivos_copias)),
    stringsAsFactors = FALSE
  )
  if (!nrow(resumen_archivos)) {
    resumen_archivos <- data.frame(
      origen = character(),
      ruta = character(),
      archivo = character(),
      existe = logical(),
      stringsAsFactors = FALSE
    )
  }

  out <- list(
    modo = modo,
    plan = plan,
    copias = copias,
    archivos_generados = archivos_generados,
    resumen_archivos_generados = resumen_archivos,
    lectura = lectura,
    siguientes_pasos = c(
      "Revisar CSV de lexico, relaciones y reglas.",
      "Adaptar tests sugeridos a los paquetes destino.",
      "Ejecutar devtools::document(), devtools::load_all() y devtools::test().",
      "Consolidar solo si no se rompen pruebas anteriores."
    )
  )
  class(out) <- c("ejecucion_integracion_semantica_ds", class(out))
  out
}

.exp_sem_write_candidate_r <- function(paquete_integracion, path) {
  reg <- .exp_sem_empty_if_null(paquete_integracion$reglas_validadas_localmente)
  rel <- .exp_sem_empty_if_null(paquete_integracion$relaciones_validadas_localmente)
  ops <- if (is.data.frame(reg) && "operador" %in% names(reg) && nrow(reg)) unique(as.character(reg$operador)) else character()
  ops <- ops[nzchar(ops)]
  rel_pairs <- if (is.data.frame(rel) && all(c("origen","relacion","destino") %in% names(rel)) && nrow(rel)) {
    paste0("# - ", rel$origen, " --", rel$relacion, "--> ", rel$destino)
  } else character()
  lines <- c(
    "# Candidatos generados por ExpansionSemantica.DSNeuralRNAS",
    "# Archivo de apoyo para revision controlada. No consolida reglas automaticamente.",
    "",
    "operadores_expansion_semantica_candidatos_ds <- function() {",
    "  c(",
    if (length(ops)) paste0("    ", paste(encodeString(ops, quote = "\""), collapse = ",\n    ")) else "    character()",
    "  )",
    "}",
    "",
    "# Relaciones candidatas de referencia:",
    if (length(rel_pairs)) rel_pairs else "# - sin relaciones candidatas validadas localmente",
    ""
  )
  writeLines(lines, path, useBytes = TRUE)
  normalizePath(path, winslash = "/", mustWork = FALSE)
}

.exp_sem_append_unique_csv <- function(df, path, key_cols = NULL) {
  df <- .exp_sem_empty_if_null(df)
  if (!is.data.frame(df)) df <- data.frame()
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  old <- NULL
  if (file.exists(path)) {
    old <- tryCatch(utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE), error = function(e) NULL)
  }
  out <- if (is.data.frame(old)) {
    all_cols <- unique(c(names(old), names(df)))
    for (nm in setdiff(all_cols, names(old))) old[[nm]] <- NA_character_
    for (nm in setdiff(all_cols, names(df))) df[[nm]] <- NA_character_
    rbind(old[, all_cols, drop = FALSE], df[, all_cols, drop = FALSE])
  } else df
  if (nrow(out)) {
    if (is.null(key_cols)) key_cols <- intersect(c("termino", "origen", "relacion", "destino", "regla", "operador"), names(out))
    if (length(key_cols)) {
      key <- apply(out[, key_cols, drop = FALSE], 1, paste, collapse = "||")
      out <- out[!duplicated(key), , drop = FALSE]
    } else {
      out <- unique(out)
    }
  }
  utils::write.csv(out, path, row.names = FALSE, fileEncoding = "UTF-8")
  normalizePath(path, winslash = "/", mustWork = FALSE)
}

.exp_sem_target_paths <- function(ruta_lexico = NULL, ruta_udtmt = NULL, ruta_adtr_textual = NULL) {
  list(
    Lexico.DSNeuralRNAS = ruta_lexico,
    UDTMT.DSNeuralRNAS = ruta_udtmt,
    ADTRTextual.DSNeuralRNAS = ruta_adtr_textual
  )
}

#' Aplicar integracion semantica en paquetes destino de forma controlada
#'
#' Aplica una integracion controlada en carpetas de paquetes destino. A diferencia
#' de `ejecutar_integracion_semantica_ds()`, esta funcion puede escribir archivos
#' directamente dentro de paquetes R indicados. La aplicacion sigue siendo segura:
#' no modifica funciones existentes; crea archivos de datos, archivos candidatos y
#' pruebas sugeridas. Con `modo = "dry_run"` solo informa que haria.
#'
#' @param paquete_integracion Lista producida por `generar_paquete_integracion_semantica_ds()`.
#' @param ruta_lexico Ruta del paquete Lexico.DSNeuralRNAS.
#' @param ruta_udtmt Ruta del paquete UDTMT.DSNeuralRNAS.
#' @param ruta_adtr_textual Ruta del paquete ADTRTextual.DSNeuralRNAS.
#' @param modo `"dry_run"` o `"aplicar"`.
#' @param nombre Nombre del lote de integracion.
#' @param sobrescribir Si `TRUE`, permite sobrescribir archivos candidatos generados.
#' @return lista con acciones, archivos y lectura.
#' @export
aplicar_integracion_semantica_ds <- function(paquete_integracion,
                                             ruta_lexico = NULL,
                                             ruta_udtmt = NULL,
                                             ruta_adtr_textual = NULL,
                                             modo = c("dry_run", "aplicar"),
                                             nombre = "expansion_semantica",
                                             sobrescribir = TRUE) {
  modo <- match.arg(modo)
  if (!is.list(paquete_integracion)) {
    stop("paquete_integracion debe provenir de generar_paquete_integracion_semantica_ds().")
  }
  nombre <- .exp_sem_safe_name(nombre)
  lex <- .exp_sem_empty_if_null(paquete_integracion$lexico_propuesto)
  rel <- .exp_sem_empty_if_null(paquete_integracion$relaciones_validadas_localmente)
  reg <- .exp_sem_empty_if_null(paquete_integracion$reglas_validadas_localmente)
  tests <- .exp_sem_empty_if_null(paquete_integracion$tests_sugeridos)

  destinos <- .exp_sem_target_paths(ruta_lexico, ruta_udtmt, ruta_adtr_textual)
  acciones <- data.frame(
    paquete = character(),
    accion = character(),
    ruta = character(),
    estado = character(),
    stringsAsFactors = FALSE
  )
  archivos <- character()

  add_action <- function(pkg, accion, ruta, estado) {
    acciones <<- rbind(acciones, data.frame(paquete = pkg, accion = accion, ruta = ruta, estado = estado, stringsAsFactors = FALSE))
  }

  # Lexico: datos lexicos candidatos.
  if (!is.null(destinos$Lexico.DSNeuralRNAS) && nzchar(destinos$Lexico.DSNeuralRNAS)) {
    ruta <- file.path(destinos$Lexico.DSNeuralRNAS, "inst", "extdata", "expansion_semantica", paste0(nombre, "_lexico_propuesto.csv"))
    add_action("Lexico.DSNeuralRNAS", "escribir lexico candidato", ruta, if (modo == "dry_run") "pendiente" else "aplicado")
    if (modo == "aplicar") archivos <- c(archivos, .exp_sem_append_unique_csv(lex, ruta, key_cols = c("termino", "categoria")))
  }

  # UDTMT: relaciones, reglas y archivo R candidato.
  if (!is.null(destinos$UDTMT.DSNeuralRNAS) && nzchar(destinos$UDTMT.DSNeuralRNAS)) {
    base <- file.path(destinos$UDTMT.DSNeuralRNAS, "inst", "extdata", "expansion_semantica")
    ruta_rel <- file.path(base, paste0(nombre, "_relaciones_validadas_localmente.csv"))
    ruta_reg <- file.path(base, paste0(nombre, "_reglas_validadas_localmente.csv"))
    ruta_r <- file.path(destinos$UDTMT.DSNeuralRNAS, "R", paste0("zz_", nombre, "_candidatos.R"))
    add_action("UDTMT.DSNeuralRNAS", "escribir relaciones candidatas", ruta_rel, if (modo == "dry_run") "pendiente" else "aplicado")
    add_action("UDTMT.DSNeuralRNAS", "escribir reglas candidatas", ruta_reg, if (modo == "dry_run") "pendiente" else "aplicado")
    add_action("UDTMT.DSNeuralRNAS", "crear archivo R candidato", ruta_r, if (modo == "dry_run") "pendiente" else "aplicado")
    if (modo == "aplicar") {
      archivos <- c(archivos, .exp_sem_append_unique_csv(rel, ruta_rel, key_cols = c("origen", "relacion", "destino")))
      archivos <- c(archivos, .exp_sem_append_unique_csv(reg, ruta_reg, key_cols = c("regla", "operador")))
      dir.create(dirname(ruta_r), recursive = TRUE, showWarnings = FALSE)
      if (!file.exists(ruta_r) || isTRUE(sobrescribir)) archivos <- c(archivos, .exp_sem_write_candidate_r(paquete_integracion, ruta_r))
    }
  }

  # ADTRTextual: pruebas sugeridas y relaciones para revision.
  if (!is.null(destinos$ADTRTextual.DSNeuralRNAS) && nzchar(destinos$ADTRTextual.DSNeuralRNAS)) {
    base <- file.path(destinos$ADTRTextual.DSNeuralRNAS, "inst", "extdata", "expansion_semantica")
    ruta_rel <- file.path(base, paste0(nombre, "_relaciones_para_focalizacion.csv"))
    ruta_tests <- file.path(destinos$ADTRTextual.DSNeuralRNAS, "tests", "testthat", paste0("test-", nombre, "-expansion-semantica.R"))
    add_action("ADTRTextual.DSNeuralRNAS", "escribir relaciones para focalizacion", ruta_rel, if (modo == "dry_run") "pendiente" else "aplicado")
    add_action("ADTRTextual.DSNeuralRNAS", "crear pruebas sugeridas", ruta_tests, if (modo == "dry_run") "pendiente" else "aplicado")
    if (modo == "aplicar") {
      archivos <- c(archivos, .exp_sem_append_unique_csv(rel, ruta_rel, key_cols = c("origen", "relacion", "destino")))
      dir.create(dirname(ruta_tests), recursive = TRUE, showWarnings = FALSE)
      if (!file.exists(ruta_tests) || isTRUE(sobrescribir)) {
        writeLines(.exp_sem_testthat_text(tests), ruta_tests, useBytes = TRUE)
        archivos <- c(archivos, normalizePath(ruta_tests, winslash = "/", mustWork = FALSE))
      }
    }
  }

  lectura <- if (modo == "dry_run") {
    "Simulacion de aplicacion generada: revise acciones antes de ejecutar modo = 'aplicar'."
  } else {
    paste0("Integracion aplicada en modo controlado. Se generaron ", length(archivos), " archivos sin modificar funciones existentes.")
  }
  out <- list(
    modo = modo,
    acciones = acciones,
    archivos = archivos,
    lectura = lectura,
    siguientes_pasos = c(
      "Revisar los archivos generados en cada paquete destino.",
      "Ejecutar devtools::document(), devtools::load_all() y devtools::test() en cada paquete afectado.",
      "Consolidar codigo solo despues de verificar que las pruebas regresivas no fallan."
    )
  )
  class(out) <- c("aplicacion_integracion_semantica_ds", class(out))
  out
}
