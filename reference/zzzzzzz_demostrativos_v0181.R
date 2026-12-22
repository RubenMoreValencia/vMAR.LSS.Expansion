# Ejemplos demostrativos v0.1.8.1 ---------------------------------------

.exp_sem_fuente_demo_poesia_v0181 <- function() {
  paste(
    "Leer poesia es ideal para estimular el aprendizaje de los ninos.",
    "Ademas de aumentar su vocabulario, los poemas infantiles favorecen la memoria y el recuerdo a traves del ritmo y la rima.",
    "Tambien son excelentes para acercar la literatura a los mas pequenos.",
    "Los ninos podran dejar volar su imaginacion mientras se divierten.",
    sep = "\n"
  )
}

#' Catalogo de ejemplos demostrativos de expansion semantica
#'
#' Devuelve ejemplos preparados para demostrar el ciclo completo de la libreria:
#' diagnostico, paquete de integracion, acoplamiento exploratorio, ruta operativa,
#' verificacion de ecosistema y reporte. Los ejemplos usan textos cortos y
#' trazables, pensados para validacion didactica y reproducible.
#'
#' @return `data.frame` con identificador, titulo, dominio, pregunta y lectura.
#' @export
catalogo_ejemplos_demostrativos_expansion_semantica_ds <- function() {
  data.frame(
    id = c("poesia_memoria", "poesia_recuerdo", "poesia_aprendizaje"),
    titulo = c(
      "Poesia infantil y memoria",
      "Poemas infantiles y recuerdo",
      "Poesia y aprendizaje"
    ),
    dominio = c("literatura_educativa", "literatura_educativa", "literatura_educativa"),
    pregunta = c(
      "Que evidencia confirma que la poesia favorece la memoria?",
      "Que evidencia confirma que los poemas infantiles favorecen el recuerdo?",
      "Que evidencia confirma que la poesia estimula el aprendizaje?"
    ),
    lectura = c(
      "Ejemplo principal usado para mostrar nucleo semantico y apoyos contextuales.",
      "Ejemplo de especificacion: el foco pasa de memoria a recuerdo.",
      "Ejemplo de generalidad: el foco pasa de memoria al aprendizaje."
    ),
    stringsAsFactors = FALSE
  )
}

#' Obtener un ejemplo demostrativo de expansion semantica
#'
#' @param id Identificador del ejemplo. Consulte
#'   `catalogo_ejemplos_demostrativos_expansion_semantica_ds()`.
#' @return Lista con `id`, `titulo`, `fuente`, `pregunta` y `lectura`.
#' @export
obtener_ejemplo_demostrativo_expansion_semantica_ds <- function(id = "poesia_memoria") {
  cat <- catalogo_ejemplos_demostrativos_expansion_semantica_ds()
  id <- as.character(id[[1]])
  if (!id %in% cat$id) {
    stop("id no reconocido. Use catalogo_ejemplos_demostrativos_expansion_semantica_ds().")
  }
  fila <- cat[cat$id == id, , drop = FALSE]
  list(
    id = fila$id[[1]],
    titulo = fila$titulo[[1]],
    dominio = fila$dominio[[1]],
    fuente = .exp_sem_fuente_demo_poesia_v0181(),
    pregunta = fila$pregunta[[1]],
    lectura = fila$lectura[[1]]
  )
}

.exp_sem_nombre_demo_v0181 <- function(id) {
  gsub("[^A-Za-z0-9_]+", "_", tolower(as.character(id[[1]])))
}

#' Ejecutar un ejemplo demostrativo completo de expansion semantica
#'
#' Ejecuta el ciclo completo de la libreria para un ejemplo: diagnostico,
#' paquete de integracion, acoplamiento exploratorio, ruta operativa,
#' verificacion de ecosistema, reporte y, opcionalmente, plan de integracion
#' revisable. No modifica paquetes destino ni consolida conocimiento.
#'
#' @param id Identificador del ejemplo.
#' @param ruta_salida Carpeta para materializar el plan cuando
#'   `preparar_integracion = TRUE`.
#' @param preparar_integracion Si `TRUE`, genera plan y ejecucion en modo
#'   `preparar`.
#' @param verificar_ecosistema Si `TRUE`, verifica disponibilidad de librerias
#'   del ecosistema.
#' @param diccionarios Diccionarios opcionales.
#' @return Lista con ejemplo, diagnostico, paquete, acoplamiento, ruta,
#'   ecosistema, reporte y plan opcional.
#' @export
ejecutar_ejemplo_demostrativo_expansion_semantica_ds <- function(id = "poesia_memoria",
                                                                 ruta_salida = tempdir(),
                                                                 preparar_integracion = FALSE,
                                                                 verificar_ecosistema = TRUE,
                                                                 diccionarios = NULL) {
  ejemplo <- obtener_ejemplo_demostrativo_expansion_semantica_ds(id)
  dx <- analizar_expansion_semantica_ds(
    fuente = ejemplo$fuente,
    pregunta = ejemplo$pregunta,
    diccionarios = diccionarios
  )
  paquete <- generar_paquete_integracion_semantica_ds(diagnostico = dx)
  ac <- acoplar_candidatos_a_analisis_semantico_ds(
    fuente = ejemplo$fuente,
    pregunta = ejemplo$pregunta,
    diagnostico = dx,
    estilo_respuesta = "formal"
  )
  eco <- if (isTRUE(verificar_ecosistema)) {
    verificar_ecosistema_expansion_semantica_ds()
  } else {
    data.frame()
  }
  ruta <- diagnosticar_ruta_expansion_semantica_ds(
    fuente = ejemplo$fuente,
    pregunta = ejemplo$pregunta,
    diagnostico = dx,
    acoplamiento = ac,
    ecosistema = eco
  )
  reporte <- generar_reporte_ecosistema_integracion_ds(
    ruta = ruta,
    ecosistema = eco
  )

  plan <- NULL
  ejecucion <- NULL
  if (isTRUE(preparar_integracion)) {
    nombre <- .exp_sem_nombre_demo_v0181(ejemplo$id)
    plan <- generar_plan_integracion_semantica_ds(
      paquete_integracion = paquete,
      ruta_salida = ruta_salida,
      nombre = nombre
    )
    ejecucion <- ejecutar_integracion_semantica_ds(
      paquete_integracion = paquete,
      ruta_salida = ruta_salida,
      nombre = nombre,
      modo = "preparar"
    )
  }

  lectura <- paste0(
    "Ejemplo demostrativo '", ejemplo$id, "': ",
    "ruta ", ruta$ruta$ruta[[1]], "; ",
    "relaciones usadas ", nrow(ac$relaciones_usadas), "; ",
    "confianza exploratoria ", ac$confianza_exploratoria, "."
  )

  out <- list(
    ejemplo = ejemplo,
    diagnostico = dx,
    paquete_integracion = paquete,
    acoplamiento = ac,
    ruta = ruta,
    ecosistema = eco,
    reporte = reporte,
    plan = plan,
    ejecucion = ejecucion,
    lectura = lectura
  )
  class(out) <- c("ejemplo_demostrativo_expansion_semantica_ds", class(out))
  out
}

#' Ejecutar todos los ejemplos demostrativos de expansion semantica
#'
#' @param ids Vector opcional de identificadores. Si es `NULL`, ejecuta todos
#'   los ejemplos del catalogo.
#' @param preparar_integracion Si `TRUE`, genera planes revisables por ejemplo.
#' @param ruta_salida Carpeta de salida para planes.
#' @return Lista con resultados por ejemplo y resumen tabular.
#' @export
ejecutar_ejemplos_demostrativos_expansion_semantica_ds <- function(ids = NULL,
                                                                  preparar_integracion = FALSE,
                                                                  ruta_salida = tempdir()) {
  cat <- catalogo_ejemplos_demostrativos_expansion_semantica_ds()
  if (is.null(ids)) ids <- cat$id
  ids <- as.character(ids)
  res <- lapply(ids, function(id) {
    ejecutar_ejemplo_demostrativo_expansion_semantica_ds(
      id = id,
      preparar_integracion = preparar_integracion,
      ruta_salida = ruta_salida
    )
  })
  names(res) <- ids
  resumen <- do.call(rbind, lapply(res, function(x) {
    data.frame(
      id = x$ejemplo$id,
      ruta = x$ruta$ruta$ruta[[1]],
      prioridad = x$ruta$ruta$prioridad[[1]],
      relaciones_usadas = nrow(x$acoplamiento$relaciones_usadas),
      nucleares = nrow(x$acoplamiento$relaciones_nucleares_acopladas),
      apoyos = nrow(x$acoplamiento$relaciones_apoyo_acopladas),
      confianza = x$acoplamiento$confianza_exploratoria,
      stringsAsFactors = FALSE
    )
  }))
  list(
    resultados = res,
    resumen = resumen,
    lectura = paste0("Se ejecutaron ", length(res), " ejemplos demostrativos de expansion semantica.")
  )
}
