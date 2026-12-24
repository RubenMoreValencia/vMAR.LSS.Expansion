# LSS-H18 · Adquisición y curación

## Selección

La entrada contiene candidatos con evidencia, documento y revisión de origen, intervalo de bytes, versión de modelo, puntuación H17, cuatro características y coste estimado entero. La partición declarada debe ser acquisition. El investigador debe verificar la separación documental real respecto del conjunto de prueba. La API no puede verificar el contenido de una declaración externa.

La política activa calcula u = 1 - |2s - 1|. Si falta alcance o existe conflicto, u = 1. La diversidad es la distancia euclídea normalizada mínima a candidatos reservados o aceptados, con valor inicial 1. La prioridad es (0.7u + 0.3d) / coste estimado. Se seleccionan candidatos asequibles de forma codiciosa y los empates se resuelven por identificador. FIFO conserva el orden de entrada como comparación. El presupuesto limita estimaciones por llamada. El coste real de revisión puede superarlo.

## Curación

Cada reserva y revisión incrementa la revisión del candidato. El revisor identifica actor, motivo, coste real y etiqueta 0 o 1 cuando acepta. También puede rechazar o diferir sin etiqueta. Las revisiones obsoletas se rechazan. Reabrir conserva el historial y retira la etiqueta del conjunto exportable hasta una nueva aceptación.

La exportación devuelve solo las últimas etiquetas aceptadas. Las cadenas de salida de la API son referencias a la cola y dejan de ser válidas al liberarla. El consumidor controla la separación por documento y decide cuándo invocar el entrenamiento H17. La API no modifica modelos ni diccionarios automáticamente.

## Límites

La cola y la auditoría nativa son temporales. El consumidor R guarda las trazas y el corpus de demostración en archivos TSV. La persistencia transaccional, identidad autenticada de revisores y concurrencia quedan pendientes. La puntuación H17 no es una probabilidad calibrada. Los pesos de selección son hipótesis fijas del piloto.
