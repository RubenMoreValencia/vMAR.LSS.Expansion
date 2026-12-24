# LSS-H17 · Alcance científico

## Contrato

Cada relación conserva identificador, documento y un intervalo de bytes UTF-8 [inicio, fin). El adaptador H08 comprueba límites del intervalo sobre el texto entregado. El llamador debe aportar el texto exacto analizado y la evaluación de alcance y conflicto de H15/H16. Los candidatos sin intervalo verificable se abstienen. La identidad documental y la validez semántica de la evidencia requieren verificación externa.

El vector de cuatro componentes contiene cobertura de evidencia respecto de términos de consulta, alineación con la consulta, acuerdo contextual y soporte de alcance. Todos están en [0,1]. El adaptador obtiene los dos primeros del candidato y recibe los otros dos de la evaluación externa. La escala es una hipótesis operativa que debe calibrarse con datos reales.

## Métodos

La regla calcula s = 0.30 f0 + 0.30 f1 + 0.20 f2 + 0.20 f3. Prototypes estima centroides de las dos clases. MLP utiliza una red 4–8–2 con activaciones tanh y sigmoide, inicialización por semilla y 300 pasos Euler de gradiente de error cuadrático. La evolución de parámetros sigue θ(t+Δt) = θ(t) − ηΔt ∇L(θ(t)), con Δt = 0.1 y η = 1. Los resultados de prototipos y las activaciones relativas de MLP se usan como puntuaciones, sin interpretación de probabilidad calibrada.

Los tres métodos aplican las mismas condiciones. Sin evidencia, alcance válido o ante conflicto, se abstienen. Con las condiciones satisfechas se acepta pertinencia desde 0.65, se clasifica no pertinente hasta 0.35 y se abstiene en el intervalo restante. Estos valores son fijos para esta prueba. No hay modificación automática de diccionarios.

## Evaluación

El TSV contiene id, doc, split, label, evidence, scope, conflict, start, end, f0, f1, f2, f3. Las etiquetas son 0 y 1. Cada documento pertenece a un solo conjunto train, validation o test. El ejecutable rechaza identificadores duplicados y documentos compartidos entre conjuntos. La API de entrenamiento recibe únicamente filas etiquetadas y el consumidor debe controlar la partición. Se admiten hasta 512 filas de entrenamiento y 1024 filas totales.

R verifica decisiones, puntuación de la regla, límites, repetibilidad y rechazo de fuga documental. Las semillas 42–44 producen métricas sobre test. Precisión, recall y F1 son selectivos y excluyen abstenciones del cálculo de matriz de confusión. La cobertura informa la proporción de decisiones emitidas. Una métrica indefinida se registra como NA. R consume los modelos C y calcula sus métricas de forma independiente; no reimplementa los optimizadores.

## Límites

El conjunto sintético comprueba funcionamiento. No establece validez externa ni superioridad de los modelos. No se implementan aprendizaje en línea, persistencia en disco, calibración probabilística o resolución automática de equivalencia semántica. Para una evaluación científica se requieren documentos reales, anotaciones independientes, particiones documentales y análisis de errores y cobertura.
