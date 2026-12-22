# Contratos H08

## Entradas y memoria

`lss_exp_create` construye una copia del vocabulario normalizado a partir de las cinco tablas H03 y del vocabulario base del R. Con NULL utiliza solo el vocabulario base. La carga de tablas y su validación corresponden a H03. El motor no modifica los recursos originales.

`lss_exp_analyze` recibe cadenas UTF-8 terminadas en NUL. Devuelve códigos de estado para argumentos, codificación y memoria. El resultado posee sus cadenas y se libera con `lss_exp_result_free`. Los accesores devuelven vistas de solo lectura válidas hasta liberar el resultado. Los índices de acceso empiezan en cero. Los números de oración empiezan en uno. El cero identifica apoyos sin oración individual. Los intervalos son bytes UTF-8 sobre la fuente original, con inicio incluido y fin excluido. Los apoyos globales tienen intervalo vacío.

## Evidencia y selección

La extracción reconoce los operadores del catálogo R. La normalización española explícita reduce acentos y ñ a ASCII para comparación. El intervalo conserva acceso a la fuente original si el consumidor la mantiene. La presencia local usa búsqueda textual sobre la fuente normalizada. Esta comprobación no establece verdad ni causalidad.

La selección exploratoria distingue núcleo y apoyos. Conserva hasta cinco candidatos y excluye los rechazados localmente. El orden y los apoyos contextuales son una política conservadora propia, con diferencias respecto al acoplamiento completo de R. Las reglas candidatas agrupan por operador y conservan el número de evidencias. Los términos débiles se identifican mediante una lista de dominios del R original.

## Curación

`lss_exp_review` registra aceptación o rechazo humano con responsable y motivo UTF-8. Inicialmente cada candidato está pendiente. Una revisión posterior reemplaza la decisión anterior en memoria. No existe persistencia de historial ni escritura automática en diccionarios. Para uso institucional se requiere una capa externa de almacenamiento y auditoría de decisiones.

## Dependencias

H02 aporta validación UTF-8; H03 suministra tablas; H04–H07 aportan contratos de tipos y contexto opcional. El consumidor mantiene vivas las unidades previas durante la llamada. El resultado H08 no conserva punteros a esas unidades. La vinculación CMake integra las bibliotecas locales y el adaptador oficial ADTR por medio de H07. La API no requiere aprendizaje neuronal.

## Límites

La normalización está orientada al español precompuesto. No implementa normalización Unicode general ni un analizador morfológico multilingüe. Las reglas contextuales de poesía, ritmo y rima proceden del R y requieren validación de dominio antes de generalizarlas. La selección no constituye un modelo estadístico calibrado. Los casos largos requieren evaluación de rendimiento. El adaptador H07 conserva su límite propio de 256 tokens cuando se utiliza.
