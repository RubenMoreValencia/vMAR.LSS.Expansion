# LSS-H25 · Candidato de ampliación

Extensión aditiva para vMAR.LSS.Expansion 0.3.1-h24-candidate. Reutiliza las API públicas de UDTMT y ADTR.Textual mediante adaptadores de lectura. No modifica diccionarios ni publica repositorios.

## Alcance
Stocks con actualización discreta S(t+1)=(1-d)S(t)+entrada-salida, sin valores negativos. Matriz dirigida de candidatos seleccionados, curados o integrados, con suma de puntuaciones por arista. Verificación de caminos proporcionados en orden textual, dentro de una revisión. Estados y eventos con actor y motivo. La integración registra una decisión, sin escribir recursos léxicos. Las puntuaciones son valores de ordenamiento, sin interpretación probabilística.

El adaptador de expansión deja los candidatos en conflicto pendiente de revisión. h25_assess permite registrar una evaluación explícita antes de seleccionar. La comprobación semántica de evidencia y contradicciones requiere revisión externa. Los identificadores y posiciones se suministran desde el texto original y deben verificarse con su documento. La memoria persistente entre procesos sigue a cargo del consumidor. Los adaptadores no sustituyen los contratos históricos.

## Instalación macOS
Extraer el ZIP fuera de la carpeta de bibliotecas. Ejecutar desde la carpeta extraída:
```bash
python3 instalar_H25.py "/Users/rubenmorevalencia/Desktop/vMAR_LSS_Proyecto"
```
El instalador verifica la versión H24, las huellas existentes y el target, respalda CMake y metadatos fuera de la biblioteca, y agrega h25. Si ya existe h25 se detiene. El manifiesto SHA256SUMS histórico queda desactualizado tras la modificación. Regenerarlo solo después de validar y revisar los archivos de distribución.

## Terminal macOS
```bash
cd "/Users/rubenmorevalencia/Desktop/vMAR_LSS_Proyecto/vMAR.LSS.Expansion"
cmake -S . -B build-h25 -DCMAKE_BUILD_TYPE=Release -DCMAKE_C_COMPILER=clang -DBUILD_TESTING=ON
cmake --build build-h25 --parallel
ctest --test-dir build-h25 --output-on-failure
Rscript h25/scripts/validar_H25_R1.R "$PWD/build-h25/lss_h25_eval"
```
Conservar las opciones y prefijos de proveedores usados en H24 si su compilación los requiere. Para sanitizadores ejecutar una compilación separada con -DCMAKE_C_FLAGS="-fsanitize=address,undefined -fno-omit-frame-pointer" y repetir CTest. En RStudio definir Sys.setenv(H25_EVAL=file.path(getwd(),"build-h25","lss_h25_eval")) y ejecutar source("h25/scripts/validar_H25_R1.R") desde la carpeta Expansion, sin argumentos de script externos.

## Lion C
Abrir include/h25.h y src/h25.c dentro de h25. Los adaptadores están en include/h25_adapter.h y src/adapter.c. El proyecto principal incorpora las fuentes mediante h25/CMakeLists.txt.

## Evidencia requerida
Enviar salida CTest y R, resultados de sanitizadores y cualquier error de compilación. La versión H24 se conserva durante la validación. Queda pendiente el cierre formal H25, documentación del contrato del repositorio real, paridad histórica R específica de memoria/transformación/expansión, prueba integrada con corpus y revisión de dependencias. La paridad R incluida cubre únicamente la ecuación sintética de actualización. No publicar aún esta extensión como hito aceptado.

## Prueba independiente del núcleo
```bash
cc -std=c11 -Wall -Wextra -Werror -I include src/h25.c tests/test.c -lm -o /tmp/lss_h25_test
/tmp/lss_h25_test
```
Ejecutar desde la carpeta H25 extraída. Esta prueba no valida la integración con vMAR.
