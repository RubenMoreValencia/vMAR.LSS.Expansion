# vMAR.LSS.Expansion · LSS-H08

Candidato 0.1.0-h08 en C23. Expansión semántica exploratoria adaptada de ExpansionSemantica.DSNeuralRNAS. Detecta términos, propone relaciones y reglas, verifica presencia textual, puntúa candidatos y permite registrar decisiones de revisión. Las decisiones se conservan en el resultado en memoria.

## Directorios locales

Extraiga este proyecto como `vMAR.LSS.Expansion` junto a los proyectos ya trabajados.

- vMAR.LSS
- vMAR.LSS.ES
- vMAR.LSS.Lexico
- vMAR.LSS.PLN
- vMAR.LSS.UDTMT
- vMAR.LSS.ADTR.Textual
- vMAR.ADTR

vMAR.ADTR se obtiene del repositorio oficial [vMAR.ADTR](https://github.com/RubenMoreValencia/vMAR.ADTR). La revisión auditada en H07 es `de009e82e6e8f947df1d2f54fe590f587e407a2e`. Mantenga la revisión local ya validada. CMake admite rutas alternativas mediante las variables de los proyectos hermanos. Si ADTR está instalado como paquete CMake, H07 también admite su uso según su configuración.

## Lion C / terminal macOS

Desde `/Users/rubenmorevalencia/Desktop/vMAR_LSS_Proyecto/vMAR.LSS.Expansion`:

~~~sh
cmake -S . -B build-h08 -DCMAKE_BUILD_TYPE=Debug -DCMAKE_C_COMPILER=clang
cmake --build build-h08 --parallel
ctest --test-dir build-h08 --output-on-failure
./build-h08/lss_exp_cli ../vMAR.LSS.ES/resources/es "La evidencia confirma la mejora." "¿Qué confirma la evidencia?" --candidates
./build-h08/lss_exp_cli ../vMAR.LSS.ES/resources/es "La evidencia confirma la mejora." "¿Qué confirma la evidencia?" --terms
~~~

Si CMake no encuentra una dependencia, indique su ubicación real con `-DVMAR_LSS_ATX_SOURCE_DIR=...`, `-DVMAR_LSS_UDTMT_SOURCE_DIR=...`, `-DVMAR_LSS_PLN_SOURCE_DIR=...`, `-DVMAR_LSS_LEXICO_SOURCE_DIR=...`, `-DVMAR_LSS_ES_SOURCE_DIR=...`, `-DVMAR_LSS_SOURCE_DIR=...` o `-DVMAR_ADTR_SOURCE_DIR=...`, según corresponda.

## RStudio

Después de compilar:

~~~r
setwd("/Users/rubenmorevalencia/Desktop/vMAR_LSS_Proyecto/vMAR.LSS.Expansion")
source("scripts/validar_H08.R", encoding = "UTF-8")
~~~

El oráculo ejecuta funciones originales R sobre siete casos directos y compara candidatos, validación y pertinencia. Usa plegado explícito de caracteres españoles para evitar diferencias de configuración regional. La paridad de las heurísticas contextuales avanzadas y la integración con paquetes R completos requieren pruebas adicionales.

## Alcance

La API permite pasar análisis PLN y una unidad ADTR textual H07. En esta versión el análisis de expansión trabaja sobre el texto y los recursos españoles H03. El contexto ADTR aporta un contador observable y PLN se reserva para integración posterior. La extracción de relaciones sigue reglas explícitas, no se infiere causalidad. Los apoyos contextuales específicos del R original permanecen marcados como propuestas.

Consulte `docs/CONTRATOS.md` y `docs/CORRESPONDENCIA_R_C.md`. El ZIP contiene solo este proyecto. No modifica otros repositorios ni publica en GitHub. La aceptación final depende de la validación local de Rubén.
