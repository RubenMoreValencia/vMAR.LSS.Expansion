> **Continuidad H21** · Consulta [el expediente de cierre](docs/CIERRE_H21.md). H20 aprobado por el investigador. H21 pendiente de aceptación local.

# vMAR.LSS.Expansion

[Español](README.md) · [English](README.en.md)

## Función

Evalúa candidatos para revisión semántica.

## Flujo

```mermaid
flowchart TD
  n0["Texto"]
  n1["candidatos"]
  n2["selección"]
  n0 --> n1 --> n2
```

## Dependencias

- [vMAR.LSS.ADTR.Textual](https://github.com/RubenMoreValencia/vMAR.LSS.ADTR.Textual)

Ubica los repositorios LSS como carpetas hermanas con los nombres indicados. Se requieren las dependencias transitivas. Las revisiones externas se fijan en los contratos y archivos lock existentes. Registra los commits LSS después de publicar.

## Python

Requiere Python 3.10+, CMake 3.21+ y un compilador C23. La interfaz ejecuta el motor C sin paquetes Python adicionales. Ejecuta desde la raíz del proyecto.

```bash
python3 python/vmar_lss_expansion.py build --adtr /absolute/path/to/vMAR.ADTR
python3 python/vmar_lss_expansion.py run -- "../vMAR.LSS.ES/resources/es" 'La evidencia confirma la mejora.' '¿Qué evidencia hay?'
```

```python
from vmar_lss_expansion import analyze
result = analyze('../vMAR.LSS.ES/resources/es', 'La evidencia confirma la mejora.', '¿Qué evidencia hay?')
```

Desde la raíz, ejecuta los ejemplos con PYTHONPATH=python para habilitar las importaciones.

## Validación y publicación

Consulta RELEASE_ID.json para el estado histórico y docs/VALIDACION_PUBLICACION.md para las comprobaciones actuales. Conserva los contratos y referencias R. Publica el contenido de esta carpeta como raíz del repositorio. Los commits y la publicación corresponden al propietario.


## LSS-H17 · Candidato de pertinencia relacional

El contrato `include/vmar_lss_expansion/relevancia.h` permite convertir candidatos H08 con evidencia y contexto explícitos. Compara una regla ponderada, prototipos de clase y un perceptrón multicapa de vMAR. Los modelos se entrenan con etiquetas proporcionadas y conservan su estado en memoria. La decisión puede abstenerse por falta de evidencia, alcance insuficiente, conflicto o puntuación intermedia.

Para compilar H17 activa `-DLSS_H17_MODELS=ON` y proporciona `-DVMAR_PREFIX=/ruta/al/prefijo` con vMAR, vMAR.Prototypes y vMAR.MLP instalados. Las revisiones usadas en la validación están en el archivo lock del paquete de validación. La compilación H08 sigue disponible con la opción desactivada.

`lss_h17_eval datos.tsv semilla` entrena solo con filas train y emite puntuaciones de validation y test. El formato y los límites se documentan en `docs/ALCANCE_H17.md`. El corpus incluido es sintético. La aceptación científica con documentos reales requiere anotaciones independientes.


## H18 · Aprendizaje activo y curación

La API `curacion.h` selecciona candidatos de adquisición bajo un presupuesto estimado. Registra reservas, decisiones humanas, costes reales y revisiones. Solo las etiquetas aceptadas se exportan para un nuevo entrenamiento H17. La cola y su historial viven en memoria durante la ejecución. Consulta `docs/ALCANCE_H18.md` y el consumidor vMAR.LSS.Validacion.
