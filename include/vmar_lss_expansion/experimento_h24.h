#ifndef LSS_EXPERIMENTO_H24_H
#define LSS_EXPERIMENTO_H24_H

#include <stddef.h>

#ifdef __cplusplus
extern "C" {
#endif

#define LSS_H24_SCHEMA "lss.intent.features.v1"
#define LSS_H24_DIM 10
#define LSS_H24_CLASSES 8

/* Clases:
   0 definicion
   1 explicacion
   2 comparacion
   3 causa
   4 evidencia
   5 procedimiento
   6 evaluacion
   7 desconocida

   Caracteristicas:
   categoria, rasgos, frecuencia, contexto,
   relacion, distancia, polaridad, modalidad,
   evidencia, consulta.

   Escala [0,1].
   Las variables categoricas requieren codificacion versionada.
   Ausentes = 0 con bit correspondiente desactivado.
*/

typedef enum {
 LSS_H24_TRAIN,
 LSS_H24_VALID,
 LSS_H24_TEST
} lss_h24_split;

typedef enum {
 LSS_H24_HUMAN,
 LSS_H24_WEAK
} lss_h24_origin;

typedef struct {
 const char *id,*document,*group;
 lss_h24_split split;
 lss_h24_origin origin;
 unsigned label,present;
 double f[LSS_H24_DIM];
} lss_h24_row;

typedef enum {
 LSS_H24_OK,
 LSS_H24_ARGUMENT,
 LSS_H24_DATA,
 LSS_H24_LEAKAGE
} lss_h24_status;

/* Particiones asignadas antes del experimento.
   Etiquetas debiles permitidas solo en entrenamiento. */

lss_h24_status lss_h24_validate(
 const lss_h24_row *,size_t);

typedef struct {
 size_t confusion[LSS_H24_CLASSES][LSS_H24_CLASSES];
 size_t support[LSS_H24_CLASSES];
 size_t total,accepted,unknown;

 double precision[LSS_H24_CLASSES];
 double recall[LSS_H24_CLASSES];
 double f1[LSS_H24_CLASSES];

 double macro_f1,coverage,unknown_recall;
} lss_h24_metrics;

/* Filas = clase real.
   Columnas = clase predicha.
   F1 macro sobre las siete clases conocidas.
   Denominador cero produce metrica cero.
*/

lss_h24_status lss_h24_evaluate(
 const unsigned *truth,
 const unsigned *pred,
 size_t n,
 lss_h24_metrics *out);

#ifdef __cplusplus
}
#endif

#endif
