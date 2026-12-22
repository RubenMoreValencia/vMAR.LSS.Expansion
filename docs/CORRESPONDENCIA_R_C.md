# Correspondencia funcional

| Referencia R | Adaptación C | Alcance |
|---|---|---|
| detectar_terminos_no_reconocidos_ds | lss_exp_term_at | Frecuencia, reconocimiento y categoría |
| proponer_lexico_candidato_ds | términos con recognized=0 | Propuestas para revisión |
| proponer_relaciones_candidatas_ds | lss_exp_candidate_at | Operadores y evidencia por oración |
| depurar_relaciones_candidatas_semanticas_ds | origin_clean, dest_clean | Reglas explícitas y deduplicación |
| identificar_terminos_debilmente_conectados_ds | campo weak | Lista específica del R |
| proponer_reglas_semanticas_candidatas_ds | lss_exp_rule_at | Operador, tipo y número de evidencias |
| validar_candidatos_semanticos_ds | validation, relevance | Presencia y pertinencia local |
| acoplar_candidatos_a_analisis_semantico_ds | selected, weight, coupling | Selección exploratoria adaptada |
| preparar_integracion_semantica_ds | vistas de resultado y revisión | Curación en memoria |

Los archivos R en reference conservan la referencia suministrada. El oráculo ejecuta las funciones originales de extracción, depuración y validación con una adaptación explícita de normalización española. No certifica equivalencia integral de la respuesta formal, generación de paquetes R o ejecución de scripts de integración. La escritura y aplicación automática sobre otros proyectos quedan fuera de H08. La selección contextual incluye patrones específicos adaptados y requiere evaluación adicional frente al acoplamiento original completo.
