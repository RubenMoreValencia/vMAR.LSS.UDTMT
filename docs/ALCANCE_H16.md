# LSS-H16 — Memoria semántica entre documentos

La memoria conserva revisiones de documentos y observaciones con claves canónicas de sujeto, predicado y objeto. Cada observación registra regla, intervalo de evidencia, intervalo del predicado, polaridad, modalidad y decisión. El texto original se copia al almacén. Los offsets se expresan en bytes UTF-8 semiabiertos.

## Revisiones y actividad

Cada documento tiene un identificador ASCII imprimible y una revisión entera positiva. Una revisión nueva debe superar a la revisión activa. Las revisiones anteriores permanecen consultables. Una revisión sin observaciones retira las afirmaciones activas del documento. Un fallo de validación no modifica el estado lógico.

## Desacuerdo textual

Se comparan observaciones activas de documentos distintos con claves exactamente iguales. Se señala polaridad opuesta cuando ambas observaciones son afirmaciones textuales sin modalidad marcada. Las observaciones cualificadas o con abstención se conservan y quedan fuera de esta comparación. La señal describe desacuerdo entre textos y requiere revisión.

Las claves canónicas las aporta el llamador. Deben incluir el contexto temporal, de población o de condición cuando sea relevante. La igualdad de cadenas no establece equivalencia semántica general.

## Integración H15

lss_memory_commit_h15 acepta una interpretación H15 con identificador de documento coincidente y evidencia dentro del texto. Conserva la regla y los intervalos. El llamador garantiza que la interpretación corresponde al texto original. La extracción de claves canónicas sigue bajo su control.

## Límites

El almacén vive en memoria del proceso. No ofrece persistencia en disco, sincronización entre procesos ni resolución automática de identidad. Admite hasta 1024 revisiones, 4096 observaciones, 1 MiB por texto y 16 MiB de texto acumulado. Las vistas prestan cadenas hasta liberar el almacén. Las comparaciones de desacuerdo son exhaustivas dentro de estos límites.

La validación científica requiere documentos independientes anotados, evaluación de equivalencia de entidades y análisis de desacuerdos por contexto. El oráculo R verifica contratos de memoria y resultados de ejemplos, con claves suministradas.
