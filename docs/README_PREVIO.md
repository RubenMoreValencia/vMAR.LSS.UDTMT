# vMAR.LSS.UDTMT · LSS-H06

Unidad textual dinámica transformacional trazable. Versión candidata 0.1.0-h06 en C23, construida sobre vMAR.LSS.PLN H05 aprobado con su validador R1.

## Dependencias locales

Los directorios hermanos son vMAR.LSS (H02), vMAR.LSS.ES (H03), vMAR.LSS.Lexico (H04), vMAR.LSS.PLN (H05) y vMAR.LSS.UDTMT (H06). CMake reutiliza las fuentes locales mediante add_subdirectory. No descarga ni publica repositorios. Para rutas distintas configure VMAR_LSS_PLN_SOURCE_DIR y VMAR_LSS_ES_SOURCE_DIR, y las variables de los proyectos dependientes.

## Lion C / terminal de CLion

Desde vMAR.LSS.UDTMT

~~~sh
cmake -S . -B build-h06 -DCMAKE_BUILD_TYPE=Debug
cmake --build build-h06 --parallel
ctest --test-dir build-h06 --output-on-failure
./build-h06/lss_udtmt_cli ../vMAR.LSS.ES/resources/es "La evidencia confirma la mejora del proceso." "¿Qué cambia en el texto?"
./build-h06/lss_udtmt_cli ../vMAR.LSS.ES/resources/es "La evidencia confirma la mejora del proceso." "¿Qué cambia en el texto?" --relations
~~~

CMake requiere 3.21 o superior y un compilador compatible con C23. Python 3 habilita la prueba adicional de casos deterministas.

## RStudio

~~~r
setwd("/Users/rubenmorevalencia/Desktop/vMAR_LSS_Proyecto/vMAR.LSS.UDTMT")
source("scripts/validar_H06.R", encoding = "UTF-8")
~~~

El script usa funciones originales R de UDTMT y PLN con la normalización española explícita aprobada en H05-R1. Compara componentes, activaciones, lectura y respuesta en seis casos. Los conteos de relaciones se muestran para revisión y requieren contrastar el extractor completo. La validación en macOS y RStudio permanece pendiente.

## API y memoria

Incluya vmar_lss_udtmt/udtmt.h. Cree primero un análisis PLN y llame lss_udtmt_create con el mismo texto original. La unidad toma prestado el análisis PLN. Libere primero la unidad con lss_udtmt_free, después el análisis y los motores anteriores. Los índices de tokens son desde cero y los intervalos son bytes UTF-8 con extremo final excluido. Una relación sintética usa LSS_UDTMT_NONE como destino. Las marcas de tokens permiten reconstruir stocks, flujos, memoria de evidencia y componentes de trayectoria.

## Alcance científico

Los stocks y flujos siguen las condiciones de R y las activaciones usan 1.0, 0.6 o 0.3 como base, más 0.2 por el factor de flujo limitado a uno. La memoria es una representación de la unidad en ejecución. No se implementa aprendizaje neuronal ni persistencia automática.

El extractor relacional utiliza reglas locales de flujo, tipo y modificación. La segmentación evita cruzar signos de cierre de oración. Las reglas originales de coordinación, comparaciones, rescate contextual y modificación avanzada tienen cobertura parcial en esta versión. Los resultados relacionales son candidatos sujetos a revisión y la paridad completa sigue pendiente. Véase docs/CONTRATOS.md.

La revisión y publicación en GitHub Desktop corresponden al propietario.
