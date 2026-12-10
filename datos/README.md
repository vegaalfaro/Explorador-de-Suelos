# Datos

## `base_suelos_LAA_2016_2026.csv`

Análisis químicos de suelo ingresados al Laboratorio de Análisis Agronómicos (LAA) del Instituto Tecnológico de Costa Rica entre enero de 2016 y noviembre de 2026. 6 022 muestras, una por fila. Es la base antes de la depuración de atípicos: el script de análisis aplica la depuración (5 783 registros depurados).

No contiene nombres de clientes, fincas ni coordenadas. El lugar de procedencia se registra a nivel de provincia, cantón y distrito oficiales, más el texto tal como se anotó en el laboratorio (`lugar_anotado`).

La descripción y las unidades de cada columna están en `diccionario_variables.csv`. En resumen: acidez y bases en cmol(+)/L (KCl; K por Olsen modificado), P y micronutrientes en mg/L (Olsen modificado), saturación de acidez en %.

Las celdas vacías son datos faltantes. "NR" y "N/A" en las columnas de texto significan "no registrado".

## `limpieza/revision_limpieza.xlsx`

Registro de la limpieza que produjo la base a partir de la base cruda del laboratorio (6 603 filas, no pública). Hojas:

- `resumen`: cuántas filas se quitaron en cada paso, hasta las 6 022 de la base.
- `valores`: valores corregidos o descartados, con el motivo.
- `excluidas`: filas excluidas y el motivo.
- `lugares`: cómo se asignó cada lugar anotado a su distrito oficial.
- `diccionario`: lugares que no se pudieron asignar a un distrito.

## `cantones_cr.geojson`

Límites cantonales oficiales de Costa Rica, del Instituto Geográfico Nacional, descargados del servicio WFS del Sistema Nacional de Información Territorial (SNIT). Se usan solo para los mapas (sección 8 del script). Sin este archivo, el script corre igual pero omite los mapas.
