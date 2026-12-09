# Archivos propuestos para el repositorio — versión 5 (8-dic-2026)

Copia de revisión. Nada de esto se ha subido a GitHub. Van en `Scripts/` con la misma estructura.

| Archivo | Para qué |
|---|---|
| `Cindy/v5/Etapa5_12_generalizacion_escalas.R` | Generalización (entrenamiento frente a prueba), escalas temporal y espacial, aporte de la historia. |
| `Cindy/v5/Etapa5_13_respuesta_jurados.R` | Sesgo de georreferenciación, censura, arrastre frente a eventos nuevos, modelos de conteo. |
| `Cindy/v5/Etapa5_13b_dos_partes_bn.R` | Intervalos del AUC y dos partes con la binomial negativa. |
| `Cindy/v5/Etapa5_14_robustez_operativa.R` | Arrastre por familia de elemento, top-k con la binomial negativa, intervalos de la captura territorial. |
| `Cindy/v5/Etapa5_14b_separado_familia.R` | Pronóstico separado con el arrastre por familia. |
| `muestra_sintetica/generar_eventos_sinteticos.R` y sus tres CSV | Tablas sintéticas de eventos, ubicación y usuarios para ejecutar Etapa5_13 y 5_14 sin datos de CENS. |

Ejecución con la muestra sintética (comprobada):
`SINTETICA=1 UBICACION_DATA=muestra_sintetica MAPA_ELEMENTOS=muestra_sintetica/ELEMENTO_FALLA_CUADRANTE_800.csv Rscript Cindy/v5/Etapa5_13_respuesta_jurados.R muestra_sintetica/data_final_modelo_cuadrantes_reales_sismos_corr.rds salida`
y después 5_13b, 5_14 (mismos argumentos) y 5_14b (`salida salida`). Las especificaciones principales usan el panel
`data_final_modelo_cuadrantes_repartido_ndvi_locf.rds` (NDVI de último valor conocido).

## Extensiones (trabajo futuro, 8-dic-2026)
- `Cindy/v5/Etapa5_15_extensiones.R <panel ndvi_locf> <salida> <dir Etapa5_13> <dir Etapa5_14>`: Durbin espacial, panel espacial dinamico,
  eventos recurrentes, Cox para la duracion residual, armonicos, ablacion, densidad de usuarios y controles automaticos
  (`PARTES`, por defecto `A,A2,B,C,D,F,H`). La parte C usa ademas `clima_cuadrante_dia.csv` en UBICACION_DATA.
- `Cindy/v5/Etapa5_15b_hurdle_conjunto.R <panel ndvi_locf> <salida> <dir Etapa5_13>`: dos partes conjunto con brms/rstan
  (requiere los paquetes `brms`, `rstan` y `BH`, ademas de los de `instalar_entorno.R`; unos 30 minutos con dos nucleos).
