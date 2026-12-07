# Herramienta de riesgo (FIN443, Examen E3 – Parte B)

Autor: Santiago López · UAI, Magíster en Finanzas 2026.

Una sola línea de comando que toma datos crudos de dos bolsas (Santiago y Nueva York), la cartera de un RUT y los parámetros del curso, y entrega en un archivo las cifras que juntan los desafíos 4, 5 y 6.

## Qué preguntas responde

1. **Riesgo de mercado (D4):** ¿cuánto puede perder la cartera en un día (VaR y ES histórico y normal), y qué modelo de VaR pasa el backtest (Kupiec, Christoffersen)?
2. **Cobertura y tasas (D5):** ¿cuánto cuesta una put sobre la cuota de la cartera (Black–Scholes, binomial, Monte Carlo), cuál es el collar de costo cero y cuánto pierde la cartera de bonos si las tasas suben 100 pb (curva Nelson–Siegel–Svensson, duración, convexidad)?
3. **Habilidad o suerte (D6):** ¿el exceso de retorno y el alfa son distintos de cero con errores estándar de Newey–West? ¿Qué modelo de volatilidad (histórica, RiskMetrics, GARCH estimado) pronostica mejor fuera de muestra?

## Qué necesita

- R (≥ 4.0). No requiere más instalación que el paquete `data.table`, que el script instala solo si falta.
  Para instalarlo a mano: `install.packages("data.table")`.
- Para la verificación opcional: Python 3 con `numpy`, `pandas` y `scipy`.

## Dónde poner los datos

Descomprima `base_E3.zip` en una carpeta, por ejemplo `datos/`, al lado de `herramienta_E3.R`. La carpeta debe tener, con estos nombres, los 13 archivos:
`maestro_emisores.csv`, `precios_SCL.csv`, `precios_NYC.csv`, `tipo_cambio.csv`, `eventos_corporativos.csv`, `salidas_de_bolsa.csv`, `parametros_riesgo.csv`, `tasas_mercado.csv`, `bonos_fondo.csv`, `parametros_D5.csv`, `tbill_3m.csv`, `parametros_D6.csv`, `carteras_E3.csv`.
**Los datos no están en este repositorio.** La herramienta solo lee la carpeta de datos; no la modifica.

## Comando exacto

```
Rscript herramienta_E3.R datos 22603061-1 salida
```

Forma general: `Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>`. El RUT se busca en `carteras_E3.csv` (acepta puntos y K mayúscula o minúscula). Con la base del examen tarda unos 6 segundos.

## Qué archivos produce (en `<carpeta_salida>`)

| Archivo | Contenido |
|---|---|
| `resultados_E3.csv` | `metrica,valor`: las 30 métricas del examen, en fracción (no %), con punto decimal |
| `riesgo.csv` | salida completa del D4 (VaR, ES, backtest, pruebas, mercado) |
| `resultados_D5.csv`, `calidad_tasas.csv` | salida completa del D5 (35 métricas) y calidad de las tasas |
| `resultados_D6.csv`, `calidad_D6.csv` | salida completa del D6 (25 métricas) y calidad de la tasa de 3 meses |
| `panel_diario.csv` | retorno diario de la cartera, parte por dividendos y mercado equiponderado |

## Cómo la verifiqué

- La herramienta reúne mis tres scripts de los desafíos 4, 5 y 6; corridos aparte sobre los mismos datos dan **las mismas cifras** (diferencia relativa máxima 8·10⁻¹⁵ en las 106 métricas comparables).
- `verificacion/verificar_D5.py` recalcula de forma independiente (Python) la curva NSS, la tasa r, el valor y la duración de los bonos, el shock de 100 pb y la put de Black–Scholes: coinciden con `resultados_D5.csv`.
- Propiedades: paridad put–call con dividendos (error ~10⁻¹⁵), binomial y Monte Carlo cerca de Black–Scholes, Newey–West con el paquete `sandwich` (con `prewhite = FALSE`, `adjust = FALSE`) sobre datos de prueba, y la grilla GARCH, el QLIKE y la volatilidad de mañana contrastados con una implementación independiente en Python (sobre datos de prueba).
- Probada con varios RUT: da cifras distintas por cartera. Con un RUT inexistente o sin argumentos termina con un mensaje de error claro.

## Limitaciones

- Las reglas se basan en el formato de los datos del curso. Las tasas en porcentaje se distinguen de las en fracción con un umbral (0,25): con tasas muy bajas esa regla podría fallar. En `tbill_3m.csv` supone mes/día/año si es ambiguo, y si un día no tiene cotización anterior usa la primera disponible.
- La grilla del GARCH (α entre 0,01 y 0,30) puede dejar el óptimo en el borde; no se estima fuera de ella.
- Un solo factor (mercado) para el alfa; Black–Scholes con volatilidad constante.
- No contrasté el subyacente (retorno de la cuota y dividendos) con una referencia externa; solo con mis scripts anteriores.

## Qué hice con IA

Usé Claude (Anthropic) para: armar y probar los scripts del D5 y del D6, integrar D4+D5+D6 en `herramienta_E3.R`, escribir el script de verificación en Python y borradores del memo y de este LEEME. Los prompts y lo que verifiqué de cada respuesta están en `prompts_E3.md`.
