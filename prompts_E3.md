# Prompts principales y qué verifiqué (IA usada: Claude, Anthropic)

Esta es mi declaración de uso de IA. Para cada prompt resumo qué pedí, qué entregó la IA y qué verifiqué yo.

## 1. Desafío 5 (cobertura y tasas)
**Prompt:** subí el enunciado, `probar_mi_entrega5.R`, los parámetros y los archivos de tasas y bonos, y pedí el desafío 5 en R.
**Respuesta de la IA:** script con curva NSS, opciones, bonos y calidad de tasas; pidió mi lector del D4 para el subyacente.
**Qué verifiqué:** corrí `probar_mi_entrega5.R` (todo OK, 15 segundos); la IA recalculó curva y bonos con una copia independiente en Python (RMSE 0,93 pb, duración 6,37 coinciden); revisé a mano que la paridad put–call diera ~10⁻¹⁵ y que binomial y Monte Carlo quedaran cerca de Black–Scholes.

## 2. Desafío 6 (habilidad o suerte y volatilidad)
**Prompt:** subí el enunciado del D6 y luego `tbill_3m.csv` y `parametros_D6.csv`; pedí el script en R.
**Respuesta de la IA:** script con Newey–West, GARCH por grilla y validación fuera de muestra, probado con datos sintéticos.
**Qué verifiqué y error que encontré:** la primera versión leía las fechas de la tasa de 3 meses como día/mes/año; el archivo real viene en mes/día/año, y así se habrían perdido 2.237 de 3.694 filas sin aviso. Se corrigió con un lector que detecta el formato. Después comprobé el promedio de la tasa y los días sin cotización con un cálculo en Python, y `probar_mi_entrega6.R` salió todo OK.

## 3. Examen E3, Parte B (herramienta)
**Prompt:** subí el enunciado, `metricas_E3.csv` y `base_E3.zip` y pedí unir D4, D5 y D6 en una herramienta de un comando, con LEEME, memo y guion de video.
**Respuesta de la IA:** `herramienta_E3.R`, `verificacion/verificar_D5.py`, `LEEME.md`, memo y este archivo.
**Qué verifiqué:**
- Que la herramienta da las mismas cifras que mis scripts originales de D4, D5 y D6 corridos sobre la base del examen (diferencia relativa máxima 8·10⁻¹⁵).
- Que corre con otros RUT (cifras distintas por cartera), con RUT con puntos o K minúscula, y que falla con mensaje claro con un RUT inexistente.
- Que no modifica la carpeta de datos (checksums antes y después) y que tarda unos 6 segundos.
- Con `verificar_D5.py`, la curva, la tasa r, los bonos y la put contra un cálculo independiente en Python.
- Que las cifras del memo coinciden con `resultados_E3.csv` y `riesgo.csv`. Las estadísticas de las ventanas de seis meses las calculó la IA a partir de `panel_diario.csv`; las leí y entiendo cómo se calculan.
**Qué revisé de las recomendaciones:** las decisiones del memo (modelo de VaR, no cubrir, alfa) las revisé contra las cifras; la limitación sobre el umbral de tasas es una limitación real del código.
