# Análisis estadístico de los precios de viviendas en Portugal

Proyecto académico de Estadística II (ESPOL), orientado a estudiar la asociación entre el precio anunciado de las viviendas y sus características estructurales, geográficas y de equipamiento mediante técnicas de estadística aplicada en R.

**R · ggplot2 · tidyverse · Estadística inferencial · Regresión lineal múltiple**

[Consultar el informe académico original (PDF)](informe.pdf)

## Objetivo

Identificar patrones en los precios de oferta de viviendas y evaluar su relación con la ubicación, superficie habitable, número de dormitorios y baños, año de construcción, eficiencia energética y equipamiento.

## Datos

- 26.056 anuncios inmobiliarios del conjunto de datos limpio empleado en el proyecto.
- 15 columnas en el CSV disponible, incluido el precio anunciado en euros.
- 26 categorías geográficas de la variable `District`, incluidas islas.
- Fuente original: [Real Estate Listings in Portugal — Kaggle](https://www.kaggle.com/datasets/luvathoms/portugal-real-estate-2024).

El archivo `portugal_listings_clean.csv` corresponde a una versión procesada de los datos. No se incluye en el repositorio mientras no se confirme el permiso de redistribución. Para reproducir los resultados es necesario disponer de esa versión limpia y colocarla en la raíz del proyecto. El enlace de Kaggle corresponde a los datos de origen, no necesariamente al CSV procesado. El proceso completo de limpieza no se incluye entre los scripts de este repositorio.

## Metodología

1. Análisis exploratorio: estadísticos descriptivos, distribución de precios, correlaciones de Pearson y visualización de variables numéricas y categóricas.
2. Transformación logarítmica del precio para reducir la asimetría de su distribución.
3. Contrastes de hipótesis para comparar características binarias.
4. Regresión lineal múltiple por mínimos cuadrados ordinarios con `log(Price)` como respuesta.
5. ANOVA por distrito y comparaciones múltiples de Tukey, documentadas en el informe.
6. Diagnóstico de residuos, heterocedasticidad y multicolinealidad, documentado en el informe.

## Resultados principales

| Indicador | Resultado |
| --- | ---: |
| Precio medio anunciado | €452.152,81 |
| Precio mediano anunciado | €285.000 |
| R² del modelo (escala logarítmica) | 0,739 |
| R² ajustado | 0,7385 |

El modelo ajustado explica aproximadamente el 73,9 % de la variabilidad observada del logaritmo del precio en la muestra. El análisis descriptivo identifica diferencias entre categorías geográficas y asociaciones positivas del precio con características como el número de baños, garaje y ascensor. Estos resultados son asociaciones observacionales, no estimaciones de efectos causales.

### Visualizaciones del informe

**Distribución del precio en escala logarítmica**

![Histograma del precio en escala log10](figures/distribucion-precio-log.png)

**Distribución del precio por distrito (ocho categorías con mayor número de anuncios)**

![Boxplots de precio por distrito](figures/precio-por-distrito.png)

## Limitaciones y alcance

- El estudio utiliza precios de oferta, no precios de transacciones. No permite inferir causalidad ni rentabilidad de remodelaciones.
- El diagnóstico reportó heterocedasticidad y desviaciones de la normalidad de los residuos. La transformación logarítmica no garantiza el cumplimiento de los supuestos. Los contrastes clásicos deben interpretarse con cautela; sería conveniente incorporar errores estándar robustos.
- El R² corresponde al ajuste dentro de la muestra y en escala logarítmica; no se realizó una evaluación predictiva fuera de muestra en los scripts disponibles.
- El CSV conserva 6.652 valores faltantes en `NumberOfWC`; esta variable no forma parte de la regresión. Algunas categorías geográficas tienen muy pocos registros y existen filas idénticas en las variables disponibles, sin que pueda confirmarse si corresponden a anuncios duplicados.
- El informe académico se conserva en su versión original. La figura 3 muestra correlaciones del precio en escala original, mientras que el texto comenta también correlaciones con el logaritmo del precio. Los dos scripts disponibles reproducen partes del análisis, no todas las pruebas inferenciales y diagnósticos del informe.

## Estructura del repositorio

```text
.
├── README.md
├── informe.pdf
├── script_EDA.R
├── RegresionLinealEstadistica.R
└── figures/
    ├── distribucion-precio-log.png
    └── precio-por-distrito.png
```

## Ejecución local

Requisitos: R (preferentemente con RStudio) y acceso al CSV limpio original. Abrir el proyecto desde su carpeta raíz y comprobar que `getwd()` apunta a dicha carpeta.

Instalar las dependencias una sola vez:

```r
install.packages(c("tidyverse", "e1071", "corrplot", "patchwork", "scales", "knitr", "car"))
```

Ejecutar los scripts:

```r
source("script_EDA.R", encoding = "UTF-8")
source("RegresionLinealEstadistica.R", encoding = "UTF-8")
```

El script exploratorio imprime tablas y guarda gráficos en la carpeta raíz; el script de regresión ajusta el modelo, genera gráficos y calcula coeficientes y contrastes de modelos. Se realizaron ajustes menores de presentación, nombres y carga de dependencias para publicar los scripts, sin cambiar la especificación estadística original. La ejecución completa en R no fue verificada en la preparación del repositorio.

## Contexto académico

Trabajo realizado durante el aprendizaje de estadística inferencial y modelización lineal. Su finalidad es documentar la aplicación de técnicas estadísticas a datos inmobiliarios reales y comunicar los resultados y las limitaciones del análisis.
