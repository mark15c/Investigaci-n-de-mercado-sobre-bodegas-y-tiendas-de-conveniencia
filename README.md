# Investigación de mercado: preferencias del consumidor entre bodegas y tiendas de conveniencia

Proyecto académico de investigación de mercado orientado a analizar los factores que determinan la elección del consumidor entre bodegas de barrio y tiendas de conveniencia en Lima Metropolitana.

El análisis considera hábitos de compra, atributos valorados, medios de pago, promociones, seguridad, cercanía y experiencia de compra. El objetivo es transformar datos de encuestas en hallazgos útiles para la toma de decisiones y la generación de lineamientos estratégicos.

## Objetivo

Comprender los factores que influyen en la elección del consumidor entre bodegas y tiendas de conveniencia, identificando oportunidades para fortalecer la propuesta de valor del canal tradicional.

## Metodología

Se trabajó con una base de encuestas en Excel y se desarrolló el análisis en R. El proyecto incluye limpieza de datos, control de calidad de respuestas, clasificación estimada por NSE, análisis descriptivo y cruces bivariados.

## Análisis realizados

- Limpieza y depuración de respuestas.
- Análisis de penetración de canales de compra.
- Ranking de atributos valorados por consumidores.
- Cálculo de Top-Two Box (T2B).
- Filtro de calidad mediante pregunta de control.
- Clasificación estimada por NSE B, C y D.
- Cruce entre canal de compra y atributos de importancia.
- Visualización de resultados con gráficos de barras y heatmaps.

## Herramientas utilizadas

- R
- tidyverse
- readxl
- stringr
- ggplot2
- Excel

## Estructura del repositorio

```text
market-research-consumer-preferences/
├── data/
│   └── IM_TF_simulados.xlsx
├── docs/
│   ├── informe_final.pdf
│   └── presentacion_investigacion_mercados.pptx
├── outputs/
│   └── graficos/
├── scripts/
│   ├── 01_analisis_sin_filtro.R
│   ├── 02_analisis_filtrado_control.R
│   └── 03_analisis_filtrado_nse_control.R
├── .gitignore
├── LICENSE
└── README.md
```

## Cómo ejecutar

1. Descargar o clonar el repositorio.
2. Abrir el proyecto en RStudio.
3. Instalar las librerías necesarias si aún no están instaladas.
4. Ejecutar los scripts en el siguiente orden:

```r
source("scripts/01_analisis_sin_filtro.R")
source("scripts/02_analisis_filtrado_control.R")
source("scripts/03_analisis_filtrado_nse_control.R")
```

## Resultados esperados

El análisis permite identificar qué canales de compra tienen mayor penetración, qué atributos son más valorados por los consumidores y cómo cambian las motivaciones según el canal utilizado. Los resultados apoyan la generación de insights comerciales sobre precio, promociones, disponibilidad, seguridad, medios de pago y experiencia de compra.

## Nota

Este repositorio corresponde a un proyecto académico de investigación de mercado. La base utilizada se incluye con fines de reproducibilidad del análisis.
