# Análisis de Gastos en Salud ENIGH 2008-2022

Proyecto de maestría para el análisis de datos de la Encuesta Nacional de Ingresos y Gastos de los Hogares (ENIGH) de México, enfocado en gastos de salud, medicamentos y cobertura médica.

## Descripción

Este proyecto analiza datos de ENIGH del INEGI para los años 2008-2022, calculando:
- Gastos en salud por adulto equivalente
- Gastos en medicamentos
- Gastos en alimentos
- Ingresos por hogar
- Cobertura de seguro médico (IMSS, ISSSTE, Seguro Popular, INSABI, etc.)

## Estructura del Proyecto

```
R-master-project/
├── compilado_multianual.R         # Procesa datos raw de ENIGH
├── Calcular_estadisticas.R        # Calcula estadísticas descriptivas
├── data/                          # Datos (no versionados)
│   └── enigh_YYYY/               # Carpetas por año
└── output/                        # Resultados (no versionados)
```

## Requisitos

### Paquetes de R

```r
install.packages(c("tidyverse", "readxl"))
```

### Datos necesarios

1. **Datos ENIGH**: Descargar de [INEGI](https://www.inegi.org.mx/programas/enigh/nc/2022/)
   - Años: 2008, 2010, 2012, 2014, 2016, 2018, 2020, 2022
   - Archivos requeridos por año:
     - `concentrado.csv`
     - `poblacion.csv`
     - `gastos.csv`
     - `hogares.csv`

2. **Catálogo de alimentos**: `alimento_Enigh.xlsx`

### Estructura de carpetas de datos

```
enigh_2008/
├── concentrado.csv
├── poblacion.csv
├── gastos.csv
└── hogares.csv
enigh_2010/
...
```

## Uso

### 1. Compilar datos multianual

```r
source("compilado_multianual.R")
```

**Genera:** `compilado_total_2008_2022.csv`

### 2. Calcular estadísticas

```r
source("Calcular_estadisticas.R")
```

**Genera:**
- `estadisticas_por_anio.csv` - Estadísticas descriptivas por año
- `cobertura_medica_por_anio.csv` - Conteo de hogares por tipo de seguro
- `cobertura_medica_proporciones.csv` - Proporciones de cobertura
- `resumen_seguro_por_anio.csv` - Estadísticas por seguro y año
- `resumen_seguro_total.csv` - Estadísticas agregadas por tipo de seguro
- `evolucion_temporal_gasto.csv` - Series de tiempo

## Metodología

### Adultos Equivalentes

Se utiliza la escala OCDE modificada:
- Primer adulto: 1.0
- Adultos adicionales (>13 años): 0.7
- Menores (≤13 años): 0.5

### Variables calculadas

- **Gasto en salud**: Excluye seguros (claves J041-J043)
- **Gasto en medicamentos**: Claves J001, J002, J003, J018, J020, J024
- **Gasto en alimentos**: Claves A001-A238

## Autor

Proyecto de maestría - INEGI México

## Licencia

Uso académico
