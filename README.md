# 📈 Sudamérica: Desigualdad, ingreso y pobreza: evidencia de la curva de Kuznets (1980–2025)

Dashboard interactivo en **R Shiny** que analiza la relación entre el **índice de Gini**, el
**PBI per cápita** y la **pobreza** en 12 países de Sudamérica, y contrasta la hipótesis de la
**curva de Kuznets** mediante un modelo de regresión lineal múltiple.

> Trabajo final · Maestría en Economía con especialización en Data Analytics

## 🔗 Links

| Acceso | URL |
|:--------|:----|
| 🚀 Dashboard en línea | [Abrir dashboard](https://grupo4hidashboardkuznetssudamerica19802026uc.shinyapps.io/dashboard-kuznets/) |
| 📄 Informe RPubs | [Abrir informe](http://rpubs.com/gon2026_/dashboard-kuznets-sudamerica) |
| 🎥 Video de uso | [Ver video](https://drive.google.com/file/d/1xPuv06Bbbwes1s5QqgFfPjoT77z---Kl/view?usp=sharing) |
| 📊 Dataset | [Gapminder Data](https://www.gapminder.org/data/) |

---

![Panorama del dashboard](evidencias/01_panorama.png)

## Objetivo

Analizar la relación entre la desigualdad del ingreso (índice de Gini), el PBI per cápita y la pobreza en 12 países de Sudamérica entre 1980 y 2025.

## 📂 Estructura del repositorio

| Archivo | Descripción |
|---|---|
| `app.R` | Dashboard Shiny (interfaz + servidor en un solo archivo) |
| `data_final.xlsx` | Base de datos: Fecha, Pais, Gini, Gdp_per, Pobreza, Pop |
| `informe_desigualdad.Rmd` | Informe en R Markdown (publicado en RPubs) |
| `presentacion_desigualdad.Rmd` | Presentación en diapositivas (ioslides) |
| `evidencias/` | Capturas del dashboard |
| `.gitignore` | Archivos excluidos del repositorio |

## 📊 Datos

Fuente: página oficial de [Gapminder](https://www.gapminder.org/data/).

Panel balanceado de **12 países × 46 años (1980–2025) = 552 observaciones**: Argentina, Bolivia,
Brasil, Chile, Colombia, Ecuador, Guyana, Paraguay, Perú, Surinam, Uruguay y Venezuela.

| Variable | Descripción |
|---|---|
| `Fecha` | Año |
| `Pais` | País |
| `Gini` | Índice de Gini (0–100) |
| `Gdp_per` | PBI per cápita (US$) |
| `Pobreza` | Número de personas pobres |
| `Pop` | Población total |

## 🧭 Contenido del dashboard

**Filtros:** país, rango de años, tamaño de población (pequeño < 10 M, mediano 10–40 M, grande > 40 M)
e indicador principal.

| Pestaña | Contenido |
|---|---|
| **Panorama** | KPIs con tendencia, mapa coroplético de Sudamérica y evolución por país |
| **Relaciones** | Burbujas animadas Gini vs PBI, curva de Kuznets, pobreza vs PBI y matriz de correlaciones |
| **Ranking** | Ranking por país, mapa de calor país × año y cambio entre años |
| **Modelo** | Dispersión Gini vs PBI per cápita con recta de regresión, regresión múltiple e interpretación automática |
| **Variables** | Definiciones y fórmulas de Gini, PBI per cápita, tasa de pobreza y curva de Kuznets |
| **Datos** | Tabla filtrable y descarga en CSV |

## 🧮 Modelo econométrico

$$Gini_{it} = \beta_0 + \beta_1 \ln(PBIpc)_{it} + \beta_2 \ln(PBIpc)^2_{it} + \beta_3 \ln(Pobreza)_{it} + \varepsilon_{it}$$

Principales resultados (MCO agrupado, N = 552):

- β1 = 62.66 y β2 = −3.28 (ambos significativos al 1%) → relación en **U invertida**, consistente con Kuznets.
- Punto de inflexión: PBI per cápita ≈ **US$ 14,076**.
- β3 = 0.62 (significativo al 1%): más pobreza se asocia con mayor desigualdad.
- R² = 0.109; prueba F = 22.35 (p < 0.001).

![Pestaña Modelo](evidencias/04_modelo.png)

## ▶️ Cómo ejecutar el dashboard

1. Clona o descarga este repositorio.
2. Instala los paquetes (una sola vez):

```r
install.packages(c("shiny", "bslib", "plotly", "readxl", "dplyr", "tidyr", "DT"))
```

3. Coloca `app.R` y `data_final.xlsx` en la misma carpeta.
4. Abre `app.R` en RStudio y pulsa **Run App**, o ejecuta:

```r
shiny::runApp()
```

> Se requiere conexión a internet para la fuente tipográfica y el contorno del mapa.

## 📦🛠 Paquetes y Herramientas

| Paquete | Función |
|:--------|:--------|
| `shiny` | Framework de aplicación web reactiva |
| `bslib` | Diseño y tema visual del dashboard |
| `plotly` | Gráficos interactivos (zoom, hover) |
| `DT` | Tabla interactiva con búsqueda y paginación |
| `dplyr` | Manipulación y filtrado de datos |
| `tidyr` | Ordenamiento y reestructuración de datos |
| `readxl` | Importar datos desde Excel |
| `ggplot2` | Visualización estática (informe) |
| `rmarkdown` | Informe y presentación en R Markdown |

## Alcances

| Dimensiones | Alcance |
|---|---|
| Temático | Desigualdad del ingreso (Gini), crecimiento (PBI per cápita) y pobreza (número de pobres y tasa de pobreza); contraste de la curva de Kuznets |
| Geográfico | 12 países de Sudamérica: Argentina, Bolivia, Brasil, Chile, Colombia, Ecuador, Guyana, Paraguay, Perú, Surinam, Uruguay y Venezuela |
| Temporal | 1980–2025, datos anuales (46 años) |
| Unidad de análisis | País-año (552 observaciones) |
| Metodológico | Estadística descriptiva, correlaciones y regresión lineal múltiple por MCO agrupado (pooled) |
| Herramientas | R, Shiny, bslib, plotly, ggplot2, dplyr y R Markdown |
| Producto | Dashboard interactivo de 6 pestañas con filtros por país, rango de años, tamaño de población e indicador; informe publicado en RPubs; presentación; repositorio en GitHub |
| Usuarios | Estudiantes, docentes y analistas que necesiten explorar la relación crecimiento–desigualdad en la región |

## 📚 Referencias

- Gapminder. (s. f.). *Gapminder data* [Conjunto de datos]. https://www.gapminder.org/data/
- Kuznets, S. (1955). Economic Growth and Income Inequality. *The American Economic Review*, 45(1), 1–28.
- Heiss, F. (2020). *Using R for Introductory Econometrics* (2nd ed.).
- Wickham, H. (2016). *ggplot2*. Springer.

## 👥 Integrantes

- Gonzalo Gamboa Villar (líder)
- Jorge Luis Mendoza Quispe
- Aurelio Vargas Jibaja

- ## Curso y programa

- **Curso:** Herramientas Informáticas I
- **Docente:** Joel Jovani Turco Quinto
- **Programa:** Maestría en Economía con especialización en Data Analytics
- **Institución:** Escuela de Posgrado, Universidad Continental
