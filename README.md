# ¿Es solo pobreza? Ciencias en Colombia, PISA 2025

**José Carlos Pinzón Peña** · Administración de Empresas, Universidad Nacional de Colombia, Sede Manizales

Póster presentado en el **2.º Workshop Internacional de Estadística** (UNAL Sede Manizales, 5 y 6 de noviembre de 2026).

📄 [Póster en PDF](poster/poster_pisa_2025.pdf) · 🌐 [Página del proyecto](https://josepinzonp.github.io/pisa-2025-colombia/) · 📝 [Resumen de una página](resumen/resumen_pisa_2025_es.pdf) ([English](resumen/summary_pisa_2025_en.pdf))

---

## La pregunta

Colombia saca **413,7 puntos** en ciencias en PISA 2025, 70 menos que el promedio de la OCDE (483,5). La explicación habitual es la pobreza. Este proyecto pregunta:

> ¿La mente del estudiante (curiosidad, perseverancia, metas), el clima escolar y el apoyo del profesor se asocian con el puntaje en ciencias de los estudiantes colombianos **más allá de su origen socioeconómico**?

## Resultados principales

| Hallazgo | Cifra |
|---|---|
| Colombia rinde más de lo esperado para su nivel socioeconómico (88 países) | **+15 puntos** |
| Brecha por nivel socioeconómico (25 % más alto vs. 25 % más bajo) | **95 puntos** |
| Brecha colegio privado vs. público | **86 puntos** |
| Brecha por repitencia / zona / sexo | 68 / 53 / 7 puntos (todas significativas) |
| R² con el origen y controles (M0) | **31,9 %** |
| R² al sumar la mente del estudiante (M1) | **37,4 %** (+5,4 puntos) |
| R² con clima escolar (M2) y docencia (M3) | 38,0 % y 38,7 % |
| Curiosidad vs. nivel socioeconómico (puntos por 1 DE, modelo M3) | **+16,0** vs. **+19,6** |
| Perseverancia / disciplina en clase | +8,6 / +7,6 |
| Regresión logística (superar el promedio): AUC | **0,80** |
| Random forest (500 árboles × 10 bases): AUC fuera de la bolsa | **0,79** |
| Estudiantes en el 10 % menos favorecido vs. el 10 % más favorecido que superan el promedio | 11 % (332 pts) vs. 92 % (521 pts) |

**Conclusión.** No es solo pobreza. Colombia rinde 15 puntos más de lo esperado para su nivel socioeconómico, pero por dentro sus brechas (95 puntos por nivel socioeconómico, 86 entre público y privado) superan la distancia con la OCDE. Además del origen, lo que más suma es la mente del estudiante: la curiosidad pesa casi como el nivel socioeconómico. Regresión lineal, logística y random forest llegan a la misma conclusión. Son **asociaciones, no causas**, pero la curiosidad y la perseverancia se pueden trabajar en el aula.

![Ciencias y nivel socioeconómico en 88 países](figuras/fig2_ciencias_vs_escs_paises.png)
*Fig. 2. Ciencias y nivel socioeconómico en 88 países: Colombia, 15 puntos sobre lo esperado.*

![Brechas dentro de Colombia](figuras/fig3_brechas_colombia.png)
*Fig. 3. Brechas dentro de Colombia (todas significativas; BRR + Rubin).*

![Coeficientes del modelo M3](figuras/fig4_coeficientes_m3.png)
*Fig. 4. Coeficientes del modelo M3 (IC 95 %). Apoyo docente: probable causalidad inversa; metas: efecto de supresión.*

## Datos

- **PISA 2025** (OCDE), base de estudiantes y base de colegios.
- Colombia: **7.268 estudiantes en 266 colegios**, que con los pesos muestrales representan a unos **597.000 jóvenes de 15 años**.
- Variables: puntaje en ciencias (10 valores plausibles, PV1SCIE a PV10SCIE), nivel socioeconómico (ESCS), sexo (MALE), repitencia (REPEAT), tipo de colegio y zona (base de colegios), curiosidad (CURIO), perseverancia, fijación de metas (GOALSET), disciplina en clase, pertenencia, acoso y apoyo docente.

**Los microdatos no están en este repositorio** (son de la OCDE y pesan varios GB). Para descargarlos:

1. Entra a la página de datos de PISA de la OCDE: <https://www.oecd.org/en/about/programmes/pisa/pisa-data.html> y busca **PISA 2025 Database**.
2. Descarga en formato **SPSS (.sav)** el archivo de estudiantes (`CY09_MS_STU_PUF`) y el de colegios (`CY09_MS_SCH_PUF`).
3. Descomprímelos dentro de este proyecto, así:

```
pisa-2025-colombia/
├── CY09_MS_STU_PUF/CY09_MS_STU_PUF.sav
├── CY09_MS_SCH_PUF/CY09_MS_SCH_PUF.sav   (el script 02 lo busca en cualquier subcarpeta)
└── scripts/
```

## Métodos

PISA no es una muestra aleatoria simple, así que cada cálculo respeta su diseño:

1. **Pesos y réplicas BRR.** Los estudiantes de un mismo colegio se parecen, así que el error estándar clásico se queda corto. Cada estimación se repite con los **80 pesos de réplica** (BRR de Fay, k = 0,5). Para la media de ciencias, el error estándar BRR es 3,3, contra 1,1 con la fórmula clásica.

   $$EE_{BRR} = \sqrt{\frac{1}{G(1-k)^2}\sum_{g=1}^{G}(\hat\theta_g - \hat\theta)^2}, \quad G = 80,\ k = 0{,}5$$

2. **Valores plausibles y reglas de Rubin.** PISA no da un puntaje sino 10 valores plausibles por estudiante. Todo se estima 10 veces y se combina con las reglas de Rubin (1987): $T = \bar U + (1 + 1/M)\,B$.
3. **Imputación múltiple (MICE).** Quienes no responden los cuestionarios sacan 63 a 97 puntos menos, así que borrarlos sesgaría los resultados. Se imputó con `mice` bajo el supuesto MAR, emparejando cada base imputada con un valor plausible (10 bases en total).
4. **Regresión por bloques (M0 a M3)** con índices estandarizados: origen y controles, luego mente, clima escolar y docencia, para ver cuánto R² suma cada bloque.
5. **Regresión logística** (superar el promedio de la OCDE) y **random forest** (`ranger`, 500 árboles por base) como contraste no lineal; se comparan con AUC e importancia por permutación.

![Variación explicada por cada modelo](figuras/fig5_r2_por_modelo.png)

![Importancia de variables en el random forest](figuras/fig6_rf_importancia.png)

## Cómo reproducir el análisis

Requisitos: **R ≥ 4.3** y RStudio. Cada script instala los paquetes que le falten (`haven`, `dplyr`, `tidyr`, `survey`, `mice`, `ranger`, `ggplot2`, `ggrepel`).

1. Descarga o clona este repositorio y pon los datos como se indica arriba.
2. Abre RStudio y fija la carpeta del proyecto como directorio de trabajo (*Session → Set Working Directory → Choose Directory…*), o abre `pisa-2025-colombia.Rproj`.
3. Corre los scripts en este orden:

| Script | Qué hace |
|---|---|
| `scripts/01_descriptivos_pisa.R` | Carga la base, filtra Colombia, faltantes, descriptivos ponderados con BRR y valores plausibles |
| `scripts/01b_escs_normalidad.R` | Distribución del ESCS, comparación con la OCDE; guarda la base de Colombia en `.rds` |
| `scripts/01c_escs_media_desviacion.R` | Comparación entre países: ciencias vs. nivel socioeconómico (los +15 puntos) |
| `scripts/02_preparacion_imputacion.R` | Une la base de colegios, recodifica, estandariza índices e imputa con MICE |
| `scripts/03_regresion_bloques.R` | Modelos M0 a M3 con valores plausibles, BRR y Rubin; diagnóstico (Breusch-Pagan) |
| `scripts/04_logistica_random_forest.R` | Regresión logística, random forest y comparación de ambos |
| `scripts/04c_perfiles_extremos.R` | Perfiles del 10 % menos y más favorecido según el random forest |
| `scripts/05_graficos_poster.R` | Figuras finales del póster |
| `scripts/04b_practica_random_forest.R` | (Opcional) práctica guiada de random forest |

Los resultados (tablas `.csv` y gráficos `.png`) se guardan en subcarpetas `salidas_*` junto a los datos. La imputación y el random forest tardan varios minutos.

## Estructura

```
├── README.md
├── index.html            página del proyecto (GitHub Pages)
├── scripts/              código en R, fases 1 a 5
├── figuras/              figuras del póster y de los modelos
├── poster/               póster en PDF (90 × 120 cm)
├── resumen/              resumen de una página (español e inglés)
├── LICENSE
└── .gitignore            excluye los microdatos de PISA
```

## Referencias

- Breiman, L. (2001). Random forests. *Machine Learning, 45*, 5–32.
- Cohen, J. (1988). *Statistical power analysis for the behavioral sciences* (2.ª ed.). Erlbaum.
- OECD (2009). *PISA Data Analysis Manual: SPSS* (2.ª ed.). OECD Publishing.
- OECD (2026). *PISA 2025 Database* [base de datos]. OECD Publishing.
- Rubin, D. B. (1987). *Multiple imputation for nonresponse in surveys*. Wiley.
- van Buuren, S. y Groothuis-Oudshoorn, K. (2011). mice. *Journal of Statistical Software, 45*(3), 1–67.

## Licencia

Código bajo licencia MIT (ver [LICENSE](LICENSE)). Los datos de PISA pertenecen a la OCDE y se usan según sus términos.
