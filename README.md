# 📊 Reporte de Datos sobre Matrimonios y Uniones Infantiles, Tempranas y Forzadas (MUITF) en México  
# 📊 Data Report on Child, Early and Forced Marriages and Unions (CEFMU) in Mexico  

---

## 🇪🇸 Español

### 📌 Descripción  
Este repositorio contiene el código, las bases de datos procesadas y las visualizaciones utilizadas para elaborar el **Reporte de Datos 2025 sobre MUITF en México**.  
El objetivo es transparentar la metodología, permitir la replicabilidad y brindar acceso público a la evidencia utilizada para incidencia, investigación y comunicación.  

---

### 📂 Estructura del repositorio  
reporte-muitf-mexico-2025/
│
├── README.md # Este archivo
├── .gitignore # Exclusiones (datos crudos, temporales, etc.)
│
├── scripts/ # Scripts en R
│ ├── 01_clean_endireh.R
│ ├── 02_clean.R (nacimientos)
│ ├── 03_graficas.R (1 al 6 son de nacimientos)
│ ├── 04_graficas1 (endireh)
│ └── 04_graficas2 (endireh)
│
├── import/ # Datos crudos (NO incluidos en el repo por tamaño)
│ └── ENDIREH INEGI
│ └── Registros de Nacimientos Secretaria de Salud
│
├── clean_data/ # Datos procesados y ligeros (incluidos)
│ ├── endireh_clean.rds
│ ├── nacimientos_limpio_2024.rds
│ └── poblacion_ent.csv
│
├── output/ # Gráficas y tablas finales
│
└── doc/ # Documentos y referencias
├── Datos para comprender los matrimonios y uniones infantiles, tempranas y forzadas en México.pdf


---

### 📊 Fuentes de datos  

- **ENDIREH 2021** (INEGI): Encuesta Nacional sobre la Dinámica de las Relaciones en los Hogares.  
- **Registros de nacimientos 2024** (Secretaría de Salud, México).  
- **Proyecciones de población por entidad** (CONAPO/INEGI).  

---

### ⚙️ Metodología  

1. Limpieza y transformación de datos en R (`scripts/01_clean_endireh.R` y `02_clean_nacimientos.R`).  
2. Construcción de variables clave:  
   - `muitf` (antes de los 18 vs 18 o más).  
   - Violencias (`vio_edu`, `vio_com`, `vio_obs`, `vio_fam`, `vio_inf`, `vio_par`) y violencias sexuales (`sex_edu`, etc.).  
   - Diferencia de edad entre mujeres y sus parejas.  
   - Variables sociodemográficas (pertenencia indígena, nivel educativo, toma de decisiones).  
3. Análisis con el paquete **srvyr** aplicando factores de expansión.  
4. Visualización con **ggplot2** y exportación en `.svg`.  

---

### 📈 Reproducibilidad  

Para reproducir el análisis:  

```r
# Instalar dependencias
install.packages(c("tidyverse", "here", "srvyr", "survey", "janitor", "sf"))

# Ejecutar scripts en orden
source("scripts/01_clean_endireh.R")
source("scripts/02_clean_nacimientos.R")
source("scripts/03_analysis.R")
source("scripts/04_graphs.R")

🧩 Anexo y referencias

El anexo metodológico con detalle de variables está en doc/anexo_metodologico.md
.

Las referencias completas están en doc/referencias.bib
.

🤝 Créditos

Reporte de darios producido por Girls Not Brides – Secretaría Regional de América Latina y el Caribe, con apoyo de organizaciones miembros en México.
Procesamiento de datos: Mariell Gutiérrez Herrera

📢 Uso y licencia

Este repositorio se publica con fines de investigación, incidencia y difusión.
Por favor citar como:

Girls Not Brides LAC (2025). Reporte de Datos: Datos para comprender los matrimonios y uniones infantiles, tempranas y forzadas en México.
Disponible en: https://www.girlsnotbrides.es/documents/2450/GNB_compendio_web.pdf
