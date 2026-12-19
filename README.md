# 📊 Estadística Descriptiva Interactiva

Aplicación web interactiva hecha en **R Shiny** para aprender y calcular estadística descriptiva de forma visual, sencilla y profesional.

Está pensada para **estudiantes de bachillerato** (y primeros cursos universitarios) que necesiten:

- Organizar datos en tablas de frecuencias.
- Calcular la media, mediana y moda.
- Entender qué tan dispersos están los datos.
- Ver si una distribución es simétrica o sesgada.
- Graficar los datos de forma interactiva.
- Exportar los resultados a Excel y las gráficas en PNG.

---

## 🎯 ¿Para qué sirve esta aplicación?

Imagina que tienes las notas de un examen de 40 estudiantes, o las edades de los vecinos de tu barrio, o las estaturas de tu salón de clases. Esta app te ayuda a:

1. **Resumir** toda esa información en una tabla clara.
2. **Calcular** los valores representativos (media, mediana, moda).
3. **Medir** qué tan diferentes son los datos entre sí (dispersión).
4. **Ver** la forma de la distribución (si se inclina hacia un lado o si es plana).
5. **Graficar** los resultados de manera interactiva.
6. **Descargar** todo en Excel o como imágenes PNG.

---

## 🚀 ¿Cómo se usa? (Guía paso a paso)

### 🔹 Paso 1: Cargar los datos

En el panel izquierdo verás la sección **1. Datos**. Tienes dos formas de ingresar tu información:

#### Opción A — Subir un archivo (CSV o Excel)
- Haz clic en **Browse...** y selecciona tu archivo.
- Marca **"El archivo tiene encabezado"** si la primera fila tiene los nombres de las columnas.
- Si es un CSV, elige el separador correcto (normalmente **Coma**).
- Pulsa **🔄 Procesar datos**.

#### Opción B — Escribir los datos a mano
- Selecciona **Entrada manual**.
- Escribe un nombre para tu variable (por ejemplo: `edad`, `notas`, `estaturas`).
- Escribe los valores **separados por coma**. Ejemplo: 18, 22, 25, 30, 34, 37, 41, 45, 49, 52

- Pulsa **🔄 Procesar datos**.

> 💡 **Consejo:** Si escribes un valor que no es número (como una letra), la app lo descarta automáticamente y te avisa cuántos valores válidos quedaron.

En la parte derecha verás la **vista previa** de los datos cargados.

---

### 🔹 Paso 2: Configurar el análisis

Ve a la sección **2. Configuración** del panel izquierdo.

1. **Elegir variable:** si subiste un archivo con varias columnas, elige cuál quieres analizar.
2. **Tipo de tabla:**
 - **No agrupada:** muestra cada valor único con su frecuencia. Ideal si tienes pocos datos o valores repetidos.
 - **Agrupada:** agrupa los datos en intervalos (rangos). Ideal si tienes muchos datos diferentes.
3. **Si eliges Agrupada:**
 - **Sturges (automático):** la app calcula sola el número de intervalos y la amplitud.
 - **Manual:** puedes escribir el número de intervalos (`k`) o la amplitud (`a`). Si dejas uno vacío, la app usa Sturges automáticamente.
 - Verás una **vista previa** con los intervalos calculados antes de aplicar.
4. Pulsa **✅ Aplicar configuración**.

> 🔎 **¿Qué es la regla de Sturges?** Es una fórmula que dice cuántos intervalos conviene usar según cuántos datos tengas:  
> `k = 1 + 3.322 × log10(n)`  
> Por ejemplo, con 20 datos, `k ≈ 5` intervalos.

#### Filtros (opcional)
Si tu archivo tiene columnas de texto (como "sexo" o "curso"), al final de esta sección aparecerán **filtros** para analizar solo un grupo. Por ejemplo, analizar solo a las mujeres o solo a los hombres.

---

### 🔹 Paso 3: Ver los resultados

Ve a la sección **3. Resultados**. Encontrarás cuatro tarjetas:

#### 📋 Tabla de frecuencias
Muestra los intervalos (o valores), las frecuencias absolutas (`f_i`), las acumuladas (`F_i`), las relativas (`f_r`) y las relativas acumuladas (`F_r`), además de la marca de clase y los límites.

| Símbolo | Significado |
|---|---|
| `f_i` | Cuántas veces aparece ese valor o intervalo |
| `F_i` | Suma acumulada de `f_i` |
| `f_r` | Proporción del total (entre 0 y 1) |
| `F_r` | Proporción acumulada |
| **Marca de clase** | Punto medio del intervalo |
| **Límites** | Extremos inferior y superior del intervalo |

#### 🎯 Tendencia central
- **Media:** el promedio.
- **Mediana:** el valor del centro cuando ordenas los datos.
- **Moda:** el valor que más se repite (o el intervalo con más frecuencia).

#### 📏 Medidas de dispersión
Te dicen qué tan "esparcidos" están los datos:
- **Rango:** distancia entre el valor máximo y el mínimo.
- **Varianza y desviación estándar:** qué tanto se alejan los datos de la media.
- **Coeficiente de variación (CV):** compara la dispersión con la media. Se muestra con un semáforo:
- 🟢 `< 15%`: datos homogéneos.
- 🟡 `15% – 30%`: variabilidad moderada.
- 🔴 `> 30%`: datos muy dispersos.
- **Error estándar:** precisión de la media.
- **Rango intercuartílico (RIC):** diferencia entre el 75% y el 25% de los datos.
- **Desviación media:** promedio de las distancias a la media.

#### 📐 Medidas de apuntalamiento (forma)
Te dicen si la distribución es simétrica o no:
- **Asimetría de Fisher:** `0` = simétrica; positiva = cola a la derecha; negativa = cola a la izquierda.
- **Asimetría de Pearson:** otra forma de medir lo mismo.
- **Curtosis (exceso):** `0` = forma normal; positiva = más puntiaguda; negativa = más plana.
- **Curtosis percentílica:** versión robusta de la curtosis.

Cada medida de forma y el CV tienen un **semáforo** con su interpretación automática.

---

### 🔹 Paso 4: Ver las gráficas interactivas

Ve a la sección **4. Gráficas**. Encontrarás seis gráficas interactivas (puedes hacer zoom, pasar el mouse para ver valores y descargarlas con el botón de cámara):

1. **📊 Histograma y polígono:** muestra las barras de frecuencias y la línea que une las marcas de clase.
2. **📈 Ojiva:** frecuencia acumulada. Útil para ver cuántos datos quedan por debajo de cierto valor.
3. **📦 Boxplot:** muestra los cuartiles, la mediana y los valores atípicos (outliers).
4. **🌊 Densidad:** compara la forma de tus datos con una distribución normal teórica.
5. **📉 Q-Q plot:** sirve para ver si los datos siguen una distribución normal. Si los puntos siguen la línea, sí.
6. **🎭 Forma:** compara visualmente tu distribución con una normal y muestra la asimetría y curtosis con su semáforo.

---

### 🔹 Paso 5: Exportar los resultados

Ve a la sección **5. Exportar**:

- **⬇️ Descargar Excel:** genera un archivo `.xlsx` con hojas separadas para la tabla de frecuencias, tendencia central, dispersión, apuntalamiento y parámetros.
- **⬇️ Descargar ZIP de PNGs:** genera un archivo `.zip` con las gráficas seleccionadas en formato PNG de alta calidad.

---

## 🧠 Glosario rápido para estudiantes

| Término | Explicación sencilla |
|---|---|
| **Variable** | Lo que estás midiendo (edad, nota, estatura). |
| **Frecuencia** | Cuántas veces aparece un valor. |
| **Intervalo** | Un rango de valores (por ejemplo, de 18 a 25 años). |
| **Marca de clase** | El punto medio del intervalo. |
| **Media** | El promedio. |
| **Mediana** | El valor del centro. |
| **Moda** | El valor que más se repite. |
| **Desviación estándar** | Qué tanto se alejan los datos de la media. |
| **Coeficiente de variación** | La desviación estándar expresada como porcentaje de la media. |
| **Asimetría** | Si la distribución se inclina hacia un lado. |
| **Curtosis** | Si la distribución es puntiaguda o plana. |
| **Outlier (atípico)** | Un valor muy alejado del resto. |
| **Cuartil** | Valores que dividen los datos en cuatro partes iguales. |

---

## 📁 Estructura del proyecto

```text
Estadistica_Interactiva/
├── app.R                 # Punto de entrada de la aplicación
├── R/                    # Funciones estadísticas (lógica pura)
│   ├── datos.R
│   ├── agrupacion.R
│   ├── tabla_frecuencias.R
│   ├── medidas_tendencia.R
│   ├── medidas_dispersion.R
│   ├── medidas_apuntalamiento.R
│   ├── interpretacion.R
│   ├── graficas.R
│   └── exportar.R
├── modulos/              # Módulos Shiny por bloque temático
│   ├── mod_datos.R
│   ├── mod_configuracion.R
│   ├── mod_resultados.R
│   ├── mod_graficas.R
│   └── mod_exportar.R
├── www/
│   └── custom.css        # Estilos modo oscuro
├── data/
│   └── ejemplo_edad.csv  # Datos de ejemplo
├── tests/
│   └── test_funciones.R  # Pruebas manuales
├── README.md
└── renv/ (opcional)
```

## 💻 ¿Cómo ejecutar la aplicación localmente?
Requisitos

- R (versión 4.2 o superior recomendada)
- Paquetes necesarios:

```r
install.packages(c(
  "shiny", "bslib", "plotly", "DT", "dplyr",
  "readxl", "openxlsx", "zip"
))
```

## Ejecutar

```r
shiny::runApp()
```
Se abrirá la aplicación en tu navegador (normalmente en http://127.0.0.1:3474).


# ☁️ Despliegue en línea

La aplicación está desplegada en Posit Connect Cloud:

<p align="center">
  <a href="https://01a29041-8111-2c10-4734-185c3e42719f.share.connect.posit.cloud" target="_blank">
    <img src="https://img.shields.io/badge/🚀%20Abrir%20la%20App%20en%20línea-E86A17?style=for-the-badge&logo=shiny&logoColor=white" alt="Abrir aplicación en línea">
  </a>
</p>

> 👆 **Haz clic en el botón de arriba para abrir la aplicación directamente en tu navegador.**

También puedes copiar y pegar este enlace en tu navegador:

🔗 **URL pública:** `https://mseca-estadistica-interactiva.share.connect.posit.cloud`

## 📌 Notas técnicas

- Toda la lógica estadística está en R/ como funciones puras, sin dependencias de Shiny.

- Los módulos de interfaz están en modulos/, separados por bloque temático.

- El tema visual usa Bootstrap 5 vía bslib y un archivo CSS propio (www/custom.css) con paleta oscura: negro, gris, amarillo, naranja y rojo.

- Las gráficas son Plotly (interactivas).

- La exportación usa openxlsx para Excel y plotly::save_image + zip para PNGs.

## 📄 Licencia

Uso educativo libre. Puedes adaptar y compartir esta aplicación con fines académicos.