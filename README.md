# Dashboard Actuarial y Cobro CoDi (`dashboard-actuarial-codi`)

Aplicación en **R Shiny** para el análisis actuarial de pólizas y siniestros (seguro de automóviles, seguro de vida, comparación de periodos, tendencias y pronóstico, y modelos lineales generalizados), gestión de datos con persistencia `.rds` (`Polizas_Autos`, `Siniestros_Autos`, `Polizas_Vida`, `Reclamaciones_Vida`) y emisión/cobranza mediante **CoDi** integrando **Pey** (`httr2`) y un receptor de eventos en **Plumber** (`webhook_pey.R`).

> **Estado del proyecto:** Prototipo funcional en desarrollo / hackathon. La interfaz Shiny, los módulos analíticos y el servicio de webhook en Plumber corren en local; la integración en producción o con notificaciones externas desde internet requiere variables de entorno configuradas y exposición pública del webhook (o confirmación de prueba).

---

## Estructura del repositorio

* `app.R`: Aplicación principal en R Shiny con los módulos de análisis actuarial, gestión/emisión de pólizas (incluyendo flujo de autos y cobro CoDi) y actualización reactiva de métricas e indicadores.
* `webhook_pey.R`: Servicio HTTP en R con `plumber` que expone `GET /health` para verificar disponibilidad y `POST /webhook/pey` para recibir notificaciones de pago CoDi y registrar referencias pagadas.
* `.gitignore`: Exclusiones de archivos temporales de R/RStudio y elementos no deseados en el control de versiones.

---

## Requisitos en R

Instala en R los paquetes utilizados por los scripts (ajusta según las librerías cargadas en `app.R` y `webhook_pey.R`):

```r
install.packages(c(
  "shiny",
  "dplyr",
  "ggplot2",
  "plumber",
  "jsonlite",
  "httr2"
))
```

---

## Configuración de variables de entorno

No guardes llaves de API, tokens ni secretos directamente en el código. Define tus variables en local (por ejemplo, en un archivo `.Renviron` excluido por `.gitignore`) y léelas en R con `Sys.getenv()`:

```r
# Ejemplo de variables en .Renviron (valores ficticios de referencia)
PEY_API_KEY=tu_api_key_aqui
PEY_WEBHOOK_SECRET=tu_secreto_webhook_aqui
```

---

## Cómo ejecutar el proyecto en local

### 1. Levantar el webhook con Plumber (`webhook_pey.R`)
Abre R o RStudio en la carpeta del proyecto y ejecuta `webhook_pey.R` para arrancar el servidor `plumber` y revisar su documentación interactiva en Swagger (`/__docs__/`), probando `GET /health` y `POST /webhook/pey`.

### 2. Ejecutar la aplicación Shiny (`app.R`)
Abre `app.R` en RStudio y haz clic en **Run App** (o ejecuta `shiny::runApp("app.R")` en la consola).

---

## Notas de prueba y alcance

* Las pruebas de emisión y cobro en entorno local pueden utilizar datos de prueba o montos mínimos de validación (como pruebas de `$0.01 MXN` con referencia numérica y confirmación simulada cuando el entorno local no está expuesto por túnel HTTPS).
* Si se almacenan archivos `.rds` o registros locales generados durante pruebas, conviene mantenerlos fuera del repositorio o documentar claramente si son datos sintéticos.
