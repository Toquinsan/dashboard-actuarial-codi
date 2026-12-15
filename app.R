# =============================================================================
#  DASHBOARD ACTUARIAL INTERACTIVO  —  R + Shiny   (archivo único: app.R)
# -----------------------------------------------------------------------------
#  Instalación de paquetes (una sola vez, en la consola de R):
#    install.packages(c("shiny","shinydashboard","DT","ggplot2","plotly",
#                       "rmarkdown","knitr","tinytex"))
#    tinytex::install_tinytex()      # necesario SOLO para generar reportes PDF
#
#  Ejecución:   shiny::runApp("ruta/de/la/carpeta")      (o "Run App" en RStudio)
#  Pruebas:     Sys.setenv(ACTUARIAL_PRUEBAS = "1"); source("app.R")
#
#  Datos: 4 Data Frames de R guardados con saveRDS()/readRDS() en ./data/
#  Requiere R >= 4.1 y ggplot2 >= 3.4.
# =============================================================================

# ---- 0. PAQUETES -------------------------------------------------------------
paquetes_requeridos <- c("shiny", "shinydashboard", "DT", "ggplot2", "plotly", "rmarkdown", "knitr", "qrcode")
faltantes <- paquetes_requeridos[!vapply(paquetes_requeridos, requireNamespace, logical(1), quietly = TRUE)]
if (length(faltantes) > 0) {
  stop("Faltan paquetes. Ejecute en la consola de R:\n  install.packages(c(",
       paste0('"', faltantes, '"', collapse = ", "), "))", call. = FALSE)
}
suppressPackageStartupMessages({
  library(shiny); library(shinydashboard); library(DT); library(ggplot2); library(plotly)
})
# Gráficos estáticos: evita el error de plotly con ggplot2 4.x
plotlyOutput <- function(outputId, height = "400px", ...) plotOutput(outputId, height = height)
renderPlotly <- function(expr, env = parent.frame(), quoted = FALSE) {
  if (!quoted) expr <- substitute(expr)
  renderPlot(expr, env = env, quoted = TRUE)
}
ggplotly <- function(p, ...) p
Sys.setenv(PEY_API_KEY = "Aqui_Coloca_Tu_API")
# ---- 0B. COBRO CODI CON PEY (API + HTTR2) ----
if (!requireNamespace("httr2", quietly = TRUE)) {
  stop("Instale el paquete 'httr2' con: install.packages('httr2')", call. = FALSE)
}
library(httr2)

DIR_DATOS <- "data"
PEY_API_URL <- "https://api.pey.mx/codi/qr"
PEY_API_KEY <- Sys.getenv("PEY_API_KEY", unset = "Aqui_Coloca_Tu_API")
RUTA_PAGOS_CODI <- file.path(DIR_DATOS, "pagos_codi.rds")

leer_pagos_codi <- function() {
  if (!file.exists(RUTA_PAGOS_CODI)) return(list())
  tryCatch(readRDS(RUTA_PAGOS_CODI), error = function(e) list())
}

marcar_pago_codi <- function(ref) {
  if (!dir.exists(DIR_DATOS)) dir.create(DIR_DATOS, recursive = TRUE)
  pagos <- leer_pagos_codi()
  pagos[[as.character(ref)]] <- list(pagado = TRUE, confirmado_en = format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
  saveRDS(pagos, RUTA_PAGOS_CODI)
}

esta_pagado_codi <- function(ref) {
  if (is.null(ref) || !nzchar(ref)) return(FALSE)
  pagos <- leer_pagos_codi()
  isTRUE(pagos[[as.character(ref)]]$pagado)
}

crear_cobro_codi_pey <- function(monto, concepto, referencia, expiracion = 600L) {
  if (is.null(PEY_API_KEY) || !nzchar(PEY_API_KEY) || PEY_API_KEY %in% c("PEGA_AQUI_TU_API_KEY", "Aqui va la Api")) {
    stop("Configure su PEY_API_KEY antes de generar un cobro CoDi.")
  }
  req <- request(PEY_API_URL) |>
    req_headers(
      Authorization = paste("Bearer", PEY_API_KEY),
      `Content-Type` = "application/json"
    ) |>
    req_body_json(list(
      amount = round(as.numeric(monto), 2),
      concept = substr(as.character(concepto), 1, 40),
      expiration = as.integer(expiracion),
      numRef = as.character(referencia)
    )) |>
    req_error(is_error = function(resp) FALSE)
  
  resp <- req_perform(req)
  status <- resp_status(resp)
  cuerpo <- tryCatch(resp_body_json(resp, simplifyVector = FALSE), error = function(e) list(raw = resp_body_string(resp)))
  
  if (status < 200 || status >= 300) {
    detalle <- if (!is.null(cuerpo$message)) cuerpo$message else resp_body_string(resp)
    stop(sprintf("Error API pey (%d): %s", status, detalle))
  }
  cuerpo
}

# =============================================================================
#  1. CONSTANTES Y ESQUEMA DE LOS CUATRO DATA FRAMES
# =============================================================================
DIR_DATOS <- "data"
DIAS_ANIO <- 365.25        # base de conversión días -> años (exposición)

# Tipos: id, ref (id de póliza), text, date, int, num, lgl; un vector = lista de opciones
ESQUEMA <- list(
  Polizas_Autos = list(
    id_poliza = "id", fecha_nacimiento_conductor = "date", sexo_conductor = c("M", "F"),
    codigo_postal = "text", anio_vehiculo = "int", valor_vehiculo = "num",
    inicio_vigencia = "date", fin_vigencia = "date", suma_asegurada = "num",
    prima_neta = "num", deducible = "num", estatus = c("Vigente", "Cancelada", "Terminada")),
  Siniestros_Autos = list(
    id_siniestro = "id", id_poliza = "ref", fecha_ocurrencia = "date",
    monto_reclamado = "num", monto_pagado = "num"),
  Polizas_Vida = list(
    id_poliza = "id", fecha_nacimiento = "date", sexo = c("M", "F"), es_fumador = "lgl",
    plazo_anios = "int", inicio_vigencia = "date", fin_vigencia = "date",
    suma_asegurada = "num", prima_neta = "num"),
  Reclamaciones_Vida = list(
    id_reclamacion = "id", id_poliza = "ref", fecha_fallecimiento = "date",
    monto_indemnizado = "num")
)
TABLAS      <- names(ESQUEMA)
CLAVE       <- c(Polizas_Autos = "id_poliza", Siniestros_Autos = "id_siniestro",
                 Polizas_Vida = "id_poliza", Reclamaciones_Vida = "id_reclamacion")
PREFIJO     <- c(Polizas_Autos = "AUT", Siniestros_Autos = "SIN", Polizas_Vida = "VID", Reclamaciones_Vida = "REC")
TABLA_PADRE <- list(Siniestros_Autos = "Polizas_Autos", Reclamaciones_Vida = "Polizas_Vida")
TABLA_HIJA  <- list(Polizas_Autos = "Siniestros_Autos", Polizas_Vida = "Reclamaciones_Vida")
ID_COLS     <- c("id_poliza", "id_siniestro", "id_reclamacion")

tablas_de <- function(seguro, consolidada = TRUE) {
  base <- if (seguro == "Autos") c("Polizas_Autos", "Siniestros_Autos") else c("Polizas_Vida", "Reclamaciones_Vida")
  if (consolidada) c(base, paste0(seguro, "_Consolidado")) else base
}

# Paleta (fondo blanco, tonos azules)
AZUL <- c(oscuro = "#0a2f5c", medio = "#1f77d0", claro = "#6fb1f0", palido = "#eaf3fc")
PALETA <- c("Azul" = "#1f77d0", "Azul oscuro" = "#0a2f5c", "Azul claro" = "#6fb1f0", "Turquesa" = "#17a2b8",
            "Verde" = "#2e9e6b", "Naranja" = "#f08a24", "Rojo" = "#d64545", "Gris" = "#6c7a89")

# =============================================================================
#  2. FUNCIONES DE DATOS (tipos, validaciones, identificadores, persistencia RDS)
# =============================================================================
tipo_base <- function(def) if (length(def) > 1) "choice" else def
anio <- function(x) as.integer(format(x, "%Y"))

edad_en <- function(fnac, ref) {          # edad cumplida a la fecha `ref`
  fnac <- as.Date(fnac); ref <- as.Date(ref)
  a <- as.integer(format(ref, "%Y")) - as.integer(format(fnac, "%Y"))
  a - (format(ref, "%m%d") < format(fnac, "%m%d"))
}

crear_vacia <- function(tabla) {
  cols <- lapply(ESQUEMA[[tabla]], function(def) {
    switch(tipo_base(def),
           id = , text = , ref = , choice = character(0),
           date = as.Date(character(0)), int = integer(0), num = numeric(0), lgl = logical(0))
  })
  as.data.frame(cols, stringsAsFactors = FALSE)
}

parse_fecha <- function(x) {
  if (inherits(x, "Date")) return(x)
  x <- trimws(as.character(x)); x[x == ""] <- NA
  out <- as.Date(x, format = "%Y-%m-%d")
  i <- is.na(out) & !is.na(x)
  if (any(i)) out[i] <- as.Date(x[i], format = "%d/%m/%Y")
  out
}
parse_logico <- function(x) {
  if (is.logical(x)) return(x)
  v <- toupper(trimws(as.character(x)))
  ifelse(v %in% c("TRUE", "T", "SI", "SÍ", "S", "1", "YES", "Y"), TRUE,
         ifelse(v %in% c("FALSE", "F", "NO", "N", "0"), FALSE, NA))
}

# Fuerza columnas, orden y tipos del esquema
coercionar <- function(df, tabla) {
  esq <- ESQUEMA[[tabla]]
  for (col in names(esq)) {
    if (!col %in% names(df)) df[[col]] <- rep(NA, nrow(df))
    def <- esq[[col]]
    df[[col]] <- switch(tipo_base(def),
                        date = parse_fecha(df[[col]]),
                        int = suppressWarnings(as.integer(round(as.numeric(df[[col]])))),
                        num = suppressWarnings(as.numeric(df[[col]])),
                        lgl = parse_logico(df[[col]]),
                        choice = def[match(tolower(trimws(as.character(df[[col]]))), tolower(def))],
                        { v <- trimws(as.character(df[[col]])); v[v == ""] <- NA; v })
  }
  df[, names(esq), drop = FALSE]
}

siguiente_id <- function(df, tabla) {
  pref <- PREFIJO[[tabla]]; ids <- df[[CLAVE[[tabla]]]]
  num <- suppressWarnings(as.integer(sub("^.*-", "", ids[grepl(paste0("^", pref, "-[0-9]+$"), ids)])))
  sprintf("%s-%06d", pref, (if (length(num)) max(num) else 0L) + 1L)
}

# ---- Validación de un registro (devuelve vector de errores; vacío = válido) ----
validar_registro <- function(tabla, reg, d, modo = "nuevo") {
  err <- character(0); add <- function(m) err <<- c(err, m)
  esq <- ESQUEMA[[tabla]]; clave <- CLAVE[[tabla]]; df <- d[[tabla]]; hoy <- Sys.Date()
  for (col in names(esq)) if (is.na(reg[[col]])) add(sprintf("El campo '%s' está vacío o tiene un valor no válido.", col))
  if (length(err)) return(err)
  
  id <- reg[[clave]]; existe <- id %in% df[[clave]]
  if (modo == "nuevo" && existe) add(sprintf("Ya existe un registro con %s = %s.", clave, id))
  if (modo == "editar" && !existe) add("El registro que se desea modificar no existe.")
  
  otros <- df[df[[clave]] != id, , drop = FALSE]                       # duplicados por contenido
  if (nrow(otros) > 0) {
    cols <- setdiff(names(esq), clave)
    iguales <- Reduce(`&`, lapply(cols, function(cl) otros[[cl]] == reg[[cl]]))
    if (any(iguales, na.rm = TRUE)) add("Registro duplicado: ya existe otro con exactamente los mismos datos.")
  }
  
  if (tabla == "Polizas_Autos") {
    if (reg$fin_vigencia <= reg$inicio_vigencia) add("fin_vigencia debe ser posterior a inicio_vigencia.")
    if (reg$fecha_nacimiento_conductor >= reg$inicio_vigencia) add("La fecha de nacimiento debe ser anterior al inicio de vigencia.")
    ed <- edad_en(reg$fecha_nacimiento_conductor, reg$inicio_vigencia)
    if (ed < 16 || ed > 100) add("La edad del conductor al inicio debe estar entre 16 y 100 años.")
    if (!grepl("^[0-9]{5}$", reg$codigo_postal)) add("codigo_postal debe tener exactamente 5 dígitos.")
    if (reg$anio_vehiculo < 1950 || reg$anio_vehiculo > anio(hoy) + 1) add("anio_vehiculo fuera de rango (1950 a año actual + 1).")
    if (reg$valor_vehiculo <= 0) add("valor_vehiculo debe ser mayor que 0.")
    if (reg$suma_asegurada <= 0) add("suma_asegurada debe ser mayor que 0.")
    if (reg$prima_neta <= 0) add("prima_neta debe ser mayor que 0.")
    if (reg$deducible < 0 || reg$deducible > reg$suma_asegurada) add("deducible debe estar entre 0 y la suma asegurada.")
    if (modo == "editar") {
      s <- d$Siniestros_Autos[d$Siniestros_Autos$id_poliza == id, , drop = FALSE]
      if (nrow(s) && any(s$fecha_ocurrencia < reg$inicio_vigencia | s$fecha_ocurrencia > reg$fin_vigencia))
        add("Existen siniestros fuera de la nueva vigencia de la póliza.")
    }
  }
  if (tabla == "Siniestros_Autos") {
    pol <- d$Polizas_Autos[d$Polizas_Autos$id_poliza == reg$id_poliza, , drop = FALSE]
    if (nrow(pol) == 0) add("La póliza indicada no existe en Polizas_Autos.")
    else if (reg$fecha_ocurrencia < pol$inicio_vigencia || reg$fecha_ocurrencia > pol$fin_vigencia)
      add("La fecha de ocurrencia está fuera de la vigencia de la póliza.")
    if (reg$fecha_ocurrencia > hoy) add("La fecha de ocurrencia no puede ser futura.")
    if (reg$monto_reclamado < 0 || reg$monto_pagado < 0) add("Los montos no pueden ser negativos.")
    if (reg$monto_pagado > reg$monto_reclamado) add("monto_pagado no puede exceder monto_reclamado.")
  }
  if (tabla == "Polizas_Vida") {
    if (reg$fin_vigencia <= reg$inicio_vigencia) add("fin_vigencia debe ser posterior a inicio_vigencia.")
    if (reg$fecha_nacimiento >= reg$inicio_vigencia) add("La fecha de nacimiento debe ser anterior al inicio de vigencia.")
    ed <- edad_en(reg$fecha_nacimiento, reg$inicio_vigencia)
    if (ed < 0 || ed > 100) add("La edad al inicio debe estar entre 0 y 100 años.")
    if (reg$plazo_anios < 1 || reg$plazo_anios > 60) add("plazo_anios debe estar entre 1 y 60.")
    if (as.numeric(reg$fin_vigencia - reg$inicio_vigencia) > reg$plazo_anios * 366) add("La vigencia excede el plazo pactado en años.")
    if (reg$suma_asegurada <= 0) add("suma_asegurada debe ser mayor que 0.")
    if (reg$prima_neta <= 0) add("prima_neta debe ser mayor que 0.")
    if (modo == "editar") {
      r <- d$Reclamaciones_Vida[d$Reclamaciones_Vida$id_poliza == id, , drop = FALSE]
      if (nrow(r) && any(r$fecha_fallecimiento < reg$inicio_vigencia | r$fecha_fallecimiento > reg$fin_vigencia))
        add("Existe una reclamación fuera de la nueva vigencia de la póliza.")
    }
  }
  if (tabla == "Reclamaciones_Vida") {
    pol <- d$Polizas_Vida[d$Polizas_Vida$id_poliza == reg$id_poliza, , drop = FALSE]
    if (nrow(pol) == 0) add("La póliza indicada no existe en Polizas_Vida.")
    else {
      if (reg$fecha_fallecimiento < pol$inicio_vigencia || reg$fecha_fallecimiento > pol$fin_vigencia)
        add("La fecha de fallecimiento está fuera de la vigencia de la póliza.")
      if (reg$fecha_fallecimiento < pol$fecha_nacimiento) add("El fallecimiento no puede ser anterior al nacimiento.")
      if (reg$monto_indemnizado > pol$suma_asegurada) add("monto_indemnizado excede la suma asegurada de la póliza.")
    }
    if (reg$fecha_fallecimiento > hoy) add("La fecha de fallecimiento no puede ser futura.")
    if (reg$monto_indemnizado <= 0) add("monto_indemnizado debe ser mayor que 0.")
    ya <- d$Reclamaciones_Vida[d$Reclamaciones_Vida$id_poliza == reg$id_poliza & d$Reclamaciones_Vida$id_reclamacion != id, , drop = FALSE]
    if (nrow(ya) > 0) add("Esta póliza ya tiene una reclamación por fallecimiento registrada.")
  }
  err
}

validar_eliminacion <- function(tabla, id, d) {
  hija <- TABLA_HIJA[[tabla]]
  if (!is.null(hija)) {
    n <- sum(d[[hija]]$id_poliza == id)
    if (n > 0) return(sprintf("No se puede eliminar %s: tiene %d registro(s) en %s. Elimínelos primero.", id, n, hija))
  }
  character(0)
}

# ---- Importación de CSV (registro por registro, con reporte de rechazos) ----
importar_csv <- function(tabla, raw, d) {
  names(raw) <- trimws(names(raw)); clave <- CLAVE[[tabla]]
  faltan <- setdiff(setdiff(names(ESQUEMA[[tabla]]), clave), names(raw))
  if (length(faltan)) stop("Faltan columnas en el CSV: ", paste(faltan, collapse = ", "))
  if (!clave %in% names(raw)) raw[[clave]] <- NA
  nuevos <- coercionar(raw, tabla); df <- d[[tabla]]; rech <- list(); n_ok <- 0L
  for (i in seq_len(nrow(nuevos))) {
    reg <- nuevos[i, , drop = FALSE]
    if (is.na(reg[[clave]]) || reg[[clave]] == "") reg[[clave]] <- siguiente_id(df, tabla)
    d[[tabla]] <- df
    err <- validar_registro(tabla, reg, d, "nuevo")
    if (length(err)) rech[[length(rech) + 1]] <- data.frame(fila_csv = i + 1, id = reg[[clave]], motivo = paste(err, collapse = " | "), stringsAsFactors = FALSE)
    else { df <- rbind(df, reg); n_ok <- n_ok + 1L }
  }
  list(datos = df, n_ok = n_ok,
       rechazos = if (length(rech)) do.call(rbind, rech) else data.frame(fila_csv = integer(0), id = character(0), motivo = character(0)))
}

# ---- Persistencia ----
ruta_rds <- function(tabla, dir = DIR_DATOS) file.path(dir, paste0(tabla, ".rds"))
guardar_tabla <- function(tabla, df, dir = DIR_DATOS) {
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)
  saveRDS(df, ruta_rds(tabla, dir)); invisible(TRUE)
}
cargar_tablas <- function(dir = DIR_DATOS, demo = TRUE) {
  existen <- file.exists(vapply(TABLAS, ruta_rds, character(1), dir = dir))
  if (!any(existen)) {                                   # primera ejecución
    d <- if (demo) generar_demo() else setNames(lapply(TABLAS, crear_vacia), TABLAS)
    for (t in TABLAS) guardar_tabla(t, d[[t]], dir)
    return(d)
  }
  d <- setNames(lapply(TABLAS, function(t) {
    if (file.exists(ruta_rds(t, dir))) coercionar(readRDS(ruta_rds(t, dir)), t) else crear_vacia(t)
  }), TABLAS)
  d
}

# ---- Datos de demostración (SIMULADOS; se pueden vaciar desde la app) ----
generar_demo <- function(seed = 2024) {
  set.seed(seed); hoy <- Sys.Date(); f0 <- as.Date("2021-01-01")
  # Autos
  n <- 400
  ini <- f0 + sample(0:(as.integer(hoy - f0) - 30), n, replace = TRUE)
  sexo <- sample(c("M", "F"), n, TRUE, prob = c(.55, .45))
  edad0 <- round(runif(n, 18, 72))
  fnac <- ini - round(edad0 * DIAS_ANIO) - sample(0:364, n, TRUE)
  antig <- sample(0:12, n, TRUE, prob = exp(-0.25 * (0:12)))
  valor <- pmax(round(rlnorm(n, log(320000), 0.4) * exp(-0.07 * antig), -3), 40000)
  tasa <- 0.035 + 0.02 * (edad0 < 25) + 0.008 * (antig > 8) + 0.004 * (sexo == "M")
  fin <- ini + 365
  cancel <- runif(n) < 0.07
  fin[cancel] <- ini[cancel] + sample(60:300, sum(cancel), TRUE)
  prima <- round(valor * tasa * runif(n, .9, 1.1) * as.numeric(fin - ini) / 365, 2)
  ded <- round(valor * sample(c(.03, .05, .10), n, TRUE, prob = c(.3, .5, .2)))
  pa <- data.frame(
    id_poliza = sprintf("AUT-%06d", seq_len(n)), fecha_nacimiento_conductor = fnac, sexo_conductor = sexo,
    codigo_postal = sprintf("%05d", sample(c(72000, 72100, 72160, 72180, 72400, 72570, 72810, 72830), n, TRUE)),
    anio_vehiculo = anio(ini) - antig, valor_vehiculo = valor, inicio_vigencia = ini, fin_vigencia = fin,
    suma_asegurada = valor, prima_neta = prima, deducible = ded,
    estatus = ifelse(cancel, "Cancelada", ifelse(fin <= hoy, "Terminada", "Vigente")), stringsAsFactors = FALSE)
  dias_exp <- pmax(0, pmin(as.numeric(fin), as.numeric(hoy)) - as.numeric(ini))
  lam <- 0.12 * exp(0.6 * (edad0 < 25) - 0.15 * (sexo == "F") + 0.04 * antig) * dias_exp / DIAS_ANIO
  idx <- rep(seq_len(n), rpois(n, lam))
  fecha <- ini[idx] + floor(runif(length(idx)) * dias_exp[idx])
  media <- 12000 + 0.05 * valor[idx]
  rec <- round(rgamma(length(idx), shape = 2, scale = media / 2), 2)
  pag <- round(pmax(0, rec - ded[idx]), 2)
  o <- order(fecha)
  sa <- data.frame(id_siniestro = sprintf("SIN-%06d", seq_along(idx)), id_poliza = pa$id_poliza[idx],
                   fecha_ocurrencia = fecha, monto_reclamado = rec, monto_pagado = pag, stringsAsFactors = FALSE)[o, , drop = FALSE]
  sa$id_siniestro <- sprintf("SIN-%06d", seq_len(nrow(sa)))
  # Vida
  nv <- 300; fv0 <- as.Date("2015-01-01")
  iniv <- fv0 + sample(0:(as.integer(hoy - fv0) - 30), nv, TRUE)
  sexv <- sample(c("M", "F"), nv, TRUE); fum <- runif(nv) < 0.2
  edadv <- round(runif(nv, 22, 60))
  fnacv <- iniv - round(edadv * DIAS_ANIO) - sample(0:364, nv, TRUE)
  plazo <- sample(c(10L, 15L, 20L, 25L, 30L), nv, TRUE)
  finv <- iniv + round(plazo * DIAS_ANIO)
  suma <- sample(c(250000, 500000, 1e6, 1.5e6, 2e6), nv, TRUE, prob = c(.3, .3, .25, .1, .05))
  mult <- (1 + 0.9 * fum) * (1 - 0.2 * (sexv == "F"))
  prima_v <- pmax(round(suma * 0.0004 * exp(0.09 * (edadv - 30)) * mult, 2), 500)
  muerte <- as.Date(rep(NA_character_, nv))
  for (k in 0:29) {                                   # mortalidad simulada (exagerada a propósito para la demo)
    ik <- as.numeric(iniv) + round(k * DIAS_ANIO)
    dur <- pmin(ik + 365, as.numeric(finv), as.numeric(hoy)) - ik
    h <- 4 * 0.0004 * exp(0.09 * (edadv + k - 30)) * mult
    muere <- is.na(muerte) & dur > 0 & runif(nv) < 1 - exp(-h * pmax(dur, 0) / 365)
    if (any(muere)) muerte[muere] <- as.Date(ik[muere] + floor(runif(sum(muere)) * dur[muere]), origin = "1970-01-01")
  }
  pv <- data.frame(id_poliza = sprintf("VID-%06d", seq_len(nv)), fecha_nacimiento = fnacv, sexo = sexv, es_fumador = fum,
                   plazo_anios = plazo, inicio_vigencia = iniv, fin_vigencia = finv, suma_asegurada = suma,
                   prima_neta = prima_v, stringsAsFactors = FALSE)
  im <- which(!is.na(muerte))
  rc <- data.frame(id_reclamacion = sprintf("REC-%06d", seq_along(im)), id_poliza = pv$id_poliza[im],
                   fecha_fallecimiento = muerte[im], monto_indemnizado = suma[im], stringsAsFactors = FALSE)
  list(Polizas_Autos = coercionar(pa, "Polizas_Autos"), Siniestros_Autos = coercionar(sa, "Siniestros_Autos"),
       Polizas_Vida = coercionar(pv, "Polizas_Vida"), Reclamaciones_Vida = coercionar(rc, "Reclamaciones_Vida"))
}

# ---- Variables derivadas (se calculan al vuelo; NO se almacenan) ----
sumar_por <- function(niveles, ids, x) {
  if (length(niveles) == 0) return(numeric(0))
  if (length(ids) == 0) return(rep(0, length(niveles)))
  r <- as.numeric(tapply(x, factor(ids, levels = niveles), sum)); r[is.na(r)] <- 0; r
}
con_derivadas <- function(tabla, d) {
  df <- d[[tabla]]
  if (tabla == "Polizas_Autos") {
    df$edad_conductor <- edad_en(df$fecha_nacimiento_conductor, df$inicio_vigencia)
    df$antiguedad_vehiculo <- anio(df$inicio_vigencia) - df$anio_vehiculo
    df$exposicion_anios <- as.numeric(df$fin_vigencia - df$inicio_vigencia) / DIAS_ANIO
  } else if (tabla == "Siniestros_Autos") {
    df$anio_ocurrencia <- anio(df$fecha_ocurrencia); df$mes_ocurrencia <- as.integer(format(df$fecha_ocurrencia, "%m"))
  } else if (tabla == "Polizas_Vida") {
    df$edad_inicio <- edad_en(df$fecha_nacimiento, df$inicio_vigencia)
    df$edad_actual <- edad_en(df$fecha_nacimiento, Sys.Date())
    df$exposicion_anios <- as.numeric(df$fin_vigencia - df$inicio_vigencia) / DIAS_ANIO
  } else if (tabla == "Reclamaciones_Vida") {
    pol <- d$Polizas_Vida
    df$anio_fallecimiento <- anio(df$fecha_fallecimiento)
    df$edad_fallecimiento <- edad_en(pol$fecha_nacimiento[match(df$id_poliza, pol$id_poliza)], df$fecha_fallecimiento)
  }
  df
}
consolidado_autos <- function(d) {
  df <- con_derivadas("Polizas_Autos", d); s <- d$Siniestros_Autos
  df$n_siniestros <- as.integer(table(factor(s$id_poliza, levels = df$id_poliza)))
  df$monto_reclamado_total <- sumar_por(df$id_poliza, s$id_poliza, s$monto_reclamado)
  df$monto_pagado_total <- sumar_por(df$id_poliza, s$id_poliza, s$monto_pagado)
  df
}
consolidado_vida <- function(d) {
  df <- con_derivadas("Polizas_Vida", d); r <- d$Reclamaciones_Vida
  m <- match(df$id_poliza, r$id_poliza)
  df$fallecido <- as.integer(!is.na(m))
  df$monto_indemnizado <- ifelse(is.na(m), 0, r$monto_indemnizado[m])
  fin_obs <- pmin(as.numeric(df$fin_vigencia), as.numeric(Sys.Date()), ifelse(is.na(m), Inf, as.numeric(r$fecha_fallecimiento[m])))
  df$exposicion_observada_anios <- pmax(0, fin_obs - as.numeric(df$inicio_vigencia)) / DIAS_ANIO
  df
}
tabla_analisis <- function(nombre, d) {
  switch(nombre, Autos_Consolidado = consolidado_autos(d), Vida_Consolidado = consolidado_vida(d), con_derivadas(nombre, d))
}
vars_num   <- function(df) names(df)[vapply(df, is.numeric, logical(1))]
vars_fecha <- function(df) names(df)[vapply(df, function(z) inherits(z, "Date"), logical(1))]

# =============================================================================
#  3. FUNCIONES ESTADÍSTICAS
# =============================================================================
fmt <- function(x, d = 2) ifelse(is.na(x) | !is.finite(x), "—", formatC(x, format = "f", digits = d, big.mark = ","))
pct <- function(x, d = 1) ifelse(is.na(x) | !is.finite(x), "—", paste0(formatC(100 * x, format = "f", digits = d), "%"))

moda <- function(x) {
  x <- x[is.finite(x)]; if (!length(x)) return(NA_real_)
  t <- table(x)
  if (max(t) > 1) return(as.numeric(names(t)[t == max(t)][1]))
  dn <- density(x); dn$x[which.max(dn$y)]                       # sin valores repetidos: moda por densidad kernel
}
parse_percentiles <- function(txt) {
  p <- suppressWarnings(as.numeric(trimws(strsplit(as.character(txt), "[,; ]+")[[1]])))
  sort(unique(p[!is.na(p) & p > 0 & p < 100]))
}
resumen_descriptivo <- function(x, percentiles = numeric(0)) {
  x <- x[is.finite(x)]; n <- length(x)
  if (n < 1) stop("No hay datos numéricos válidos.")
  m <- mean(x); s <- if (n > 1) sd(x) else NA_real_
  m2 <- mean((x - m)^2)
  asim <- if (n > 2 && m2 > 0) mean((x - m)^3) / m2^1.5 else NA_real_
  curt <- if (n > 3 && m2 > 0) mean((x - m)^4) / m2^2 - 3 else NA_real_
  medidas <- data.frame(
    Estadistico = c("n (valores válidos)", "Media", "Mediana", "Moda", "Varianza (muestral)", "Desviación estándar",
                    "Coeficiente de variación", "Mínimo", "Máximo", "Rango", "Asimetría", "Curtosis (exceso)"),
    Valor = c(n, m, median(x), moda(x), if (n > 1) var(x) else NA, s, if (!is.na(s) && m != 0) s / abs(m) else NA,
              min(x), max(x), diff(range(x)), asim, curt), stringsAsFactors = FALSE)
  pr <- c(.25, .5, .75, seq(.1, .9, by = .1), percentiles / 100)
  et <- c("Q1 (25%)", "Q2 (mediana)", "Q3 (75%)", paste0("D", 1:9), if (length(percentiles)) paste0("P", percentiles) else character(0))
  posicion <- data.frame(Medida = et, Valor = as.numeric(quantile(x, pr, type = 7, names = FALSE)), stringsAsFactors = FALSE)
  list(medidas = medidas, posicion = posicion, moda_repetida = max(table(x)) > 1)
}
resumen_todas <- function(df) {
  nums <- setdiff(vars_num(df), ID_COLS)
  if (!length(nums)) return(data.frame())
  do.call(rbind, lapply(nums, function(v) {
    x <- df[[v]][is.finite(df[[v]])]
    data.frame(Variable = v, n = length(x), Media = mean(x), Desv_est = if (length(x) > 1) sd(x) else NA,
               Minimo = min(x), Q1 = quantile(x, .25, names = FALSE), Mediana = median(x),
               Q3 = quantile(x, .75, names = FALSE), Maximo = max(x), stringsAsFactors = FALSE)
  }))
}
interpretar_cor <- function(r) {
  a <- abs(r)
  fuerza <- if (a < 0.1) "prácticamente nula" else if (a < 0.3) "débil" else if (a < 0.5) "moderada" else if (a < 0.7) "fuerte" else "muy fuerte"
  dir <- if (r > 0) "positiva (ambas variables tienden a crecer juntas)" else if (r < 0) "negativa (cuando una crece, la otra tiende a disminuir)" else "sin dirección"
  paste0("Relación ", fuerza, if (a >= 0.1) paste0(", ", dir) else "", ". La correlación mide asociación, no causalidad.")
}
analizar_correlacion <- function(df, x, y, metodo = "pearson") {
  if (x == y) stop("Seleccione dos variables distintas.")
  dd <- df[, c(x, y)]; dd <- dd[is.finite(dd[[1]]) & is.finite(dd[[2]]), ]
  if (nrow(dd) < 3) stop("Se requieren al menos 3 observaciones completas.")
  if (sd(dd[[1]]) == 0 || sd(dd[[2]]) == 0) stop("Una de las variables es constante: la correlación no está definida.")
  ct <- suppressWarnings(cor.test(dd[[1]], dd[[2]], method = metodo, exact = FALSE))
  list(r = unname(ct$estimate), p = ct$p.value, n = nrow(dd), ic = if (metodo == "pearson") ct$conf.int else NULL,
       metodo = metodo, interpretacion = interpretar_cor(unname(ct$estimate)), datos = dd)
}
ajustar_regresion <- function(df, y, x) {
  if (x == y) stop("La variable dependiente e independiente deben ser distintas.")
  dd <- df[, c(x, y)]; dd <- dd[is.finite(dd[[1]]) & is.finite(dd[[2]]), ]
  d2 <- data.frame(X = dd[[1]], Y = dd[[2]]); n <- nrow(d2)
  if (n < 10) stop(sprintf("Se requieren al menos 10 observaciones completas (hay %d).", n))
  if (sd(d2$X) == 0 || sd(d2$Y) == 0) stop("Una de las variables es constante.")
  if (length(unique(d2$X)) < 3) stop("La variable independiente necesita al menos 3 valores distintos.")
  fit <- lm(Y ~ X, d2)
  list(fit = fit, datos = d2, n = n, x = x, y = y, resumen = summary(fit),
       shapiro = if (n <= 5000) tryCatch(shapiro.test(resid(fit)), error = function(e) NULL) else NULL)
}
ecuacion_texto <- function(res) {
  b <- coef(res$fit)
  sprintf("%s = %.4f %s %.4f × %s", res$y, b[[1]], ifelse(b[[2]] >= 0, "+", "−"), abs(b[[2]]), res$x)
}

# =============================================================================
#  4. DISTRIBUCIONES DE PROBABILIDAD (parametrización idéntica a las funciones de R)
# =============================================================================
DISTS <- list(
  bernoulli = list(nombre = "Bernoulli", tipo = "discreta",
                   par = list(list(id = "p", label = "Probabilidad de éxito (p)", value = 0.3, min = 0, max = 1, step = 0.01)),
                   chk = function(P) if (is.na(P$p) || P$p < 0 || P$p > 1) "p debe estar en [0, 1].",
                   d = function(x, P) dbinom(x, 1, P$p), p = function(q, P, lt = TRUE) pbinom(q, 1, P$p, lower.tail = lt),
                   q = function(u, P) qbinom(u, 1, P$p), media = function(P) P$p, var = function(P) P$p * (1 - P$p),
                   teoria = list(
                     def = "Variable aleatoria que toma el valor 1 (éxito) con probabilidad p y 0 (fracaso) con probabilidad 1 - p.",
                     par = "p: probabilidad de éxito, 0 ≤ p ≤ 1.   R: dbinom(x, size = 1, prob = p).",
                     form = "P(X = x) = p^x (1 - p)^(1 - x),  x ∈ {0, 1}\nF(x) = 0 si x < 0;  1 - p si 0 ≤ x < 1;  1 si x ≥ 1\nE[X] = p      Var(X) = p (1 - p)",
                     car = "Es el bloque básico de la Binomial. La varianza es máxima en p = 0.5.",
                     apl = "Indicador de si una póliza tiene (1) o no (0) un siniestro en el año, o de si el asegurado fallece (1) o sobrevive (0) en el periodo.")),
  binomial = list(nombre = "Binomial", tipo = "discreta",
                  par = list(list(id = "n", label = "Número de ensayos (n)", value = 10, min = 1, max = 100000, step = 1),
                             list(id = "p", label = "Probabilidad de éxito (p)", value = 0.2, min = 0, max = 1, step = 0.01)),
                  chk = function(P) if (is.na(P$n) || P$n < 1 || P$n != round(P$n) || P$n > 100000) "n debe ser un entero entre 1 y 100000."
                  else if (is.na(P$p) || P$p < 0 || P$p > 1) "p debe estar en [0, 1].",
                  d = function(x, P) dbinom(x, P$n, P$p), p = function(q, P, lt = TRUE) pbinom(q, P$n, P$p, lower.tail = lt),
                  q = function(u, P) qbinom(u, P$n, P$p), media = function(P) P$n * P$p, var = function(P) P$n * P$p * (1 - P$p),
                  teoria = list(
                    def = "Número de éxitos en n ensayos Bernoulli independientes con la misma probabilidad p.",
                    par = "n: número de ensayos (entero ≥ 1); p: probabilidad de éxito.   R: dbinom(x, size = n, prob = p).",
                    form = "P(X = x) = C(n, x) p^x (1 - p)^(n - x),  x = 0, 1, ..., n\nE[X] = n p      Var(X) = n p (1 - p)",
                    car = "Simétrica si p = 0.5; sesgada a la derecha si p < 0.5. Se aproxima a la Normal cuando n p (1 - p) es grande.",
                    apl = "Número de pólizas con siniestro entre n pólizas independientes con igual probabilidad; número de fallecimientos en un grupo de n asegurados homogéneos.")),
  poisson = list(nombre = "Poisson", tipo = "discreta",
                 par = list(list(id = "lambda", label = "Media (λ > 0)", value = 3, min = 0, max = 1e6, step = 0.1)),
                 chk = function(P) if (is.na(P$lambda) || P$lambda <= 0 || P$lambda > 1e6) "λ debe ser mayor que 0 (y menor o igual a 1,000,000).",
                 d = function(x, P) dpois(x, P$lambda), p = function(q, P, lt = TRUE) ppois(q, P$lambda, lower.tail = lt),
                 q = function(u, P) qpois(u, P$lambda), media = function(P) P$lambda, var = function(P) P$lambda,
                 teoria = list(
                   def = "Número de eventos que ocurren en un intervalo fijo cuando se presentan de forma independiente y a tasa constante.",
                   par = "λ: número esperado de eventos (λ > 0).   R: dpois(x, lambda).",
                   form = "P(X = x) = e^(-λ) λ^x / x!,  x = 0, 1, 2, ...\nE[X] = λ      Var(X) = λ",
                   car = "Media igual a varianza (equidispersión). Suma de Poisson independientes es Poisson.",
                   apl = "Modelo clásico de frecuencia de siniestros: λ = frecuencia × años-póliza de exposición. Si la varianza observada es mayor que la media, hay sobredispersión.")),
  geometrica = list(nombre = "Geométrica", tipo = "discreta",
                    par = list(list(id = "p", label = "Probabilidad de éxito (0 < p ≤ 1)", value = 0.25, min = 0, max = 1, step = 0.01)),
                    chk = function(P) if (is.na(P$p) || P$p <= 0 || P$p > 1) "p debe estar en (0, 1].",
                    d = function(x, P) dgeom(x, P$p), p = function(q, P, lt = TRUE) pgeom(q, P$p, lower.tail = lt),
                    q = function(u, P) qgeom(u, P$p), media = function(P) (1 - P$p) / P$p, var = function(P) (1 - P$p) / P$p^2,
                    teoria = list(
                      def = "Convención de R: número de FRACASOS antes del primer éxito en ensayos Bernoulli independientes (soporte 0, 1, 2, ...).",
                      par = "p: probabilidad de éxito (0 < p ≤ 1).   R: dgeom(x, prob = p). Otros textos cuentan ensayos (X + 1).",
                      form = "P(X = x) = (1 - p)^x p,  x = 0, 1, 2, ...\nF(x) = 1 - (1 - p)^(floor(x) + 1)\nE[X] = (1 - p)/p      Var(X) = (1 - p)/p²",
                      car = "Única distribución discreta sin memoria. Sesgada a la derecha.",
                      apl = "Número de años sin siniestro antes del primer siniestro de un asegurado; periodos de espera hasta el primer evento en esquemas de bonificación.")),
  uniforme = list(nombre = "Uniforme", tipo = "continua",
                  par = list(list(id = "a", label = "Mínimo (a)", value = 0, min = NA, max = NA, step = 1),
                             list(id = "b", label = "Máximo (b > a)", value = 1, min = NA, max = NA, step = 1)),
                  chk = function(P) if (is.na(P$a) || is.na(P$b) || P$a >= P$b) "Se requiere a < b.",
                  d = function(x, P) dunif(x, P$a, P$b), p = function(q, P, lt = TRUE) punif(q, P$a, P$b, lower.tail = lt),
                  q = function(u, P) qunif(u, P$a, P$b), media = function(P) (P$a + P$b) / 2, var = function(P) (P$b - P$a)^2 / 12,
                  lim = function(P) c(P$a - 0.1 * (P$b - P$a), P$b + 0.1 * (P$b - P$a)),
                  teoria = list(
                    def = "Todos los valores del intervalo [a, b] son igualmente probables.",
                    par = "a: mínimo; b: máximo (a < b).   R: dunif(x, min = a, max = b).",
                    form = "f(x) = 1/(b - a) para a ≤ x ≤ b\nF(x) = (x - a)/(b - a)\nE[X] = (a + b)/2      Var(X) = (b - a)²/12",
                    car = "Densidad constante; todos los cuantiles se obtienen linealmente.",
                    apl = "Supuesto de uniformidad de la fecha de ocurrencia de un siniestro dentro de la vigencia (base de la prima devengada pro-rata) o de la fecha de muerte dentro de un año.")),
  normal = list(nombre = "Normal", tipo = "continua",
                par = list(list(id = "mu", label = "Media (μ)", value = 0, min = NA, max = NA, step = 0.5),
                           list(id = "sigma", label = "Desviación estándar (σ > 0)", value = 1, min = 0, max = NA, step = 0.5)),
                chk = function(P) if (is.na(P$mu) || is.na(P$sigma) || P$sigma <= 0) "σ debe ser mayor que 0.",
                d = function(x, P) dnorm(x, P$mu, P$sigma), p = function(q, P, lt = TRUE) pnorm(q, P$mu, P$sigma, lower.tail = lt),
                q = function(u, P) qnorm(u, P$mu, P$sigma), media = function(P) P$mu, var = function(P) P$sigma^2,
                teoria = list(
                  def = "Distribución continua simétrica en forma de campana, determinada por su media y su desviación estándar.",
                  par = "μ: media; σ: desviación estándar (σ > 0).   R: dnorm(x, mean = μ, sd = σ) (usa σ, no σ²).",
                  form = "f(x) = 1/(σ √(2π)) · exp(-(x - μ)² / (2σ²))\nE[X] = μ      Var(X) = σ²",
                  car = "Cerrada bajo sumas independientes; por el Teorema Central del Límite aproxima sumas de muchas variables.",
                  apl = "Aproximación del siniestro agregado de carteras grandes. No es adecuada para la severidad individual (asimétrica y con cola pesada).")),
  exponencial = list(nombre = "Exponencial", tipo = "continua",
                     par = list(list(id = "rate", label = "Tasa (λ > 0)", value = 0.5, min = 0, max = NA, step = 0.1)),
                     chk = function(P) if (is.na(P$rate) || P$rate <= 0) "La tasa debe ser mayor que 0.",
                     d = function(x, P) dexp(x, P$rate), p = function(q, P, lt = TRUE) pexp(q, P$rate, lower.tail = lt),
                     q = function(u, P) qexp(u, P$rate), media = function(P) 1 / P$rate, var = function(P) 1 / P$rate^2,
                     lim = function(P) c(0, qexp(0.9995, P$rate)),
                     teoria = list(
                       def = "Tiempo de espera hasta el primer evento de un proceso de Poisson; es continua y sin memoria.",
                       par = "rate = λ > 0 (R usa tasa; escala = 1/λ).   R: dexp(x, rate = λ).",
                       form = "f(x) = λ e^(-λ x),  x ≥ 0\nF(x) = 1 - e^(-λ x)\nE[X] = 1/λ      Var(X) = 1/λ²",
                       car = "Propiedad de pérdida de memoria: P(X > s + t | X > s) = P(X > t). Tasa de riesgo constante.",
                       apl = "Tiempo entre siniestros sucesivos si la frecuencia es Poisson; severidades simples; tiempo hasta el fallecimiento con fuerza de mortalidad constante.")),
  gamma = list(nombre = "Gamma", tipo = "continua",
               par = list(list(id = "shape", label = "Forma (α > 0)", value = 2, min = 0, max = NA, step = 0.1),
                          list(id = "rate", label = "Tasa (β > 0)", value = 0.5, min = 0, max = NA, step = 0.1)),
               chk = function(P) if (is.na(P$shape) || is.na(P$rate) || P$shape <= 0 || P$rate <= 0) "La forma y la tasa deben ser mayores que 0.",
               d = function(x, P) dgamma(x, shape = P$shape, rate = P$rate), p = function(q, P, lt = TRUE) pgamma(q, shape = P$shape, rate = P$rate, lower.tail = lt),
               q = function(u, P) qgamma(u, shape = P$shape, rate = P$rate), media = function(P) P$shape / P$rate, var = function(P) P$shape / P$rate^2,
               lim = function(P) c(0, qgamma(0.9995, shape = P$shape, rate = P$rate)),
               teoria = list(
                 def = "Distribución continua positiva y asimétrica; generaliza a la Exponencial (α = 1) y es la suma de α exponenciales independientes cuando α es entero.",
                 par = "shape = α > 0; rate = β > 0 (escala = 1/β).   R: dgamma(x, shape = α, rate = β).",
                 form = "f(x) = β^α x^(α - 1) e^(-β x) / Γ(α),  x > 0\nE[X] = α/β      Var(X) = α/β²",
                 car = "Asimetría positiva (2/√α); el coeficiente de variación es 1/√α.",
                 apl = "Modelo habitual de la severidad de siniestros (GLM Gamma con enlace log) y del tiempo hasta el α-ésimo evento.")),
  weibull = list(nombre = "Weibull", tipo = "continua",
                 par = list(list(id = "shape", label = "Forma (k > 0)", value = 1.5, min = 0, max = NA, step = 0.1),
                            list(id = "scale", label = "Escala (λ > 0)", value = 2, min = 0, max = NA, step = 0.1)),
                 chk = function(P) if (is.na(P$shape) || is.na(P$scale) || P$shape <= 0 || P$scale <= 0) "La forma y la escala deben ser mayores que 0.",
                 d = function(x, P) dweibull(x, shape = P$shape, scale = P$scale), p = function(q, P, lt = TRUE) pweibull(q, shape = P$shape, scale = P$scale, lower.tail = lt),
                 q = function(u, P) qweibull(u, shape = P$shape, scale = P$scale),
                 media = function(P) P$scale * gamma(1 + 1 / P$shape),
                 var = function(P) P$scale^2 * (gamma(1 + 2 / P$shape) - gamma(1 + 1 / P$shape)^2),
                 lim = function(P) c(0, qweibull(0.9995, shape = P$shape, scale = P$scale)),
                 teoria = list(
                   def = "Distribución continua de tiempos de vida con tasa de riesgo potencia del tiempo; flexible para modelar fallas o supervivencia.",
                   par = "shape = k > 0; scale = λ > 0.   R: dweibull(x, shape = k, scale = λ).",
                   form = "f(x) = (k/λ) (x/λ)^(k - 1) exp(-(x/λ)^k),  x ≥ 0\nF(x) = 1 - exp(-(x/λ)^k)\nE[X] = λ Γ(1 + 1/k)      Var(X) = λ² [Γ(1 + 2/k) - Γ(1 + 1/k)²]",
                   car = "k < 1: riesgo decreciente; k = 1: Exponencial; k > 1: riesgo creciente (envejecimiento).",
                   apl = "Tiempos de supervivencia y de reclamación, mortalidad con riesgo creciente con la edad, duración de vehículos o componentes."))
)

fmtn <- function(x) format(x, trim = TRUE, digits = 8)
texto_param <- function(key, P) paste0(DISTS[[key]]$nombre, "(", paste(names(P), "=", vapply(P, fmtn, ""), collapse = ", "), ")")

calcular_dist <- function(key, P, calc, x = NA, a = NA, b = NA, u = NA) {
  D <- DISTS[[key]]; disc <- D$tipo == "discreta"
  msg <- D$chk(P); if (!is.null(msg)) stop(msg)
  x <- x %||% NA; a <- a %||% NA; b <- b %||% NA; u <- u %||% NA
  if (calc %in% c("igual", "le", "lt", "ge", "gt") && is.na(x)) stop("Ingrese un valor de x.")
  if (calc == "int") { if (is.na(a) || is.na(b)) stop("Ingrese a y b."); if (a > b) stop("Se requiere a ≤ b.") }
  if (calc == "q" && (is.na(u) || u <= 0 || u >= 1)) stop("La probabilidad p debe estar en el intervalo (0, 1).")
  Fm <- function(q, lt = TRUE) suppressWarnings(D$p(q, P, lt))
  v <- switch(calc,
              igual = suppressWarnings(D$d(x, P)),
              le = Fm(x), lt = if (disc) Fm(ceiling(x) - 1) else Fm(x),
              ge = if (disc) Fm(ceiling(x) - 1, FALSE) else Fm(x, FALSE),
              gt = Fm(x, FALSE),
              int = Fm(b) - (if (disc) Fm(ceiling(a) - 1) else Fm(a)),
              q = D$q(u, P))
  et <- switch(calc,
               igual = if (disc) sprintf("P(X = %s)", fmtn(x)) else sprintf("f(%s) [densidad, no es probabilidad]", fmtn(x)),
               le = sprintf("P(X ≤ %s)", fmtn(x)), lt = sprintf("P(X < %s)", fmtn(x)),
               ge = sprintf("P(X ≥ %s)", fmtn(x)), gt = sprintf("P(X > %s)", fmtn(x)),
               int = sprintf("P(%s ≤ X ≤ %s)", fmtn(a), fmtn(b)), q = sprintf("Cuantil de orden p = %s", fmtn(u)))
  list(valor = v, etiqueta = et, x = x, a = a, b = b, u = u)
}
region_logica <- function(calc, xs, x, a, b, qv) {
  switch(calc, igual = xs == x, le = xs <= x, lt = xs < x, ge = xs >= x, gt = xs > x,
         int = xs >= a & xs <= b, q = xs <= qv)
}
soporte_dist <- function(key, P) {
  D <- DISTS[[key]]
  if (D$tipo == "discreta") {
    lo <- D$q(1e-4, P); hi <- D$q(1 - 1e-4, P)
    if (!is.finite(hi)) hi <- lo + 10
    if (hi <= lo) hi <- lo + 1
    seq(lo, min(hi, lo + 400))
  } else {
    r <- if (!is.null(D$lim)) D$lim(P) else c(D$q(5e-4, P), D$q(1 - 5e-4, P))
    seq(r[1], r[2], length.out = 400)
  }
}
graficar_dist <- function(key, P, calc, res, color, color_sel) {
  D <- DISTS[[key]]; disc <- D$tipo == "discreta"; xs <- soporte_dist(key, P)
  dd <- data.frame(x = xs, fx = D$d(xs, P), Fx = D$p(xs, P))
  qv <- if (calc == "q") res$valor else NA
  dd$sel <- region_logica(calc, dd$x, res$x, res$a, res$b, qv)
  marcas <- switch(calc, int = c(res$a, res$b), q = qv, res$x)
  nom <- texto_param(key, P)
  if (disc) {
    p1 <- ggplot(dd, aes(x = x, y = fx, fill = sel)) + geom_col(width = 0.8) +
      scale_fill_manual(values = c("FALSE" = "#cfdceb", "TRUE" = color), guide = "none") +
      labs(title = paste0("Función de probabilidad — ", nom), x = "x", y = "P(X = x)")
    p2 <- ggplot(dd, aes(x = x, y = Fx)) + geom_step(colour = color, linewidth = 1, direction = "hv") +
      geom_point(colour = color_sel, size = 1.6) + ylim(0, 1) +
      labs(title = paste0("Función de distribución acumulada — ", nom), x = "x", y = "F(x) = P(X ≤ x)")
  } else {
    p1 <- ggplot(dd, aes(x = x, y = fx))
    if (any(dd$sel)) p1 <- p1 + geom_area(data = dd[dd$sel, ], aes(x = x, y = fx), fill = color, alpha = .45)
    p1 <- p1 + geom_line(colour = color, linewidth = 1) +
      labs(title = paste0("Función de densidad — ", nom), x = "x", y = "f(x)")
    p2 <- ggplot(dd, aes(x = x, y = Fx)) + geom_line(colour = color, linewidth = 1) + ylim(0, 1) +
      labs(title = paste0("Función de distribución acumulada — ", nom), x = "x", y = "F(x)")
  }
  marcas <- marcas[is.finite(marcas)]
  if (length(marcas)) { p1 <- p1 + geom_vline(xintercept = marcas, linetype = "dashed", colour = "#6c7a89"); p2 <- p2 + geom_vline(xintercept = marcas, linetype = "dashed", colour = "#6c7a89") }
  tabla <- if (disc) data.frame(x = dd$x, `P(X = x)` = dd$fx, `P(X ≤ x)` = dd$Fx, check.names = FALSE) else NULL
  list(pdf = p1 + tema_az(), cdf = p2 + tema_az(), tabla = tabla)
}

# =============================================================================
#  5. FUNCIONES ACTUARIALES (frecuencia, severidad, prima pura, siniestralidad, mortalidad)
#  Convenciones: vigencia = [inicio, fin); exposición = días / 365.25;
#  prima devengada = prima_neta × (días expuestos en el periodo / días de la vigencia);
#  si la póliza se cancela, fin_vigencia es la fecha de cancelación (y prima_neta la prima
#  efectivamente aplicable); en vida, prima_neta es anual y la exposición termina al fallecer.
# =============================================================================
base_autos <- function(d, d1, d2) {
  pol <- d$Polizas_Autos; if (!nrow(pol)) return(NULL)
  s <- d$Siniestros_Autos; s <- s[s$fecha_ocurrencia >= d1 & s$fecha_ocurrencia <= d2, , drop = FALSE]
  ini <- as.numeric(pol$inicio_vigencia); fin <- as.numeric(pol$fin_vigencia)
  dias <- pmax(0, pmin(fin, as.numeric(d2) + 1) - pmax(ini, as.numeric(d1)))
  pol$expo <- dias / DIAS_ANIO
  pol$prima_dev <- pol$prima_neta * dias / (fin - ini)
  pol$n_siniestros <- as.numeric(table(factor(s$id_poliza, levels = pol$id_poliza)))
  pol$monto_reclamado <- sumar_por(pol$id_poliza, s$id_poliza, s$monto_reclamado)
  pol$monto_pagado <- sumar_por(pol$id_poliza, s$id_poliza, s$monto_pagado)
  pol$edad_inicio <- edad_en(pol$fecha_nacimiento_conductor, pol$inicio_vigencia)
  pol$antiguedad_veh <- anio(pol$inicio_vigencia) - pol$anio_vehiculo
  pol$grupo_edad <- cut(pol$edad_inicio, c(-Inf, 24, 34, 44, 54, 64, Inf), labels = c("<25", "25-34", "35-44", "45-54", "55-64", "65+"))
  pol$grupo_antig <- cut(pol$antiguedad_veh, c(-Inf, 2, 5, 10, Inf), labels = c("0-2 años", "3-5 años", "6-10 años", "11+ años"))
  pol
}
resumen_autos <- function(b, base = "monto_pagado") {
  if (is.null(b) || sum(b$expo) <= 0) return(NULL)
  expo <- sum(b$expo); n <- sum(b$n_siniestros); costo <- sum(b[[base]]); pd <- sum(b$prima_dev)
  frec <- n / expo; sev <- if (n > 0) costo / n else NA_real_
  data.frame(polizas = sum(b$expo > 0), expo = expo, siniestros = n, monto_reclamado = sum(b$monto_reclamado),
             monto_pagado = sum(b$monto_pagado), frecuencia = frec, severidad = sev, prima_pura = costo / expo,
             prima_devengada = pd, siniestralidad = if (pd > 0) costo / pd else NA_real_)
}
estado_autos <- function(pol, corte) {
  c(Vigentes = sum(pol$inicio_vigencia <= corte & pol$fin_vigencia > corte),
    Terminadas = sum(pol$estatus != "Cancelada" & pol$fin_vigencia <= corte),
    Canceladas = sum(pol$estatus == "Cancelada" & pol$fin_vigencia <= corte),
    `No iniciadas` = sum(pol$inicio_vigencia > corte))
}
por_grupo <- function(b, var, resumen_fn) {
  b <- b[b$expo > 0, , drop = FALSE]
  g <- b[[var]]; lv <- if (is.factor(g)) levels(g) else sort(unique(as.character(g[!is.na(g)])))
  g <- as.character(g); g[is.na(g)] <- "(sin dato)"
  g <- factor(g, levels = c(lv, "(sin dato)"))
  r <- lapply(split(b, g), resumen_fn)
  r <- Filter(Negate(is.null), r)
  if (!length(r)) return(NULL)
  out <- do.call(rbind, Map(function(nm, x) cbind(Grupo = nm, x), names(r), r)); rownames(out) <- NULL; out
}
credibilidad <- function(n) min(1, sqrt(n / 1082))      # crédibilidad clásica (90 %, ±5 %) para frecuencia Poisson
avisos_autos <- function(r) {
  a <- character(0)
  if (is.null(r)) return("No hay exposición en el periodo seleccionado.")
  if (r$expo < 50) a <- c(a, sprintf("Exposición baja (%.1f años-póliza < 50): los indicadores son muy inestables.", r$expo))
  if (r$siniestros == 0) a <- c(a, "No hay siniestros en el periodo: la severidad no está definida y la frecuencia observada es 0.")
  else if (r$siniestros < 30) a <- c(a, sprintf("Solo %d siniestros (< 30): frecuencia y severidad poco confiables; no deben usarse para tarifar.", r$siniestros))
  z <- credibilidad(r$siniestros)
  if (z < 1) a <- c(a, sprintf("Crédibilidad de la frecuencia (criterio clásico, 1,082 siniestros para plena): Z = %.2f. Debería combinarse con información externa.", z))
  if (!is.na(r$prima_devengada) && r$prima_devengada <= 0) a <- c(a, "Prima devengada nula: la siniestralidad no puede calcularse.")
  c(a, "Los datos no incluyen reservas ni siniestros ocurridos no reportados (IBNR): los periodos recientes tienden a subestimar el costo final.",
    "Estos indicadores son descriptivos de la cartera; no constituyen una tarifa ni una predicción garantizada.")
}
hallazgos_segmentos <- function(tab, total, min_exp = 20) {
  if (is.null(tab) || nrow(tab) < 2) return(character(0))
  t <- tab[tab$expo >= min_exp & !is.na(tab$frecuencia), , drop = FALSE]
  if (nrow(t) < 2) return("Ningún segmento alcanza 20 años-póliza de exposición para comparaciones confiables.")
  i <- which.max(t$frecuencia); h <- character(0)
  h <- c(h, sprintf("El segmento «%s» tiene la mayor frecuencia (%.4f), %.2f veces la frecuencia total (%d siniestros).", t$Grupo[i], t$frecuencia[i], t$frecuencia[i] / total$frecuencia, t$siniestros[i]))
  ts <- t[!is.na(t$siniestralidad), , drop = FALSE]
  if (nrow(ts)) { j <- which.max(ts$siniestralidad); h <- c(h, sprintf("La mayor siniestralidad corresponde a «%s» (%s) frente a %s del total.", ts$Grupo[j], pct(ts$siniestralidad[j]), pct(total$siniestralidad))) }
  h
}

base_vida <- function(d, d1, d2) {
  pol <- d$Polizas_Vida; if (!nrow(pol)) return(NULL)
  rec <- d$Reclamaciones_Vida; m <- match(pol$id_poliza, rec$id_poliza)
  muerte <- rec$fecha_fallecimiento[m]; nu <- function(x) as.numeric(x)
  fin_ef <- pmin(nu(pol$fin_vigencia), ifelse(is.na(muerte), Inf, nu(muerte)))
  pol$expo <- pmax(0, pmin(fin_ef, nu(d2) + 1) - pmax(nu(pol$inicio_vigencia), nu(d1))) / DIAS_ANIO
  pol$fin_ef <- fin_ef; pol$muerte_f <- muerte
  pol$muertes <- as.integer(!is.na(muerte) & nu(muerte) >= nu(d1) & nu(muerte) <= nu(d2))
  pol$monto_indemnizado <- ifelse(pol$muertes == 1, rec$monto_indemnizado[m], 0)
  pol$vigente <- pol$inicio_vigencia <= d2 & pol$fin_vigencia > d2 & (is.na(muerte) | muerte > d2)
  pol$edad_inicio <- edad_en(pol$fecha_nacimiento, pol$inicio_vigencia)
  pol$edad_corte <- edad_en(pol$fecha_nacimiento, d2)
  pol$sexo_g <- pol$sexo
  pol$fumador <- ifelse(pol$es_fumador, "Fumador", "No fumador")
  pol$grupo_edad_inicio <- cut(pol$edad_inicio, c(-Inf, 29, 39, 49, 59, Inf), labels = c("<30", "30-39", "40-49", "50-59", "60+"))
  pol
}
resumen_vida <- function(b) {
  if (is.null(b) || sum(b$expo) <= 0) return(NULL)
  expo <- sum(b$expo); mu <- sum(b$muertes); tasa <- mu / expo
  data.frame(polizas = sum(b$expo > 0), expo = expo, muertes = mu, monto_indemnizado = sum(b$monto_indemnizado),
             suma_asegurada = sum(b$suma_asegurada[b$expo > 0]), tasa_mortalidad = tasa * 1000, q_aprox = 1 - exp(-tasa))
}
mortalidad_edad <- function(b, d1, d2, ancho = 5) {      # exposición dividida por edad alcanzada
  nu <- function(x) as.numeric(x); fn <- nu(b$fecha_nacimiento); ini <- pmax(nu(b$inicio_vigencia), nu(d1))
  fin <- pmin(b$fin_ef, nu(d2) + 1); edad_m <- floor((nu(b$muerte_f) - fn) / DIAS_ANIO)
  out <- lapply(seq(0, 100 - ancho, by = ancho), function(x0) {
    lo <- fn + x0 * DIAS_ANIO; hi <- fn + (x0 + ancho) * DIAS_ANIO
    e <- sum(pmax(0, pmin(fin, hi) - pmax(ini, lo))) / DIAS_ANIO
    mu <- sum(b$muertes == 1 & !is.na(edad_m) & edad_m >= x0 & edad_m < x0 + ancho)
    data.frame(Grupo = sprintf("%d-%d", x0, x0 + ancho - 1), edad_ini = x0, expo = e, muertes = mu,
               tasa_mortalidad = if (e > 0) mu / e * 1000 else NA_real_)
  })
  out <- do.call(rbind, out); out[out$expo > 0, , drop = FALSE]
}
avisos_vida <- function(r) {
  if (is.null(r)) return("No hay exposición en el periodo seleccionado.")
  a <- character(0)
  if (r$expo < 500) a <- c(a, sprintf("Exposición baja (%.1f años-persona < 500): la tasa observada es muy volátil.", r$expo))
  if (r$muertes == 0) a <- c(a, "No hay fallecimientos en el periodo: la tasa observada es 0 y su intervalo es muy amplio.")
  else if (r$muertes < 30) a <- c(a, sprintf("Solo %d fallecimientos (< 30): la tasa observada no es confiable para derivar tablas de mortalidad.", r$muertes))
  c(a, "La mortalidad de una cartera de asegurados refleja selección y no equivale a la mortalidad poblacional.",
    "La tasa observada (muertes / años-persona) es descriptiva; no se ha comparado contra una tabla estándar ni constituye una tarifa.")
}

# Series por periodos (año / trimestre / mes)
inicio_periodo <- function(f, gran) {
  y <- format(f, "%Y"); m <- as.integer(format(f, "%m"))
  switch(gran, year = as.Date(paste0(y, "-01-01")), quarter = as.Date(sprintf("%s-%02d-01", y, 3 * ((m - 1) %/% 3) + 1)),
         month = as.Date(sprintf("%s-%02d-01", y, m)))
}
etiqueta_periodo <- function(s, gran) {
  switch(gran, year = format(s, "%Y"), quarter = paste0(format(s, "%Y"), "-T", (as.integer(format(s, "%m")) - 1) %/% 3 + 1), month = format(s, "%Y-%m"))
}
serie_indicadores <- function(seg, d, d1, d2, gran, base = "monto_pagado") {
  starts <- seq(inicio_periodo(d1, gran), d2, by = gran)
  out <- lapply(starts, function(s) {
    e_full <- seq(s, by = gran, length.out = 2)[2] - 1
    s_ef <- max(s, d1); e_ef <- min(e_full, d2)
    r <- if (seg == "Autos") resumen_autos(base_autos(d, s_ef, e_ef), base) else resumen_vida(base_vida(d, s_ef, e_ef))
    if (is.null(r)) return(NULL)
    cbind(data.frame(periodo = s, etiqueta = etiqueta_periodo(s, gran), completo = (s >= d1 & e_full <= d2), stringsAsFactors = FALSE), r)
  })
  out <- Filter(Negate(is.null), out)
  if (!length(out)) return(NULL)
  do.call(rbind, out)
}
metricas_error <- function(y, yhat) {
  ok <- !is.na(y) & !is.na(yhat); e <- y[ok] - yhat[ok]
  c(RMSE = sqrt(mean(e^2)), MAE = mean(abs(e)), MAPE = if (any(y[ok] != 0)) mean(abs(e[y[ok] != 0] / y[ok][y[ok] != 0])) else NA_real_)
}
pronosticar <- function(y, h, metodo, frecuencia = 12) {
  n <- length(y); t <- seq_len(n); ok <- !is.na(y)
  if (metodo == "lm") {
    if (sum(ok) < 6) stop("Se requieren al menos 6 periodos con dato para ajustar una tendencia lineal.")
    dat <- data.frame(y = y[ok], t = t[ok]); fit <- lm(y ~ t, dat); s <- summary(fit)
    nd <- data.frame(t = n + seq_len(h)); pr <- predict(fit, nd, interval = "prediction", level = 0.95)
    aj <- rep(NA_real_, n); aj[ok] <- fitted(fit)
    ac <- if (sum(ok) > 3) acf(resid(fit), plot = FALSE)$acf[2] else NA_real_
    return(list(ajuste = aj, futuro = data.frame(t = nd$t, fit = pr[, "fit"], lwr = pr[, "lwr"], upr = pr[, "upr"]),
                desc = "Tendencia lineal por mínimos cuadrados (intervalo de predicción al 95 %).",
                extra = c(`Pendiente por periodo` = coef(fit)[["t"]], `p-valor pendiente` = s$coefficients["t", 4], `R²` = s$r.squared, `Autocorrelación residual (lag 1)` = ac)))
  }
  if (anyNA(y)) stop("La serie tiene periodos sin dato (p. ej., severidad sin siniestros). Use la tendencia lineal o cambie de indicador/granularidad.")
  if (metodo == "hw") {
    if (n < 2 * frecuencia + 2) stop(sprintf("Holt-Winters estacional requiere al menos %d periodos (hay %d).", 2 * frecuencia + 2, n))
    hw <- HoltWinters(ts(y, frequency = frecuencia), seasonal = "additive"); desc <- "Holt-Winters aditivo (nivel, tendencia y estacionalidad)."
  } else {
    if (n < 6) stop("Holt requiere al menos 6 periodos.")
    hw <- HoltWinters(ts(y), gamma = FALSE); desc <- "Suavizamiento exponencial de Holt (nivel y tendencia)."
  }
  pr <- predict(hw, n.ahead = h, prediction.interval = TRUE, level = 0.95)
  xh <- as.numeric(hw$fitted[, "xhat"]); aj <- rep(NA_real_, n); aj[(n - length(xh) + 1):n] <- xh
  list(ajuste = aj, futuro = data.frame(t = n + seq_len(h), fit = as.numeric(pr[, "fit"]), lwr = as.numeric(pr[, "lwr"]), upr = as.numeric(pr[, "upr"])),
       desc = desc, extra = c(alpha = hw$alpha, beta = if (is.numeric(hw$beta)) hw$beta else NA, gamma = if (is.numeric(hw$gamma)) hw$gamma else NA))
}

# ---- GLM de frecuencia (Poisson) y severidad (Gamma) para autos ----
PRED_AUTOS <- c("Sexo del conductor" = "sexo_conductor", "Edad al inicio" = "edad_inicio", "Antigüedad del vehículo" = "antiguedad_veh",
                "Valor del vehículo" = "valor_vehiculo", "Deducible" = "deducible")
ajustar_glm_autos <- function(d, d1, d2, tipo, preds, base_costo = "monto_pagado") {
  avisos <- character(0); b <- base_autos(d, d1, d2)
  if (is.null(b)) stop("No hay pólizas de automóviles.")
  if (!length(preds)) stop("Seleccione al menos una variable explicativa.")
  if (tipo == "gamma") {
    s <- d$Siniestros_Autos; s <- s[s$fecha_ocurrencia >= d1 & s$fecha_ocurrencia <= d2, , drop = FALSE]
    dat <- data.frame(y = s[[base_costo]], b[match(s$id_poliza, b$id_poliza), c("sexo_conductor", "edad_inicio", "antiguedad_veh", "valor_vehiculo", "deducible")])
    n0 <- nrow(dat); dat <- dat[!is.na(dat$y) & dat$y > 0, , drop = FALSE]
    if (n0 > nrow(dat)) avisos <- c(avisos, sprintf("Se excluyeron %d siniestros con monto 0 (la Gamma requiere y > 0).", n0 - nrow(dat)))
    if (nrow(dat) < 30) stop(sprintf("Datos insuficientes: solo %d siniestros con monto positivo (mínimo 30).", nrow(dat)))
  } else {
    dat <- b[b$expo > 0, , drop = FALSE]; dat$y <- dat$n_siniestros
    if (nrow(dat) < 100) stop(sprintf("Datos insuficientes: solo %d pólizas con exposición (mínimo 100).", nrow(dat)))
    if (sum(dat$y) < 30) stop(sprintf("Datos insuficientes: solo %d siniestros (mínimo 30).", sum(dat$y)))
  }
  usados <- character(0); escalas <- list()
  for (p in preds) {
    v <- dat[[p]]
    if (is.numeric(v)) {
      if (is.na(sd(v)) || sd(v) == 0) { avisos <- c(avisos, sprintf("'%s' es constante y se excluyó.", p)); next }
      escalas[[p]] <- c(media = mean(v), sd = sd(v)); dat[[p]] <- as.numeric(scale(v))
    } else {
      dat[[p]] <- factor(dat[[p]])
      if (nlevels(dat[[p]]) < 2) { avisos <- c(avisos, sprintf("'%s' tiene un solo nivel y se excluyó.", p)); next }
    }
    usados <- c(usados, p)
  }
  if (!length(usados)) stop("Ninguna variable explicativa es utilizable.")
  nums <- usados[vapply(usados, function(p) is.numeric(dat[[p]]), logical(1))]
  if (length(nums) > 1) { cm <- abs(cor(dat[, nums, drop = FALSE])); diag(cm) <- 0
  if (any(cm > 0.9)) avisos <- c(avisos, "Hay variables explicativas con |correlación| > 0.9: posible multicolinealidad.") }
  npar <- length(usados) + 1
  eventos <- if (tipo == "gamma") nrow(dat) else sum(dat$y)
  if (eventos < 10 * npar) avisos <- c(avisos, sprintf("Hay menos de 10 eventos por parámetro (%d eventos, %d parámetros): modelo poco estable.", eventos, npar))
  rhs <- paste(usados, collapse = " + ")
  fml <- if (tipo == "gamma") as.formula(paste("y ~", rhs)) else as.formula(paste("y ~", rhs, "+ offset(log(expo))"))
  fam <- switch(tipo, poisson = poisson(link = "log"), quasipoisson = quasipoisson(link = "log"), gamma = Gamma(link = "log"))
  ajustar <- function(datos) withCallingHandlers(glm(fml, family = fam, data = datos),
                                                 warning = function(w) { avisos <<- c(avisos, conditionMessage(w)); invokeRestart("muffleWarning") })
  fit <- tryCatch(ajustar(dat), error = function(e) stop("El modelo no pudo ajustarse: ", conditionMessage(e)))
  if (!fit$converged) avisos <- c(avisos, "El algoritmo IRLS no convergió.")
  if (any(is.na(coef(fit)))) avisos <- c(avisos, "Algunos coeficientes no están identificados (colinealidad exacta).")
  sm <- summary(fit); cf <- sm$coefficients
  tabla <- data.frame(Termino = rownames(cf), Estimado = cf[, 1], Error_est = cf[, 2], Estadistico = cf[, 3], p_valor = cf[, 4],
                      Factor_exp = exp(cf[, 1]), row.names = NULL, stringsAsFactors = FALSE)
  disp <- if (tipo == "poisson") sum(residuals(fit, "pearson")^2) / fit$df.residual else sm$dispersion
  if (tipo == "poisson" && disp > 1.5) avisos <- c(avisos, sprintf("Sobredispersión (φ = %.2f > 1.5): los errores estándar están subestimados; considere Quasi-Poisson.", disp))
  mu <- fitted(fit); met_in <- metricas_error(dat$y, mu)
  met_out <- NULL; umbral <- if (tipo == "gamma") 100 else 300
  if (nrow(dat) >= umbral) {
    set.seed(2024); idx <- sample(nrow(dat), floor(0.8 * nrow(dat)))
    pr <- tryCatch({ f2 <- suppressWarnings(ajustar(dat[idx, ])); predict(f2, newdata = dat[-idx, ], type = "response") }, error = function(e) NULL)
    if (!is.null(pr)) met_out <- metricas_error(dat$y[-idx], pr)
  } else avisos <- c(avisos, "Pocos datos para validación 80/20: solo se reportan métricas dentro de la muestra (optimistas).")
  metricas <- data.frame(Metrica = c("RMSE", "MAE"), Dentro_muestra = unname(met_in[c("RMSE", "MAE")]),
                         Validacion_20pct = if (!is.null(met_out)) unname(met_out[c("RMSE", "MAE")]) else NA_real_)
  resumen <- data.frame(Medida = c("Observaciones", "Devianza nula", "Devianza residual", "% de devianza explicada",
                                   "AIC", "Dispersión estimada"),
                        Valor = c(nrow(dat), fit$null.deviance, fit$deviance, 100 * (1 - fit$deviance / fit$null.deviance),
                                  if (tipo == "quasipoisson") NA else fit$aic, disp))
  # Gráficas
  if (tipo == "gamma") {
    pd <- data.frame(observado = dat$y, ajustado = mu)
    g1 <- ggplot(pd, aes(ajustado, observado)) + geom_point(colour = AZUL[["medio"]], alpha = .5) +
      geom_abline(slope = 1, intercept = 0, colour = "#d64545", linetype = "dashed") + scale_x_log10() + scale_y_log10() +
      labs(title = "Severidad: observado vs. ajustado (escala log)", x = "Ajustado", y = "Observado") + tema_az()
  } else {
    dat$mu <- mu; dat$rk <- rank(mu / dat$expo, ties.method = "first"); dat$dec <- ceiling(dat$rk * 10 / nrow(dat))
    pd <- do.call(rbind, lapply(split(dat, dat$dec), function(g) data.frame(decil = g$dec[1], observada = sum(g$y) / sum(g$expo), ajustada = sum(g$mu) / sum(g$expo))))
    g1 <- ggplot(pd, aes(x = ajustada, y = observada)) + geom_point(colour = AZUL[["medio"]], size = 3) +
      geom_abline(slope = 1, intercept = 0, colour = "#d64545", linetype = "dashed") +
      labs(title = "Frecuencia por decil de riesgo: observada vs. ajustada", x = "Frecuencia ajustada", y = "Frecuencia observada") + tema_az()
  }
  rd <- data.frame(ajustado = predict(fit, type = "link"), residuo = residuals(fit, "deviance"))
  g2 <- ggplot(rd, aes(ajustado, residuo)) + geom_point(colour = AZUL[["medio"]], alpha = .4) +
    geom_hline(yintercept = 0, colour = "#d64545", linetype = "dashed") +
    labs(title = "Residuos de devianza vs. predictor lineal", x = "Predictor lineal", y = "Residuo de devianza") + tema_az()
  sig <- tabla[tabla$Termino != "(Intercept)" & tabla$p_valor < 0.05, , drop = FALSE]
  interp <- if (nrow(sig)) paste0("Efectos significativos (p < 0.05): ", paste(sprintf("%s multiplica el %s por %.3f", sig$Termino,
                                                                                       if (tipo == "gamma") "costo medio" else "frecuencia", sig$Factor_exp), collapse = "; "),
                                  ". Las variables numéricas están estandarizadas (efecto por +1 desviación estándar).")
  else "Ninguna variable explicativa resulta significativa al 5 %. Interprete con cautela."
  list(tabla = tabla, resumen = resumen, metricas = metricas, avisos = avisos, g1 = g1, g2 = g2, formula = deparse(fml),
       interpretacion = interp, tipo = tipo, n = nrow(dat))
}

# =============================================================================
#  6. GRÁFICAS GENÉRICAS (ggplot2)
# =============================================================================
tema_az <- function() theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold", colour = AZUL[["oscuro"]], size = 13), panel.grid.minor = element_blank(),
        plot.subtitle = element_text(colour = "#35557a"))

preparar_x <- function(v, agrup) {
  if (inherits(v, "Date")) v <- if (agrup == "Mes") format(v, "%Y-%m") else if (agrup == "Año") format(v, "%Y") else format(v)
  if (!is.factor(v)) { u <- unique(v[!is.na(v)]); v <- factor(v, levels = sort(u)) }
  v
}
agregar_xy <- function(xv, yv, agreg) {
  if (is.null(yv)) { yv <- rep(1, length(xv)); f <- function(z) sum(z) }
  else f <- switch(agreg, Suma = function(z) sum(z, na.rm = TRUE), Media = function(z) mean(z, na.rm = TRUE), Mediana = function(z) median(z, na.rm = TRUE))
  ok <- !is.na(xv)
  r <- aggregate(list(y = yv[ok]), by = list(x = xv[ok]), FUN = f)
  r[is.finite(r$y), , drop = FALSE]
}
agregar_refs <- function(p, v, refs, colr, horizontal = FALSE) {
  v <- v[is.finite(v)]
  if ("Media" %in% refs) p <- p + (if (horizontal) geom_hline(yintercept = mean(v), colour = colr, linetype = "dashed", linewidth = .8) else geom_vline(xintercept = mean(v), colour = colr, linetype = "dashed", linewidth = .8))
  if ("Mediana" %in% refs) p <- p + (if (horizontal) geom_hline(yintercept = median(v), colour = colr, linetype = "dotted", linewidth = .9) else geom_vline(xintercept = median(v), colour = colr, linetype = "dotted", linewidth = .9))
  p
}
sub_refs <- function(v, refs) {
  v <- v[is.finite(v)]
  s <- c(if ("Media" %in% refs) paste("Media =", fmt(mean(v))), if ("Mediana" %in% refs) paste("Mediana =", fmt(median(v))))
  if (length(s)) paste(s, collapse = "   |   ") else NULL
}

OPTS_DEF <- list(color = AZUL[["medio"]], color_ref = "#d64545", titulo = "", xlab = "", ylab = "", bins = 30,
                 refs = c("Media", "Mediana"), normal = TRUE, tendencia = FALSE, agrup = "Mes", agreg = "Suma")

grafica_generica <- function(df, tipo, x, y, o) {
  o <- modifyList(OPTS_DEF, o[!vapply(o, is.null, logical(1))])
  col <- o$color; colr <- o$color_ref; refs <- o$refs
  tt <- function(def) if (nzchar(o$titulo)) o$titulo else def
  xl <- function(def) if (nzchar(o$xlab)) o$xlab else def
  yl <- function(def) if (nzchar(o$ylab)) o$ylab else def
  if (is.null(x) || !(x %in% c(names(df), "(Ninguno)"))) stop("Seleccione la variable X.")
  if (tipo == "Histograma") {
    v <- df[[x]]; if (!is.numeric(v)) stop("El histograma requiere una variable numérica.")
    v <- v[is.finite(v)]; if (length(v) < 2) stop("Datos insuficientes (se requieren al menos 2 valores).")
    dd <- data.frame(x = v); p <- ggplot(dd, aes(x = x))
    if (isTRUE(o$normal) && sd(v) > 0) {
      p <- p + geom_histogram(aes(y = after_stat(density)), bins = o$bins, fill = col, colour = "white", alpha = .85) +
        stat_function(fun = dnorm, args = list(mean = mean(v), sd = sd(v)), colour = colr, linewidth = 1)
      ylab_def <- "Densidad"
    } else { p <- p + geom_histogram(bins = o$bins, fill = col, colour = "white", alpha = .85); ylab_def <- "Frecuencia" }
    p <- agregar_refs(p, v, refs, colr) + labs(title = tt(paste("Histograma de", x)), subtitle = sub_refs(v, refs), x = xl(x), y = yl(ylab_def))
    return(list(plot = p + tema_az(), datos = dd))
  }
  if (tipo == "Barras" || tipo == "Líneas") {
    yv <- if (is.null(y) || y == "(Conteo)") NULL else df[[y]]
    if (!is.null(yv) && !is.numeric(yv)) stop("Y debe ser numérica o '(Conteo)'.")
    ylab_def <- if (is.null(yv)) "Conteo" else paste(o$agreg, "de", y)
    if (tipo == "Barras") {
      xv <- df[[x]]
      if (is.numeric(xv) && length(unique(xv)) > 40) stop("X tiene demasiados valores distintos para barras; use histograma o agrúpe por otra variable.")
      xv <- preparar_x(xv, o$agrup); if (nlevels(xv) > 60) stop("X tiene más de 60 categorías.")
      agr <- agregar_xy(xv, yv, o$agreg); if (!nrow(agr)) stop("No hay datos para graficar.")
      p <- ggplot(agr, aes(x = x, y = y)) + geom_col(fill = col, alpha = .9)
      p <- agregar_refs(p, agr$y, refs, colr, horizontal = TRUE) +
        labs(title = tt(paste(ylab_def, "por", x)), subtitle = sub_refs(agr$y, refs), x = xl(x), y = yl(ylab_def)) +
        theme(axis.text.x = element_text(angle = 45, hjust = 1))
      return(list(plot = p + tema_az() + theme(axis.text.x = element_text(angle = 45, hjust = 1)), datos = agr))
    }
    xv <- df[[x]]
    if (inherits(xv, "Date")) xv <- if (o$agrup == "Mes") as.Date(format(xv, "%Y-%m-01")) else if (o$agrup == "Año") as.Date(format(xv, "%Y-01-01")) else xv
    else if (!is.numeric(xv)) xv <- preparar_x(xv, "Sin agrupar")
    agr <- agregar_xy(xv, yv, o$agreg); if (nrow(agr) < 2) stop("Se necesitan al menos 2 puntos para una línea.")
    agr <- agr[order(agr$x), ]
    p <- ggplot(agr, aes(x = x, y = y, group = 1)) + geom_line(colour = col, linewidth = 1) + geom_point(colour = col, size = 2)
    p <- agregar_refs(p, agr$y, refs, colr, horizontal = TRUE) +
      labs(title = tt(paste(ylab_def, "según", x)), subtitle = sub_refs(agr$y, refs), x = xl(x), y = yl(ylab_def))
    return(list(plot = p + tema_az(), datos = agr))
  }
  if (tipo == "Dispersión") {
    if (is.null(y) || !(y %in% names(df)) || !is.numeric(df[[y]])) stop("Seleccione una variable Y numérica.")
    xv <- df[[x]]; if (!(is.numeric(xv) || inherits(xv, "Date"))) stop("X debe ser numérica o fecha para el diagrama de dispersión.")
    dd <- data.frame(x = xv, y = df[[y]]); dd <- dd[!is.na(dd$x) & is.finite(dd$y), ]
    if (nrow(dd) < 3) stop("Datos insuficientes.")
    p <- ggplot(dd, aes(x = x, y = y)) + geom_point(colour = col, alpha = .6, size = 2)
    if (isTRUE(o$tendencia)) p <- p + geom_smooth(method = "lm", formula = y ~ x, colour = colr, fill = colr, alpha = .15)
    p <- agregar_refs(p, dd$y, refs, colr, horizontal = TRUE) +
      labs(title = tt(paste(y, "vs.", x)), subtitle = sub_refs(dd$y, refs), x = xl(x), y = yl(y))
    return(list(plot = p + tema_az(), datos = dd))
  }
  if (tipo == "Cajas y bigotes") {
    if (is.null(y) || !(y %in% names(df)) || !is.numeric(df[[y]])) stop("Seleccione una variable Y numérica.")
    g <- if (x == "(Ninguno)") factor(rep("Todos", nrow(df))) else preparar_x(df[[x]], "Año")
    if (nlevels(g) > 30) stop("La variable de agrupación tiene más de 30 categorías.")
    dd <- data.frame(g = g, y = df[[y]]); dd <- dd[is.finite(dd$y) & !is.na(dd$g), ]
    if (nrow(dd) < 3) stop("Datos insuficientes.")
    p <- ggplot(dd, aes(x = g, y = y)) + geom_boxplot(fill = col, alpha = .55, colour = AZUL[["oscuro"]], outlier.alpha = .4)
    p <- agregar_refs(p, dd$y, refs, colr, horizontal = TRUE) +
      labs(title = tt(paste("Distribución de", y, if (x != "(Ninguno)") paste("por", x) else "")), subtitle = sub_refs(dd$y, refs), x = xl(if (x == "(Ninguno)") "" else x), y = yl(y))
    return(list(plot = p + tema_az(), datos = dd))
  }
  stop("Tipo de gráfica no reconocido.")
}

# =============================================================================
#  7. REPORTES PDF (R Markdown)
# =============================================================================
it_txt  <- function(titulo, txt) list(tipo = "texto", titulo = titulo, contenido = txt)
it_tab  <- function(titulo, df) list(tipo = "tabla", titulo = titulo, contenido = df)
it_graf <- function(titulo, p) list(tipo = "grafica", titulo = titulo, contenido = p)

a_pdf <- function(x) {
  x <- as.character(x)
  mapa <- c("≤" = "<=", "≥" = ">=", "×" = "x", "μ" = "mu", "σ" = "sigma", "λ" = "lambda", "α" = "alpha", "β" = "beta",
            "ρ" = "rho", "π" = "pi", "Σ" = "Sum", "²" = "\\^2", "→" = "->", "≈" = "\\~", "−" = "-", "—" = "-", "–" = "-",
            "·" = "*", "√" = "sqrt", "∈" = "in", "≠" = "!=", "φ" = "phi", "Γ" = "Gamma", "«" = "\"", "»" = "\"",
            "_" = "\\_", "|" = "/", "\n" = " ")
  for (k in names(mapa)) x <- gsub(k, mapa[[k]], x, fixed = TRUE)
  x
}
mostrar_reporte <- function(info) {
  cat("## Datos utilizados\n\n", paste(a_pdf(info$datos), collapse = "\n\n"), "\n\n", sep = "")
  cat("## Procedimientos aplicados\n\n", paste0("- ", a_pdf(info$procedimiento), collapse = "\n"), "\n\n", sep = "")
  cat("## Resultados\n\n")
  for (it in info$resultados) {
    cat("### ", a_pdf(it$titulo), "\n\n", sep = "")
    if (it$tipo == "texto") cat(paste(a_pdf(it$contenido), collapse = "\n\n"), "\n\n", sep = "")
    if (it$tipo == "tabla") {
      df <- it$contenido; if (nrow(df) > 40) { cat("(Se muestran las primeras 40 filas de ", nrow(df), ")\n\n", sep = ""); df <- head(df, 40) }
      df[] <- lapply(df, function(z) if (is.numeric(z)) round(z, 4) else if (is.factor(z)) as.character(z) else z)
      names(df) <- a_pdf(names(df)); df[] <- lapply(df, function(z) if (is.character(z)) a_pdf(z) else z)
      cat(paste(knitr::kable(df, format = "pipe"), collapse = "\n"), "\n\n", sep = "")
    }
    if (it$tipo == "grafica") { print(it$contenido); cat("\n\n") }
  }
  cat("## Interpretación\n\n", paste(a_pdf(info$interpretacion), collapse = "\n\n"), "\n\n", sep = "")
  invisible(NULL)
}
generar_reporte_pdf <- function(archivo, titulo, info) {
  dir_tmp <- tempfile("reporte_"); dir.create(dir_tmp); rmd <- file.path(dir_tmp, "reporte.Rmd")
  lineas <- c("---", sprintf("title: \"%s\"", gsub("\"", "'", a_pdf(titulo))),
              sprintf("date: \"Fecha de elaboración: %s\"", format(Sys.Date(), "%d/%m/%Y")),
              "output: pdf_document", "geometry: margin=1.5cm", "fontsize: 10pt", "lang: es", "---", "",
              "```{r setup, include=FALSE}",
              "knitr::opts_chunk$set(echo = FALSE, warning = FALSE, message = FALSE, fig.width = 7, fig.height = 4)",
              "options(knitr.kable.NA = '-')",
              "```", "",
              "```{r contenido, results='asis'}", "mostrar_reporte(info)", "```")
  con <- file(rmd, "w", encoding = "UTF-8"); writeLines(lineas, con); close(con)
  env <- new.env(parent = globalenv()); env$info <- info; env$mostrar_reporte <- mostrar_reporte
  rmarkdown::render(rmd, output_format = "pdf_document", output_file = "reporte.pdf", output_dir = dir_tmp, envir = env, quiet = TRUE, encoding = "UTF-8")
  file.copy(file.path(dir_tmp, "reporte.pdf"), archivo, overwrite = TRUE)
  invisible(archivo)
}

# =============================================================================
#  8. INTERFAZ (UI)
# =============================================================================
DT_ES <- list(search = "Buscar:", lengthMenu = "Mostrar _MENU_ registros", info = "Registros _START_ a _END_ de _TOTAL_",
              infoEmpty = "Sin registros", infoFiltered = "(filtrado de _MAX_)", emptyTable = "Tabla vacía",
              zeroRecords = "Sin coincidencias", paginate = list(previous = "Anterior", `next` = "Siguiente"))

CSS <- "
.content-wrapper, .right-side { background-color: #ffffff; }
.skin-blue .main-header .logo, .skin-blue .main-header .logo:hover, .skin-blue .main-header .navbar { background-color: #0b4f9c; }
.skin-blue .main-sidebar { background-color: #0a2f5c; }
.skin-blue .sidebar-menu > li.active > a, .skin-blue .sidebar-menu > li:hover > a { background: #0f4c8a; border-left-color: #6fb1f0; }
.skin-blue .sidebar-menu > li > a { color: #dbe9f9; }
.box { border-top: 3px solid #1f77d0; box-shadow: 0 1px 4px rgba(10,47,92,.15); }
.box.box-primary > .box-header { background: #eaf3fc; }
.box.box-solid.box-primary > .box-header { background: #1f77d0; }
h2.titulo-seccion { color: #0a2f5c; margin-top: 0; font-weight: 700; }
p.descripcion { color: #35557a; margin-bottom: 16px; font-size: 15px; }
.nav-tabs-custom > .nav-tabs > li.active { border-top-color: #1f77d0; }
.nav-tabs > li > a { color: #0a2f5c; }
.kpi-fila { display: grid; grid-template-columns: repeat(auto-fill, minmax(165px, 1fr)); gap: 12px; margin-bottom: 14px; }
.kpi { background: #eaf3fc; border-left: 4px solid #1f77d0; border-radius: 6px; padding: 10px 14px; }
.kpi-valor { font-size: 22px; font-weight: 700; color: #0a2f5c; line-height: 1.2; }
.kpi-titulo { font-size: 12px; color: #35557a; text-transform: uppercase; letter-spacing: .4px; }
.kpi-sub { font-size: 11px; color: #6c7a89; }
.aviso { background: #fff7e6; border-left: 4px solid #f0a020; padding: 8px 12px; margin: 6px 0; border-radius: 4px; color: #6b4a00; font-size: 13px; }
.nota { background: #eaf3fc; border-left: 4px solid #1f77d0; padding: 8px 12px; margin: 6px 0; border-radius: 4px; color: #0a2f5c; font-size: 13px; }
.resultado-dist { background: #eaf3fc; border: 1px solid #b6d4f2; border-radius: 8px; padding: 14px 18px; margin: 10px 0; }
.resultado-dist .valor { font-size: 28px; font-weight: 700; color: #0a2f5c; }
.form-grid { display: grid; grid-template-columns: repeat(auto-fill, minmax(215px, 1fr)); gap: 2px 16px; }
.campo-id { padding: 6px 0 14px; color: #0a2f5c; }
pre.formulas { background: #f5f9fe; border: 1px solid #d3e4f7; color: #0a2f5c; }
.btn-primary { background-color: #1f77d0; border-color: #1a66b3; }
"

cabecera <- function(titulo, descripcion) tagList(h2(titulo, class = "titulo-seccion"), p(descripcion, class = "descripcion"))
manual <- function(...) fluidRow(box(title = "Manual breve de funcionamiento", status = "primary", width = 12, collapsible = TRUE, collapsed = TRUE, ...))
kpi <- function(titulo, valor, sub = NULL) div(class = "kpi", div(class = "kpi-valor", valor), div(class = "kpi-titulo", titulo), if (!is.null(sub)) div(class = "kpi-sub", sub))
fila_kpi <- function(...) div(class = "kpi-fila", ...)
lista_div <- function(v, clase = "aviso") lapply(v, function(m) div(class = clase, m))
selector_tabla_ui <- function(pref, consolidada = TRUE)
  tagList(selectInput(paste0(pref, "_seguro"), "Tipo de seguro", c("Autos", "Vida")),
          selectInput(paste0(pref, "_tabla"), "Tabla", tablas_de("Autos", consolidada)))
rango_defecto <- function(d) {
  f <- c(d$Polizas_Autos$inicio_vigencia, d$Polizas_Vida$inicio_vigencia)
  c(if (length(f)) min(f) else Sys.Date() - 365, Sys.Date())
}
ui_datos <- tagList(
  cabecera("Administración de datos", "Consulte, agregue, modifique, elimine, importe y exporte los registros de las cuatro tablas. Los cambios se guardan automáticamente en archivos RDS."),
  fluidRow(
    box(width = 3, title = "Tabla", status = "primary", solidHeader = TRUE,
        selector_tabla_ui("dat", FALSE),
        uiOutput("dat_cols_ui"),
        uiOutput("dat_info"), hr(),
        downloadButton("dat_pdf", "Reporte PDF", class = "btn-primary btn-block")),
    box(width = 9, title = "Registros", status = "primary", solidHeader = TRUE,
        tabsetPanel(
          tabPanel("Consultar", br(), DTOutput("dat_dt")),
          tabPanel("Agregar / modificar / eliminar", br(),
                   div(class = "nota", "Para modificar o eliminar, seleccione primero una fila en la pestaña «Consultar». Para agregar, capture los campos y pulse «Agregar» o «Cobrar y emitir con CoDi» (el identificador se genera automáticamente)."),
                   uiOutput("dat_form"), br(),
                   checkboxInput("dat_modo_demo_codi", "Modo Demo Hackatón: cobrar $0.01 MXN en lugar de prima_neta", value = TRUE),
                   actionButton("dat_agregar", "Agregar registro", icon = icon("plus"), class = "btn-primary"),
                   actionButton("dat_cobrar_codi", "Cobrar y emitir con CoDi", icon = icon("qrcode"), class = "btn-success"),
                   actionButton("dat_modificar", "Modificar seleccionado", icon = icon("pen")),
                   actionButton("dat_eliminar", "Eliminar seleccionado", icon = icon("trash"))),
          tabPanel("Importar / exportar", br(),
                   fluidRow(
                     column(5, h4("Importar CSV"),
                            fileInput("dat_archivo", "Archivo CSV (con encabezados)", accept = c(".csv", "text/csv")),
                            radioButtons("dat_sep", "Separador", c("Coma (,)" = ",", "Punto y coma (;)" = ";"), inline = TRUE),
                            actionButton("dat_importar", "Importar registros válidos", icon = icon("upload"), class = "btn-primary"),
                            p(class = "descripcion", style = "margin-top:10px", "Se valida cada fila; las inválidas se rechazan y se listan con su motivo. Importe primero las pólizas y después los siniestros/reclamaciones."),
                            downloadButton("dat_plantilla", "Descargar plantilla CSV")),
                     column(7, h4("Exportar"),
                            checkboxInput("dat_csv_deriv", "Incluir variables derivadas (edad, antigüedad, etc.)", FALSE),
                            downloadButton("dat_csv", "Descargar tabla en CSV", class = "btn-primary"),
                            hr(), h4("Filas rechazadas en la última importación"), DTOutput("dat_rechazos"),
                            hr(), h4("Mantenimiento"),
                            actionButton("dat_demo", "Restablecer datos de demostración"),
                            actionButton("dat_vaciar", "Vaciar las 4 tablas"))))))),
  manual(tags$ol(
    tags$li("Elija el tipo de seguro y la tabla. Use los filtros de cada columna para buscar."),
    tags$li("Agregar / Cobrar con CoDi: capture los campos y pulse «Cobrar y emitir con CoDi» para generar el cobro en pey y emitir la póliza al recibir confirmación bancaria."),
    tags$li("Modificar/Eliminar: seleccione una fila en «Consultar». No se puede eliminar una póliza con siniestros o reclamaciones."),
    tags$li("Importar: CSV con los mismos nombres de columna (el id es opcional). Fechas AAAA-MM-DD o DD/MM/AAAA; es_fumador: TRUE/FALSE o Sí/No."),
    tags$li("Vigencia = [inicio, fin). Si una póliza se cancela, fin_vigencia es la fecha de cancelación."),
    tags$li("Los datos de demostración son simulados: use «Vaciar las 4 tablas» para empezar con datos reales."))))

ui_viz <- tagList(
  cabecera("Visualización de datos", "Explore cualquier tabla con histogramas, barras, dispersión, líneas y cajas. Los gráficos son interactivos y se pueden descargar."),
  fluidRow(
    box(width = 3, title = "Controles", status = "primary", solidHeader = TRUE,
        selector_tabla_ui("viz"),
        selectInput("viz_tipo", "Tipo de gráfica", c("Histograma", "Barras", "Dispersión", "Líneas", "Cajas y bigotes")),
        uiOutput("viz_vars_ui"),
        selectInput("viz_color", "Color principal", PALETA, selected = AZUL[["medio"]]),
        selectInput("viz_color_ref", "Color de líneas de referencia", PALETA, selected = "#d64545"),
        checkboxGroupInput("viz_refs", "Líneas de referencia", c("Media", "Mediana"), selected = c("Media", "Mediana"), inline = TRUE),
        checkboxInput("viz_normal", "Curva normal ajustada (histograma)", TRUE),
        checkboxInput("viz_tendencia", "Recta de tendencia (dispersión)", FALSE),
        sliderInput("viz_bins", "Número de intervalos (histograma)", 5, 80, 30),
        textInput("viz_titulo", "Título (opcional)"), textInput("viz_xlab", "Etiqueta X (opcional)"), textInput("viz_ylab", "Etiqueta Y (opcional)")),
    box(width = 9, title = "Gráfica", status = "primary", solidHeader = TRUE,
        plotlyOutput("viz_plot", height = "520px"), br(),
        downloadButton("viz_png", "Descargar PNG"), downloadButton("viz_csv", "Datos de la gráfica (CSV)"),
        downloadButton("viz_pdf", "Reporte PDF", class = "btn-primary"))),
  manual(tags$ol(
    tags$li("Elija seguro, tabla, tipo de gráfica y variables. Las tablas «Consolidado» unen pólizas con sus siniestros/reclamaciones."),
    tags$li("Histograma: requiere variable numérica; puede superponer la curva normal con la media y desviación muestrales."),
    tags$li("Barras/Líneas: Y puede ser un conteo o una agregación (suma, media, mediana). Las fechas pueden agruparse por mes o año."),
    tags$li("Las líneas de media y mediana se calculan sobre los datos graficados. Use los botones para descargar el PNG o los datos."))))

ui_est <- tagList(
  cabecera("Análisis estadístico", "Estadística descriptiva, correlación y regresión lineal simple sobre las variables de cualquier tabla."),
  fluidRow(
    box(width = 3, title = "Datos", status = "primary", solidHeader = TRUE,
        selector_tabla_ui("est"), downloadButton("est_pdf", "Reporte PDF", class = "btn-primary btn-block")),
    box(width = 9, title = "Análisis", status = "primary", solidHeader = TRUE,
        tabsetPanel(
          tabPanel("Descriptiva", br(),
                   fluidRow(column(4, uiOutput("est_desc_ui")), column(8, plotlyOutput("est_desc_hist", height = "300px"))),
                   fluidRow(column(6, h4("Medidas de resumen"), DTOutput("est_desc_med")),
                            column(6, h4("Cuartiles, deciles y percentiles"), DTOutput("est_desc_pos"))),
                   uiOutput("est_desc_nota"), h4("Resumen de todas las variables numéricas"), DTOutput("est_desc_todas")),
          tabPanel("Correlación", br(),
                   fluidRow(column(4, uiOutput("est_cor_ui")), column(8, uiOutput("est_cor_res"))),
                   plotlyOutput("est_cor_plot", height = "420px"), br(), downloadButton("est_cor_png", "Descargar PNG")),
          tabPanel("Regresión lineal", br(),
                   fluidRow(column(4, uiOutput("est_reg_ui")), column(8, uiOutput("est_reg_res"))),
                   fluidRow(column(6, h4("Coeficientes"), DTOutput("est_reg_coef")), column(6, h4("Resumen del modelo"), DTOutput("est_reg_resumen"))),
                   h4("Datos y recta ajustada"), plotlyOutput("est_reg_plot", height = "400px"), downloadButton("est_reg_png", "Descargar PNG"),
                   h4("Diagnóstico de residuos"),
                   fluidRow(column(4, plotlyOutput("est_reg_r1", height = "300px")), column(4, plotlyOutput("est_reg_r2", height = "300px")),
                            column(4, plotlyOutput("est_reg_r3", height = "300px"))),
                   uiOutput("est_reg_diag"))))),
  manual(tags$ol(
    tags$li("Descriptiva: moda, varianza muestral (n-1), cuartiles/deciles/percentiles con el método tipo 7 de R. Si no hay valores repetidos, la moda se estima por densidad kernel."),
    tags$li("Correlación: Pearson (lineal) o Spearman (por rangos). Se muestran coeficiente, p-valor, IC 95 % (Pearson) e interpretación."),
    tags$li("Regresión: Y = b0 + b1·X por mínimos cuadrados. Se verifican mínimo de datos, variación y valores distintos. Revise los residuos: deben verse sin patrón y aproximadamente normales."))))

ui_dist <- tagList(
  cabecera("Distribuciones de probabilidad", "Calcule probabilidades y cuantiles, y visualice la función de probabilidad/densidad y la acumulada, con las parametrizaciones de R."),
  fluidRow(
    box(width = 3, title = "Distribución", status = "primary", solidHeader = TRUE,
        selectInput("dist_sel", "Distribución", setNames(names(DISTS), vapply(DISTS, function(z) z$nombre, ""))),
        uiOutput("dist_par_ui"),
        selectInput("dist_calc", "Cálculo", c("P(X = x)" = "igual", "P(X ≤ x)" = "le", "P(X < x)" = "lt", "P(X ≥ x)" = "ge",
                                              "P(X > x)" = "gt", "P(a ≤ X ≤ b)" = "int", "Cuantil (dada p)" = "q"), selected = "le"),
        uiOutput("dist_calc_ui"),
        selectInput("dist_color", "Color", PALETA, selected = AZUL[["medio"]]),
        downloadButton("dist_pdf", "Reporte PDF", class = "btn-primary btn-block")),
    box(width = 9, title = "Resultados", status = "primary", solidHeader = TRUE,
        tabsetPanel(
          tabPanel("Cálculo y gráficas", br(), uiOutput("dist_resultado"),
                   plotlyOutput("dist_pdf_plot", height = "330px"), downloadButton("dist_png1", "PNG (f. de probabilidad/densidad)"),
                   plotlyOutput("dist_cdf_plot", height = "330px"), downloadButton("dist_png2", "PNG (acumulada)")),
          tabPanel("Tabla de valores", br(), DTOutput("dist_tabla")),
          tabPanel("Teoría y aplicaciones", br(), uiOutput("dist_teoria"))))),
  manual(tags$ol(
    tags$li("Elija la distribución y modifique sus parámetros (se validan automáticamente)."),
    tags$li("Seleccione el cálculo: probabilidad puntual (discretas) o densidad (continuas), acumulada, cola superior, intervalo o cuantil."),
    tags$li("La zona sombreada del gráfico corresponde al evento calculado. Convenciones de R: Geométrica cuenta fracasos antes del éxito; Gamma usa tasa (rate); Weibull usa forma y escala; Normal usa σ."))))

ui_act <- tagList(
  cabecera("Análisis actuarial y modelos predictivos", "Indicadores de cartera (frecuencia, severidad, prima pura, siniestralidad, mortalidad), comparación de periodos, tendencias, pronósticos y modelos lineales generalizados."),
  fluidRow(column(12, downloadButton("act_pdf", "Reporte PDF de esta sección", class = "btn-primary"))), br(),
  tabsetPanel(id = "act_tabs",
              tabPanel("Seguro de automóviles", br(),
                       fluidRow(
                         column(3, dateRangeInput("act_a_per", "Periodo de análisis", start = Sys.Date() - 730, end = Sys.Date(), format = "yyyy-mm-dd", language = "es"),
                                actionButton("act_a_reset", "Todo el historial", class = "btn-sm"), br(), br(),
                                selectInput("act_a_base", "Base del costo de siniestros", c("Monto pagado" = "monto_pagado", "Monto reclamado" = "monto_reclamado")),
                                selectInput("act_a_seg", "Segmentar por", c("Sin segmentar" = "ninguno", "Sexo del conductor" = "sexo_conductor", "Grupo de edad" = "grupo_edad",
                                                                            "Antigüedad del vehículo" = "grupo_antig", "Estatus" = "estatus"))),
                         column(9, uiOutput("act_a_kpi"), uiOutput("act_a_av"))),
                       fluidRow(column(6, h4("Indicadores de la cartera"), DTOutput("act_a_tab")),
                                column(6, h4("Indicadores por segmento"), DTOutput("act_a_seg_tab"))),
                       uiOutput("act_a_hall"), plotlyOutput("act_a_plot", height = "380px"), downloadButton("act_a_png", "Descargar PNG")),
              tabPanel("Seguro de vida", br(),
                       fluidRow(
                         column(3, dateRangeInput("act_v_per", "Periodo de análisis", start = Sys.Date() - 1825, end = Sys.Date(), format = "yyyy-mm-dd", language = "es"),
                                actionButton("act_v_reset", "Todo el historial", class = "btn-sm"), br(), br(),
                                selectInput("act_v_seg", "Mortalidad observada por", c("Sin segmentar" = "ninguno", "Sexo" = "sexo_g", "Condición de fumador" = "fumador", "Edad alcanzada (grupos de 5 años)" = "edad"))),
                         column(9, uiOutput("act_v_kpi"), uiOutput("act_v_av"))),
                       fluidRow(column(6, h4("Indicadores de la cartera"), DTOutput("act_v_tab")),
                                column(6, h4("Mortalidad observada por grupo"), DTOutput("act_v_seg_tab"))),
                       plotlyOutput("act_v_plot", height = "380px"), downloadButton("act_v_png", "Descargar PNG")),
              tabPanel("Comparación de periodos", br(),
                       fluidRow(
                         column(3, radioButtons("act_c_seg", "Seguro", c("Autos", "Vida"), inline = TRUE),
                                dateRangeInput("act_c_a", "Periodo A", start = as.Date(sprintf("%d-01-01", anio(Sys.Date()) - 2)), end = as.Date(sprintf("%d-12-31", anio(Sys.Date()) - 2)), format = "yyyy-mm-dd", language = "es"),
                                dateRangeInput("act_c_b", "Periodo B", start = as.Date(sprintf("%d-01-01", anio(Sys.Date()) - 1)), end = as.Date(sprintf("%d-12-31", anio(Sys.Date()) - 1)), format = "yyyy-mm-dd", language = "es"),
                                conditionalPanel(
                                  condition = "input.act_c_seg == 'Autos'",
                                  selectInput("act_c_base", "Base del costo (autos)", c("Monto pagado" = "monto_pagado", "Monto reclamado" = "monto_reclamado"))
                                )),
                         column(9, DTOutput("act_c_tab"), br(), plotlyOutput("act_c_plot", height = "380px"), downloadButton("act_c_png", "Descargar PNG"))),
                       uiOutput("act_c_av")),
              tabPanel("Tendencias y pronóstico", br(),
                       fluidRow(
                         column(3, radioButtons("act_t_seg", "Seguro", c("Autos", "Vida"), inline = TRUE), uiOutput("act_t_ind_ui"),
                                selectInput("act_t_gran", "Granularidad", c("Mensual" = "month", "Trimestral" = "quarter", "Anual" = "year"), selected = "quarter"),
                                dateRangeInput("act_t_per", "Periodo observado", start = Sys.Date() - 1825, end = Sys.Date(), format = "yyyy-mm-dd", language = "es"),
                                actionButton("act_t_reset", "Todo el historial", class = "btn-sm"), br(), br(),
                                selectInput("act_t_met", "Método", c("Tendencia lineal" = "lm", "Suavizamiento exponencial (Holt)" = "holt", "Holt-Winters estacional" = "hw")),
                                sliderInput("act_t_h", "Periodos a pronosticar", 1, 12, 4, step = 1),
                                checkboxInput("act_t_comp", "Excluir periodos incompletos", TRUE)),
                         column(9, uiOutput("act_t_av"), plotlyOutput("act_t_plot", height = "400px"), downloadButton("act_t_png", "Descargar PNG"),
                                h4("Hallazgos"), uiOutput("act_t_hall"), fluidRow(column(6, h4("Serie observada"), DTOutput("act_t_tab")), column(6, h4("Pronóstico y métricas"), DTOutput("act_t_pron"), DTOutput("act_t_met_tab"))))) ),
              tabPanel("Modelos lineales generalizados", br(),
                       fluidRow(
                         column(3, selectInput("act_m_tipo", "Modelo", c("Frecuencia — Poisson (offset log exposición)" = "poisson", "Frecuencia — Quasi-Poisson" = "quasipoisson", "Severidad — Gamma (enlace log)" = "gamma")),
                                dateRangeInput("act_m_per", "Periodo de datos", start = Sys.Date() - 1460, end = Sys.Date(), format = "yyyy-mm-dd", language = "es"),
                                selectInput("act_m_base", "Costo (solo severidad)", c("Monto pagado" = "monto_pagado", "Monto reclamado" = "monto_reclamado")),
                                checkboxGroupInput("act_m_pred", "Variables explicativas", PRED_AUTOS, selected = c("sexo_conductor", "edad_inicio", "antiguedad_veh")),
                                actionButton("act_m_ajustar", "Ajustar modelo", icon = icon("play"), class = "btn-primary")),
                         column(9, uiOutput("act_m_av"), uiOutput("act_m_formula"), fluidRow(column(6, h4("Coeficientes"), DTOutput("act_m_coef")),
                                                                                             column(6, h4("Ajuste y métricas"), DTOutput("act_m_res"), DTOutput("act_m_met"))),
                                fluidRow(column(6, plotlyOutput("act_m_g1", height = "340px")), column(6, plotlyOutput("act_m_g2", height = "340px"))),
                                uiOutput("act_m_int"))))),
  manual(tags$ol(
    tags$li("Frecuencia = siniestros / años-póliza; Severidad = costo total / siniestros; Prima pura = Frecuencia × Severidad (= costo / exposición); Siniestralidad = costo / prima devengada."),
    tags$li("Exposición = días de vigencia dentro del periodo / 365.25. Prima devengada = prima_neta × proporción de la vigencia transcurrida en el periodo (pro-rata)."),
    tags$li("Vida: tasa observada = fallecimientos / años-persona (por 1,000). La exposición termina al fallecer. Se reporta IC 95 % exacto de Poisson."),
    tags$li("Las advertencias indican datos insuficientes, crédibilidad limitada e IBNR. Los modelos solo se ajustan si hay datos suficientes."),
    tags$li("Los resultados son descriptivos/estadísticos: no son tarifas actuariales ni pronósticos garantizados.")))
)

ui <- dashboardPage(
  title = "Dashboard Actuarial",
  dashboardHeader(title = "Dashboard Actuarial"),
  dashboardSidebar(width = 270, sidebarMenu(id = "menu",
                                            menuItem("1. Administración de datos", tabName = "datos", icon = icon("database"), selected = TRUE),
                                            menuItem("2. Visualización de datos", tabName = "viz", icon = icon("chart-bar")),
                                            menuItem("3. Análisis estadístico", tabName = "est", icon = icon("calculator")),
                                            menuItem("4. Distribuciones de probabilidad", tabName = "dist", icon = icon("dice")),
                                            menuItem("5. Actuarial y modelos", tabName = "act", icon = icon("chart-line")))),
  dashboardBody(tags$head(tags$style(HTML(CSS))),
                tabItems(tabItem("datos", ui_datos), tabItem("viz", ui_viz), tabItem("est", ui_est), tabItem("dist", ui_dist), tabItem("act", ui_act)))
)
# =============================================================================
#  9. SERVIDOR
# =============================================================================
campo_ui <- function(tabla, col, valor, ids_padre) {
  def <- ESQUEMA[[tabla]][[col]]; t <- tipo_base(def); id <- paste0("f_", col)
  nulo <- is.null(valor) || (length(valor) == 1 && is.na(valor)); nac <- grepl("nacimiento", col)
  switch(t,
         id = div(class = "campo-id", strong(col), br(), if (nulo) em("(se genera automáticamente)") else valor),
         date = dateInput(id, col, value = if (nulo) (if (nac) as.Date("1990-01-01") else Sys.Date()) else valor, format = "yyyy-mm-dd", startview = if (nac) "decade" else "month", language = "es"),
         text = textInput(id, col, value = if (nulo) "" else valor),
         int = numericInput(id, col, value = if (nulo) NA else valor, step = 1),
         num = numericInput(id, col, value = if (nulo) NA else valor),
         lgl = selectInput(id, col, c("No" = "FALSE", "Sí" = "TRUE"), selected = if (nulo) "FALSE" else as.character(valor)),
         choice = selectInput(id, col, def, selected = if (nulo) def[1] else valor),
         ref = selectizeInput(id, col, choices = ids_padre, selected = if (nulo) NULL else valor))
}
leer_formulario <- function(tabla, input, id = NA_character_) {
  esq <- ESQUEMA[[tabla]]; clave <- CLAVE[[tabla]]
  vals <- lapply(names(esq), function(col) {
    if (col == clave) return(id)
    v <- input[[paste0("f_", col)]]
    if (is.null(v) || length(v) == 0) NA else v
  })
  names(vals) <- names(esq)
  coercionar(as.data.frame(vals, stringsAsFactors = FALSE), tabla)
}
dl_png <- function(prefijo, plot_fn) downloadHandler(
  filename = function() paste0(prefijo, "_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".png"),
  content = function(file) ggsave(file, plot = plot_fn(), device = "png", width = 10, height = 6, dpi = 150, bg = "white"))
dl_csv <- function(prefijo, df_fn) downloadHandler(
  filename = function() paste0(prefijo, "_", format(Sys.Date(), "%Y%m%d"), ".csv"),
  content = function(file) write.csv(df_fn(), file, row.names = FALSE, na = ""))
manejador_pdf <- function(prefijo, titulo, info_fn) downloadHandler(
  filename = function() paste0(prefijo, "_", format(Sys.Date(), "%Y%m%d"), ".pdf"),
  content = function(file) {
    id <- showNotification("Generando PDF…", duration = NULL, type = "message"); on.exit(removeNotification(id))
    tryCatch(generar_reporte_pdf(file, titulo, info_fn()), error = function(e) {
      showNotification(paste("No se pudo generar el PDF (¿LaTeX/tinytex instalado?):", conditionMessage(e)), type = "error", duration = 20); stop(e) })
  })
con_mensaje <- function(expr) tryCatch(expr, error = function(e) {
  if (inherits(e, "shiny.silent.error")) stop(e)
  validate(need(FALSE, conditionMessage(e))) })
NOM <- c(Grupo = "Grupo", polizas = "Pólizas", expo = "Exposición (años)", siniestros = "Siniestros", monto_reclamado = "Monto reclamado",
         monto_pagado = "Monto pagado", frecuencia = "Frecuencia", severidad = "Severidad", prima_pura = "Prima pura",
         prima_devengada = "Prima devengada", siniestralidad = "Siniestralidad", muertes = "Reclamaciones", monto_indemnizado = "Monto indemnizado",
         suma_asegurada = "Suma asegurada", tasa_mortalidad = "Tasa mortalidad (x1,000)", q_aprox = "q aprox. anual", edad_ini = "Edad inicial")
bonito <- function(df) { n <- names(df); names(df) <- ifelse(n %in% names(NOM), NOM[n], n); df }
dt_simple <- function(df, dec = 2, cols_dec = NULL, pageLength = 10) {
  w <- datatable(df, rownames = FALSE, options = list(dom = if (nrow(df) > pageLength) "tip" else "t", pageLength = pageLength, scrollX = TRUE, language = DT_ES))
  nums <- cols_dec %||% names(df)[vapply(df, is.numeric, logical(1))]
  if (length(nums)) w <- formatRound(w, nums, dec)
  w
}

server <- function(input, output, session) {
  ini <- cargar_tablas()
  rv <- reactiveValues(Polizas_Autos = ini$Polizas_Autos, Siniestros_Autos = ini$Siniestros_Autos,
                       Polizas_Vida = ini$Polizas_Vida, Reclamaciones_Vida = ini$Reclamaciones_Vida)
  D <- reactive(list(Polizas_Autos = rv$Polizas_Autos, Siniestros_Autos = rv$Siniestros_Autos,
                     Polizas_Vida = rv$Polizas_Vida, Reclamaciones_Vida = rv$Reclamaciones_Vida))
  guardar <- function(t) guardar_tabla(t, rv[[t]])
  enlazar <- function(pref, consol) observeEvent(input[[paste0(pref, "_seguro")]], {
    updateSelectInput(session, paste0(pref, "_tabla"), choices = tablas_de(input[[paste0(pref, "_seguro")]], consol)) })
  enlazar("dat", FALSE); enlazar("viz", TRUE); enlazar("est", TRUE)
  
  session$onFlushed(function() {                         # periodos por defecto = rango de los datos
    rd <- isolate(rango_defecto(D()))
    for (id in c("act_a_per", "act_v_per", "act_t_per", "act_m_per")) updateDateRangeInput(session, id, start = rd[1], end = rd[2])
  }, once = TRUE)
  observeEvent(input$act_a_reset, updateDateRangeInput(session, "act_a_per", start = rango_defecto(D())[1], end = Sys.Date()))
  observeEvent(input$act_v_reset, updateDateRangeInput(session, "act_v_per", start = rango_defecto(D())[1], end = Sys.Date()))
  observeEvent(input$act_t_reset, updateDateRangeInput(session, "act_t_per", start = rango_defecto(D())[1], end = Sys.Date()))
  
  # ---------------------------------------------------------------- 1. DATOS
  dat_tabla <- reactive({ req(input$dat_tabla); input$dat_tabla })
  dat_df <- reactive(D()[[dat_tabla()]])
  
  output$dat_cols_ui <- renderUI({
    cols <- names(dat_df())
    tagList(
      checkboxGroupInput("dat_cols", "Columnas visibles", choices = cols, selected = cols),
      actionLink("dat_cols_todas", "Marcar todas", icon = icon("check-square"))
    )
  })
  observeEvent(input$dat_cols_todas, {
    updateCheckboxGroupInput(session, "dat_cols", selected = names(dat_df()))
  })
  
  dat_df_vista <- reactive({
    df <- dat_df()
    cols <- intersect(input$dat_cols, names(df))
    validate(need(length(cols) > 0, "Seleccione al menos una columna en el panel izquierdo."))
    df[, cols, drop = FALSE]
  })
  
  output$dat_info <- renderUI({
    df <- dat_df(); tagList(hr(), kpi("Registros", format(nrow(df), big.mark = ",")),
                            p(class = "descripcion", style = "margin-top:8px", paste("Archivo:", ruta_rds(dat_tabla()))))
  })
  output$dat_dt <- renderDT(datatable(dat_df_vista(), selection = "single", filter = "top", rownames = FALSE,
                                      options = list(pageLength = 10, scrollX = TRUE, language = DT_ES)))
  output$dat_form <- renderUI({
    tabla <- dat_tabla(); df <- D()[[tabla]]; sel <- input$dat_dt_rows_selected
    fila <- if (length(sel) == 1 && sel <= nrow(df)) df[sel, , drop = FALSE] else NULL
    padre <- TABLA_PADRE[[tabla]]; ids_padre <- if (!is.null(padre)) D()[[padre]]$id_poliza else NULL
    div(class = "form-grid", lapply(names(ESQUEMA[[tabla]]), function(col) campo_ui(tabla, col, if (!is.null(fila)) fila[[col]] else NULL, ids_padre)))
  })
  notificar_err <- function(err) showNotification(HTML(paste0("<b>No se guardó:</b><br>", paste(htmltools::htmlEscape(err), collapse = "<br>"))), type = "error", duration = 12)
  
  observeEvent(input$dat_agregar, {
    tabla <- dat_tabla(); d <- D(); reg <- leer_formulario(tabla, input)
    reg[[CLAVE[[tabla]]]] <- siguiente_id(d[[tabla]], tabla)
    err <- validar_registro(tabla, reg, d, "nuevo")
    if (length(err)) return(notificar_err(err))
    rv[[tabla]] <- rbind(d[[tabla]], reg); guardar(tabla)
    showNotification(paste("Registro agregado:", reg[[CLAVE[[tabla]]]]), type = "message")
  })
  
  # ---- COBRO CODI Y EMISIÓN AUTOMÁTICA ----
  cobro_activo <- reactiveVal(NULL)
  vigilante_codi <- reactiveTimer(3000)
  
  extraer_texto_qr <- function(resp_json) {
    candidatos <- c(
      resp_json$qrString, resp_json$data$qrString,
      resp_json$qr, resp_json$qrCode, resp_json$qr_code, resp_json$brcode,
      resp_json$payload, resp_json$data$qr, resp_json$data$qrCode, resp_json$data$qr_code
    )
    candidatos <- candidatos[!vapply(candidatos, is.null, logical(1))]
    if (length(candidatos) > 0) as.character(candidatos[[1]]) else NULL
  }
  
  output$codi_qr_img <- renderPlot({
    act <- cobro_activo()
    req(act$qr_txt)
    par(mar = c(0, 0, 0, 0))
    plot(qrcode::qr_code(act$qr_txt))
  }, width = 280, height = 280)
  
  generar_numref_codi <- function(pagos = list()) {
    usados <- names(pagos)
    for (i in seq_len(50)) {
      ref <- as.character(sample(100000:9999999, 1))
      if (!ref %in% usados) return(ref)
    }
    substr(as.character(as.integer(Sys.time()) %% 10000000L), 1, 7)
  }
  
  observeEvent(input$dat_cobrar_codi, {
    tabla <- dat_tabla()
    if (!tabla %in% c("Polizas_Autos", "Polizas_Vida")) {
      return(showNotification("El cobro CoDi está habilitado para emisión en Polizas_Autos y Polizas_Vida.", type = "warning"))
    }
    d <- D()
    reg <- leer_formulario(tabla, input)
    reg[[CLAVE[[tabla]]]] <- siguiente_id(d[[tabla]], tabla)
    
    err <- validar_registro(tabla, reg, d, "nuevo")
    if (length(err)) return(notificar_err(err))
    
    monto_cobro     <- if (isTRUE(input$dat_modo_demo_codi)) 0.01 else as.numeric(reg$prima_neta)
    id_poliza_nuevo <- reg[[CLAVE[[tabla]]]]
    ref_cobro       <- generar_numref_codi(leer_pagos_codi())
    concepto        <- sprintf("Poliza %s", id_poliza_nuevo)
    
    not_id <- showNotification("Generando cobro CoDi en pey...", duration = NULL, type = "message")
    res_api <- tryCatch(
      crear_cobro_codi_pey(monto = monto_cobro, concepto = concepto, referencia = ref_cobro),
      error = function(e) e
    )
    removeNotification(not_id)
    
    aviso_api <- NULL
    qr_txt <- NULL
    
    if (inherits(res_api, "error")) {
      aviso_api <- conditionMessage(res_api)
      res_api <- list(modo = "respaldo_local", referencia = ref_cobro, monto = monto_cobro)
    } else {
      qr_txt <- extraer_texto_qr(res_api)
    }
    
    cobro_activo(list(
      tabla = tabla,
      reg = reg,
      id_poliza = id_poliza_nuevo,
      referencia = ref_cobro,
      monto = monto_cobro,
      resp = res_api,
      qr_txt = qr_txt,
      emitida = FALSE
    ))
    
    showModal(modalDialog(
      title = paste("Cobro CoDi — Póliza", id_poliza_nuevo),
      easyClose = FALSE,
      footer = tagList(
        actionButton("codi_simular_pago", "Simular confirmación (respaldo local)", class = "btn-sm btn-default"),
        actionButton("codi_cancelar", "Cancelar cobro", class = "btn-danger")
      ),
      p(strong("Póliza a emitir: "), code(id_poliza_nuevo)),
      p(strong("Monto a pagar: "), sprintf("$%.2f MXN", monto_cobro)),
      p(strong("Referencia numérica (numRef): "), code(ref_cobro)),
      if (!is.null(aviso_api)) {
        div(
          class = "aviso",
          strong("Aviso de API pey: "), aviso_api,
          br(),
          "Puedes confirmar el pago con el botón de abajo para emitir la póliza en la demo."
        )
      } else if (!is.null(qr_txt)) {
        tagList(
          p(strong("Escanea este QR con la app de tu banco:")),
          div(style = "display: flex; justify-content: center;",
              plotOutput("codi_qr_img", width = "280px", height = "280px"))
        )
      } else {
        tagList(
          p("Respuesta recibida de la API pey:"),
          tags$pre(style = "font-size: 11px;", jsonlite::toJSON(res_api, auto_unbox = TRUE, pretty = TRUE))
        )
      },
      div(class = "nota", icon("spinner", class = "fa-spin"), " Esperando confirmación del pago...")
    ))
  })
  
  observeEvent(input$codi_cancelar, {
    cobro_activo(NULL)
    removeModal()
    showNotification("Cobro CoDi cancelado; la póliza no se guardó.", type = "warning")
  })
  
  observeEvent(input$codi_simular_pago, {
    act <- cobro_activo()
    req(act)
    marcar_pago_codi(act$referencia)
  })
  
  observeEvent(vigilante_codi(), {
    act <- cobro_activo()
    if (is.null(act) || isTRUE(act$emitida)) return()
    
    if (esta_pagado_codi(act$referencia)) {
      act$emitida <- TRUE
      cobro_activo(act)
      removeModal()
      
      tabla <- act$tabla
      rv[[tabla]] <- rbind(rv[[tabla]], act$reg)
      guardar(tabla)
      cobro_activo(NULL)
      
      showNotification(
        sprintf("¡Pago CoDi confirmado! Póliza %s (ref. %s) emitida y guardada en %s.", act$id_poliza, act$referencia, tabla),
        type = "message",
        duration = 10
      )
    }
  })
  
  observeEvent(input$dat_modificar, {
    tabla <- dat_tabla(); d <- D(); df <- d[[tabla]]; sel <- input$dat_dt_rows_selected
    if (length(sel) != 1 || sel > nrow(df)) return(showNotification("Seleccione una fila en la pestaña «Consultar».", type = "warning"))
    clave <- CLAVE[[tabla]]; id <- df[[clave]][sel]
    reg <- leer_formulario(tabla, input, id); err <- validar_registro(tabla, reg, d, "editar")
    if (length(err)) return(notificar_err(err))
    for (cl in names(reg)) df[[cl]][sel] <- reg[[cl]]
    rv[[tabla]] <- df; guardar(tabla); showNotification(paste("Registro modificado:", id), type = "message")
  })
  
  pendiente <- reactiveVal(NULL)
  confirmar <- function(texto, accion) {
    pendiente(accion)
    showModal(modalDialog(title = "Confirmar acción", texto, easyClose = TRUE,
                          footer = tagList(modalButton("Cancelar"), actionButton("confirmar_ok", "Confirmar", class = "btn-primary"))))
  }
  observeEvent(input$dat_eliminar, {
    tabla <- dat_tabla(); df <- D()[[tabla]]; sel <- input$dat_dt_rows_selected
    if (length(sel) != 1 || sel > nrow(df)) return(showNotification("Seleccione una fila en la pestaña «Consultar».", type = "warning"))
    id <- df[[CLAVE[[tabla]]]][sel]
    confirmar(paste("¿Eliminar el registro", id, "de", tabla, "?"), list(tipo = "eliminar", tabla = tabla, id = id))
  })
  observeEvent(input$dat_demo, confirmar("Se reemplazarán las 4 tablas por datos de demostración simulados. ¿Continuar?", list(tipo = "demo")))
  observeEvent(input$dat_vaciar, confirmar("Se borrarán TODOS los registros de las 4 tablas. ¿Continuar?", list(tipo = "vaciar")))
  observeEvent(input$confirmar_ok, {
    a <- pendiente(); removeModal(); req(a); pendiente(NULL)
    if (a$tipo == "eliminar") {
      err <- validar_eliminacion(a$tabla, a$id, D())
      if (length(err)) return(showNotification(err, type = "error", duration = 10))
      df <- rv[[a$tabla]]; rv[[a$tabla]] <- df[df[[CLAVE[[a$tabla]]]] != a$id, , drop = FALSE]
      guardar(a$tabla); showNotification(paste("Eliminado:", a$id), type = "message")
    } else {
      nd <- if (a$tipo == "demo") generar_demo() else setNames(lapply(TABLAS, crear_vacia), TABLAS)
      for (t in TABLAS) { rv[[t]] <- nd[[t]]; guardar(t) }
      showNotification(if (a$tipo == "demo") "Datos de demostración restablecidos." else "Tablas vaciadas.", type = "message")
    }
  })
  rechazos <- reactiveVal(NULL)
  observeEvent(input$dat_importar, {
    req(input$dat_archivo); tabla <- dat_tabla()
    raw <- tryCatch(read.csv(input$dat_archivo$datapath, sep = input$dat_sep, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM",
                             check.names = FALSE, na.strings = c("", "NA")), error = function(e) e)
    if (inherits(raw, "error")) return(showNotification(paste("No se pudo leer el CSV:", conditionMessage(raw)), type = "error"))
    r <- tryCatch(importar_csv(tabla, raw, D()), error = function(e) e)
    if (inherits(r, "error")) return(showNotification(conditionMessage(r), type = "error", duration = 12))
    rv[[tabla]] <- r$datos; guardar(tabla); rechazos(r$rechazos)
    showNotification(sprintf("Importación: %d registros agregados, %d rechazados.", r$n_ok, nrow(r$rechazos)), type = if (nrow(r$rechazos)) "warning" else "message", duration = 10)
  })
  output$dat_rechazos <- renderDT(dt_simple(rechazos() %||% data.frame(fila_csv = integer(0), id = character(0), motivo = character(0)), pageLength = 5))
  output$dat_plantilla <- downloadHandler(filename = function() paste0("plantilla_", dat_tabla(), ".csv"),
                                          content = function(file) write.csv(crear_vacia(dat_tabla()), file, row.names = FALSE))
  output$dat_csv <- downloadHandler(filename = function() paste0(dat_tabla(), "_", format(Sys.Date(), "%Y%m%d"), ".csv"),
                                    content = function(file) write.csv(if (isTRUE(input$dat_csv_deriv)) con_derivadas(dat_tabla(), D()) else dat_df_vista(), file, row.names = FALSE, na = ""))
  rep_datos <- reactive({
    df <- dat_df_vista(); t <- dat_tabla(); res <- resumen_todas(con_derivadas(t, D()))
    faltantes <- sum(is.na(df))
    list(datos = c(paste0("Tabla: ", t, " (archivo RDS: ", ruta_rds(t), ")."), paste0("Número de registros: ", nrow(df), ". Número de columnas mostradas: ", ncol(df), ".")),
         procedimiento = c("Lectura de la tabla almacenada como Data Frame en RDS.", "Filtrado de columnas visibles seleccionadas por el usuario.", "Cálculo de variables derivadas (edad, antigüedad, exposición) sin almacenarlas.", "Resumen descriptivo de las variables numéricas y vista previa de los registros."),
         resultados = c(if (nrow(res)) list(it_tab("Resumen de variables numéricas (incluye derivadas)", res)), list(it_tab("Vista previa de los registros", df))),
         interpretacion = c(paste0("La tabla contiene ", nrow(df), " registros y ", faltantes, " valores faltantes en las columnas mostradas."), "Los datos fueron validados al capturarse o importarse (tipos, rangos, fechas, duplicados y relaciones póliza-siniestro/reclamación)."))
  })
  output$dat_pdf <- manejador_pdf("reporte_datos", "Reporte de administración de datos", rep_datos)
  
  # ---------------------------------------------------------- 2. VISUALIZACIÓN
  viz_df <- reactive({ req(input$viz_tabla); tabla_analisis(input$viz_tabla, D()) })
  output$viz_vars_ui <- renderUI({
    df <- viz_df(); tipo <- req(input$viz_tipo); nom <- setdiff(names(df), ID_COLS); nums <- setdiff(vars_num(df), ID_COLS)
    if (tipo == "Histograma") selectInput("viz_x", "Variable X (numérica)", nums)
    else if (tipo == "Cajas y bigotes") tagList(selectInput("viz_y", "Variable Y (numérica)", nums), selectInput("viz_x", "Agrupar por (X)", c("(Ninguno)", nom)))
    else if (tipo %in% c("Barras", "Líneas")) tagList(selectInput("viz_x", "Variable X", nom), selectInput("viz_y", "Variable Y", c("(Conteo)", nums)),
                                                      selectInput("viz_agreg", "Agregación de Y", c("Suma", "Media", "Mediana")),
                                                      selectInput("viz_agrup", "Agrupar fechas por", c("Mes", "Año", "Sin agrupar")))
    else tagList(selectInput("viz_x", "Variable X", c(nums, vars_fecha(df))), selectInput("viz_y", "Variable Y (numérica)", nums, selected = nums[min(2, length(nums))]))
  })
  viz_res <- reactive({
    df <- viz_df(); tipo <- req(input$viz_tipo)
    req(input$viz_x %in% c(names(df), "(Ninguno)"))
    if (tipo %in% c("Dispersión", "Cajas y bigotes")) req(input$viz_y %in% names(df))
    if (tipo %in% c("Barras", "Líneas")) req(input$viz_y %in% c("(Conteo)", names(df)))
    o <- list(color = input$viz_color, color_ref = input$viz_color_ref, titulo = input$viz_titulo, xlab = input$viz_xlab, ylab = input$viz_ylab,
              bins = input$viz_bins, refs = input$viz_refs %||% character(0), normal = isTRUE(input$viz_normal), tendencia = isTRUE(input$viz_tendencia),
              agrup = input$viz_agrup, agreg = input$viz_agreg)
    con_mensaje(grafica_generica(df, tipo, input$viz_x, input$viz_y, o))
  })
  viz_plot <- reactive(viz_res()$plot)
  output$viz_plot <- renderPlotly(ggplotly(viz_plot()))
  output$viz_png <- dl_png("grafica", viz_plot)
  output$viz_csv <- dl_csv("datos_grafica", function() viz_res()$datos)
  rep_viz <- reactive({
    r <- viz_res()
    list(datos = c(paste("Tabla:", input$viz_tabla, "(", nrow(viz_df()), "registros )."), paste("Tipo de gráfica:", input$viz_tipo, "| X:", input$viz_x %||% "—", "| Y:", input$viz_y %||% "—")),
         procedimiento = c("Selección de variables y tipo de gráfica.", "Agregación de datos cuando aplica (suma/media/mediana/conteo).", "Líneas de referencia de media y mediana; curva normal ajustada en histogramas si se solicitó."),
         resultados = list(it_graf("Gráfica", r$plot), it_tab("Datos graficados", as.data.frame(lapply(r$datos, function(z) if (is.factor(z)) as.character(z) else z)))),
         interpretacion = c("La gráfica resume la distribución o relación de las variables seleccionadas.", "Las líneas de referencia permiten ubicar el centro de los datos; la curva normal ayuda a evaluar visualmente la normalidad."))
  })
  output$viz_pdf <- manejador_pdf("reporte_visualizacion", "Reporte de visualización de datos", rep_viz)
  
  # ------------------------------------------------------ 3. ANÁLISIS ESTADÍSTICO
  est_df <- reactive({ req(input$est_tabla); tabla_analisis(input$est_tabla, D()) })
  est_nums <- reactive(setdiff(vars_num(est_df()), ID_COLS))
  output$est_desc_ui <- renderUI(tagList(selectInput("est_var", "Variable numérica", est_nums()),
                                         textInput("est_perc", "Percentiles (separados por coma)", "1, 5, 95, 99")))
  output$est_cor_ui <- renderUI({ n <- est_nums(); tagList(selectInput("est_cx", "Variable X", n), selectInput("est_cy", "Variable Y", n, selected = n[min(2, length(n))]),
                                                           selectInput("est_cmet", "Método", c("Pearson" = "pearson", "Spearman" = "spearman"))) })
  output$est_reg_ui <- renderUI({ n <- est_nums(); tagList(selectInput("est_ry", "Variable dependiente (Y)", n, selected = n[min(2, length(n))]), selectInput("est_rx", "Variable independiente (X)", n)) })
  res_desc <- reactive({
    df <- est_df(); v <- req(input$est_var); validate(need(v %in% names(df), "Seleccione una variable."))
    validate(need(sum(is.finite(df[[v]])) >= 2, "La variable necesita al menos 2 valores válidos."))
    r <- resumen_descriptivo(df[[v]], parse_percentiles(input$est_perc)); r$var <- v; r
  })
  output$est_desc_med <- renderDT(dt_simple(res_desc()$medidas, 4, "Valor", 15))
  output$est_desc_pos <- renderDT(dt_simple(res_desc()$posicion, 4, "Valor", 15))
  output$est_desc_nota <- renderUI(if (!res_desc()$moda_repetida) div(class = "nota", "No hay valores repetidos: la moda se estimó como el máximo de la densidad kernel."))
  output$est_desc_todas <- renderDT(dt_simple(resumen_todas(est_df()), 2, pageLength = 8))
  est_hist <- reactive({ res_desc(); con_mensaje(grafica_generica(est_df(), "Histograma", input$est_var, NULL, list())$plot) })
  output$est_desc_hist <- renderPlotly(ggplotly(est_hist()))
  res_cor <- reactive({ df <- est_df(); req(input$est_cx, input$est_cy); con_mensaje(analizar_correlacion(df, input$est_cx, input$est_cy, input$est_cmet %||% "pearson")) })
  output$est_cor_res <- renderUI({
    r <- res_cor()
    tagList(fila_kpi(kpi("Coeficiente", sprintf("%.4f", r$r), if (r$metodo == "pearson") "Pearson" else "Spearman"), kpi("p-valor", formatC(r$p, format = "g", digits = 3)), kpi("n", r$n),
                     if (!is.null(r$ic)) kpi("IC 95 %", sprintf("[%.3f, %.3f]", r$ic[1], r$ic[2]))),
            div(class = "nota", r$interpretacion), if (r$n < 30) div(class = "aviso", "Muestra pequeña (n < 30): el coeficiente es poco estable."))
  })
  est_cor_plot <- reactive({ res_cor(); con_mensaje(grafica_generica(est_df(), "Dispersión", input$est_cx, input$est_cy, list(tendencia = TRUE, refs = character(0)))$plot) })
  output$est_cor_plot <- renderPlotly(ggplotly(est_cor_plot()))
  output$est_cor_png <- dl_png("correlacion", est_cor_plot)
  res_reg <- reactive({ df <- est_df(); req(input$est_ry, input$est_rx); con_mensaje(ajustar_regresion(df, input$est_ry, input$est_rx)) })
  output$est_reg_res <- renderUI({
    r <- res_reg(); s <- r$resumen
    tagList(div(class = "nota", strong("Ecuación estimada: "), ecuacion_texto(r)),
            fila_kpi(kpi("R²", sprintf("%.4f", s$r.squared)), kpi("R² ajustado", sprintf("%.4f", s$adj.r.squared)), kpi("Error estándar residual", sprintf("%.4g", s$sigma)), kpi("n", r$n)))
  })
  output$est_reg_coef <- renderDT({
    r <- res_reg(); cf <- r$resumen$coefficients; ci <- confint(r$fit)
    df <- data.frame(Termino = c("Intercepto", r$x), Estimado = cf[, 1], Error_est = cf[, 2], t = cf[, 3], p_valor = cf[, 4], IC_inf = ci[, 1], IC_sup = ci[, 2], row.names = NULL)
    dt_simple(df, 5)
  })
  output$est_reg_resumen <- renderDT({
    r <- res_reg(); s <- r$resumen; f <- s$fstatistic
    dt_simple(data.frame(
      Medida = c("R²", "R² ajustado", "Error estándar residual", "Estadístico F",
                 "gl numerador", "gl denominador", "p-valor (F)", "Observaciones"),
      Valor = c(s$r.squared, s$adj.r.squared, s$sigma, f[[1]],
                f[[2]], f[[3]], pf(f[[1]], f[[2]], f[[3]], lower.tail = FALSE), r$n)
    ), 5, "Valor")
  })
  est_reg_plot <- reactive({
    r <- res_reg()
    ggplot(r$datos, aes(X, Y)) + geom_point(colour = AZUL[["medio"]], alpha = .55) + geom_smooth(method = "lm", formula = y ~ x, colour = "#d64545", fill = "#d64545", alpha = .15) +
      labs(title = paste("Regresión lineal:", r$y, "~", r$x), subtitle = ecuacion_texto(r), x = r$x, y = r$y) + tema_az()
  })
  output$est_reg_plot <- renderPlotly(ggplotly(est_reg_plot()))
  output$est_reg_png <- dl_png("regresion", est_reg_plot)
  res_graf <- reactive({
    r <- res_reg(); rd <- data.frame(ajustado = fitted(r$fit), residuo = resid(r$fit))
    list(ggplot(rd, aes(ajustado, residuo)) + geom_point(colour = AZUL[["medio"]], alpha = .5) + geom_hline(yintercept = 0, colour = "#d64545", linetype = "dashed") + labs(title = "Residuos vs. ajustados", x = "Ajustado", y = "Residuo") + tema_az(),
         ggplot(rd, aes(sample = residuo)) + stat_qq(colour = AZUL[["medio"]]) + stat_qq_line(colour = "#d64545") + labs(title = "Gráfico Q-Q normal", x = "Cuantiles teóricos", y = "Cuantiles de los residuos") + tema_az(),
         ggplot(rd, aes(residuo)) + geom_histogram(aes(y = after_stat(density)), bins = 25, fill = AZUL[["claro"]], colour = "white") + stat_function(fun = dnorm, args = list(mean = 0, sd = sd(rd$residuo)), colour = "#d64545") + labs(title = "Histograma de residuos", x = "Residuo", y = "Densidad") + tema_az())
  })
  output$est_reg_r1 <- renderPlotly(ggplotly(res_graf()[[1]])); output$est_reg_r2 <- renderPlotly(ggplotly(res_graf()[[2]])); output$est_reg_r3 <- renderPlotly(ggplotly(res_graf()[[3]]))
  diag_texto <- function(r) {
    s <- r$shapiro; a <- character(0)
    if (!is.null(s)) a <- c(a, sprintf("Prueba de Shapiro-Wilk sobre residuos: W = %.4f, p = %.4g. %s", s$statistic, s$p.value, if (s$p.value < 0.05) "Se rechaza normalidad al 5 %: los intervalos y p-valores deben interpretarse con cautela." else "No se rechaza normalidad al 5 %."))
    if (r$resumen$coefficients[2, 4] >= 0.05) a <- c(a, "El coeficiente de X no es significativo al 5 %: no hay evidencia de relación lineal.")
    c(a, sprintf("R² = %.3f: la variable X explica aproximadamente %.1f %% de la variabilidad de Y.", r$resumen$r.squared, 100 * r$resumen$r.squared))
  }
  output$est_reg_diag <- renderUI(lista_div(diag_texto(res_reg()), "nota"))
  rep_est <- reactive({
    it <- list(); inter <- character(0)
    d <- tryCatch(res_desc(), error = function(e) NULL)
    if (!is.null(d)) { it <- c(it, list(it_tab(paste("Estadística descriptiva:", d$var), d$medidas), it_tab("Cuartiles, deciles y percentiles", d$posicion)))
    inter <- c(inter, sprintf("Descriptiva de %s: media %.4g, mediana %.4g, desviación estándar %.4g.", d$var, d$medidas$Valor[2], d$medidas$Valor[3], d$medidas$Valor[6])) }
    cr <- tryCatch(res_cor(), error = function(e) NULL)
    if (!is.null(cr)) { it <- c(it, list(it_txt("Correlación", sprintf("%s: r = %.4f, p = %.4g, n = %d. %s", cr$metodo, cr$r, cr$p, cr$n, cr$interpretacion)), it_graf("Dispersión con recta", tryCatch(est_cor_plot(), error = function(e) ggplot()))))
    inter <- c(inter, cr$interpretacion) }
    rg <- tryCatch(res_reg(), error = function(e) NULL)
    if (!is.null(rg)) { it <- c(it, list(it_txt("Regresión lineal", c(paste("Ecuación:", ecuacion_texto(rg)), sprintf("R2 = %.4f; R2 ajustado = %.4f; n = %d.", rg$resumen$r.squared, rg$resumen$adj.r.squared, rg$n))), it_graf("Ajuste", est_reg_plot()), it_graf("Residuos vs. ajustados", res_graf()[[1]]), it_graf("Q-Q de residuos", res_graf()[[2]])))
    inter <- c(inter, diag_texto(rg)) }
    if (!length(it)) it <- list(it_txt("Sin resultados", "No hay selecciones válidas para generar resultados."))
    list(datos = c(paste("Tabla:", input$est_tabla, "(", nrow(est_df()), "registros )."), "Variables derivadas calculadas al momento del análisis."),
         procedimiento = c("Estadística descriptiva (cuantiles tipo 7).", "Correlación de Pearson/Spearman con prueba de hipótesis.", "Regresión lineal simple por mínimos cuadrados con diagnóstico de residuos."),
         resultados = it, interpretacion = if (length(inter)) inter else "Sin interpretación disponible.")
  })
  output$est_pdf <- manejador_pdf("reporte_estadistica", "Reporte de análisis estadístico", rep_est)
  
  # --------------------------------------------------------- 4. DISTRIBUCIONES
  output$dist_par_ui <- renderUI({
    Dd <- DISTS[[req(input$dist_sel)]]
    lapply(Dd$par, function(p) numericInput(paste0("dp_", p$id), p$label, value = p$value, min = p$min, max = p$max, step = p$step))
  })
  output$dist_calc_ui <- renderUI({
    switch(req(input$dist_calc),
           int = tagList(numericInput("dist_a", "a", 1), numericInput("dist_b", "b", 3)),
           q = numericInput("dist_u", "Probabilidad acumulada p", 0.95, min = 0, max = 1, step = 0.01),
           numericInput("dist_x", "x", 2))
  })
  dist_P <- reactive({
    k <- req(input$dist_sel); Dd <- DISTS[[k]]
    vals <- lapply(Dd$par, function(p) input[[paste0("dp_", p$id)]]); req(!any(vapply(vals, is.null, logical(1))))
    names(vals) <- vapply(Dd$par, function(p) p$id, ""); vals
  })
  dist_res <- reactive({
    k <- req(input$dist_sel); P <- dist_P(); calc <- req(input$dist_calc)
    con_mensaje(calcular_dist(k, P, calc, input$dist_x, input$dist_a, input$dist_b, input$dist_u))
  })
  dist_graf <- reactive({
    r <- dist_res(); graficar_dist(input$dist_sel, dist_P(), input$dist_calc, r, input$dist_color, AZUL[["oscuro"]])
  })
  output$dist_resultado <- renderUI({
    k <- input$dist_sel; r <- dist_res(); Dd <- DISTS[[k]]; P <- dist_P(); m <- Dd$media(P); v <- Dd$var(P)
    tagList(div(class = "resultado-dist", div(r$etiqueta), div(class = "valor", sprintf("%.6f", r$valor)),
                if (input$dist_calc != "q" && !(input$dist_calc == "igual" && Dd$tipo == "continua")) div(sprintf("= %.4f %%", 100 * r$valor)),
                if (input$dist_calc == "igual" && Dd$tipo == "continua") div(class = "descripcion", "En una distribución continua P(X = x) = 0; se muestra la densidad f(x).")),
            fila_kpi(kpi("Distribución", texto_param(k, P)), kpi("Media E[X]", sprintf("%.5g", m)), kpi("Varianza", sprintf("%.5g", v)), kpi("Desv. estándar", sprintf("%.5g", sqrt(v)))))
  })
  output$dist_pdf_plot <- renderPlotly(ggplotly(dist_graf()$pdf))
  output$dist_cdf_plot <- renderPlotly(ggplotly(dist_graf()$cdf))
  output$dist_png1 <- dl_png("distribucion_pdf", function() dist_graf()$pdf)
  output$dist_png2 <- dl_png("distribucion_cdf", function() dist_graf()$cdf)
  output$dist_tabla <- renderDT({
    t <- dist_graf()$tabla; validate(need(!is.null(t), "La tabla de valores aplica a distribuciones discretas. Para continuas use el cálculo de probabilidades y cuantiles."))
    dt_simple(t, 6, c("P(X = x)", "P(X ≤ x)"), 15)
  })
  teoria_ui <- function(k) { T <- DISTS[[k]]$teoria
  tagList(h3(DISTS[[k]]$nombre), h4("Definición"), p(T$def), h4("Parámetros"), p(T$par), h4("Fórmulas principales"), tags$pre(class = "formulas", T$form),
          h4("Características"), p(T$car), h4("Aplicaciones en seguros y Actuaría"), p(T$apl)) }
  output$dist_teoria <- renderUI(teoria_ui(req(input$dist_sel)))
  rep_dist <- reactive({
    k <- input$dist_sel; P <- dist_P(); r <- dist_res(); g <- dist_graf(); Dd <- DISTS[[k]]; T <- Dd$teoria
    list(datos = c(paste("Distribución:", texto_param(k, P)), paste("Cálculo solicitado:", r$etiqueta)),
         procedimiento = c("Validación de parámetros.", "Cálculo con las funciones d/p/q de R (parametrización nativa de R).", "Gráficas de la función de probabilidad/densidad y de la acumulada."),
         resultados = list(it_txt("Resultado", sprintf("%s = %.6f", r$etiqueta, r$valor)),
                           it_txt("Momentos teóricos", sprintf("E[X] = %.6g; Var(X) = %.6g; DE = %.6g", Dd$media(P), Dd$var(P), sqrt(Dd$var(P)))),
                           it_graf("Función de probabilidad / densidad", g$pdf), it_graf("Función de distribución acumulada", g$cdf),
                           it_txt("Definición", T$def), it_txt("Fórmulas", T$form)),
         interpretacion = c(sprintf("El valor calculado es %.6f.", r$valor), paste("Aplicación actuarial:", T$apl)))
  })
  output$dist_pdf <- manejador_pdf("reporte_distribucion", "Reporte de distribuciones de probabilidad", rep_dist)
  
  # ------------------------------------------------- 5. ACTUARIAL Y MODELOS
  # --- Autos
  autos_per <- reactive({ p <- req(input$act_a_per); validate(need(p[1] <= p[2], "El periodo es inválido.")); p })
  autos_b <- reactive({ p <- autos_per(); b <- base_autos(D(), p[1], p[2]); validate(need(!is.null(b), "No hay pólizas de automóviles registradas.")); b })
  autos_r <- reactive({ b <- autos_b(); resumen_autos(b, input$act_a_base %||% "monto_pagado") })
  output$act_a_kpi <- renderUI({
    r <- autos_r(); validate(need(!is.null(r), "No hay exposición en el periodo seleccionado."))
    e <- estado_autos(autos_b(), autos_per()[2]); ic <- if (r$expo > 0) poisson.test(r$siniestros, r$expo)$conf.int else c(NA, NA)
    fila_kpi(kpi("Pólizas con exposición", format(r$polizas, big.mark = ",")), kpi("Vigentes al corte", format(e[["Vigentes"]], big.mark = ","), sprintf("Terminadas %d · Canceladas %d", e[["Terminadas"]], e[["Canceladas"]])),
             kpi("Años-póliza", fmt(r$expo, 1)), kpi("Siniestros", format(r$siniestros, big.mark = ",")),
             kpi("Frecuencia", fmt(r$frecuencia, 4), sprintf("IC 95 %%: %s–%s", fmt(ic[1], 4), fmt(ic[2], 4))),
             kpi("Severidad", paste0("$", fmt(r$severidad, 0))), kpi("Prima pura", paste0("$", fmt(r$prima_pura, 0))),
             kpi("Siniestralidad", pct(r$siniestralidad)))
  })
  output$act_a_av <- renderUI({ r <- autos_r(); tagList(lista_div(avisos_autos(r)[!grepl("^Los datos no incluyen|^Estos indicadores", avisos_autos(r))]), lista_div(avisos_autos(r)[grepl("^Los datos no incluyen|^Estos indicadores", avisos_autos(r))], "nota")) })
  tabla_autos <- reactive({
    r <- autos_r(); validate(need(!is.null(r), "Sin datos.")); e <- estado_autos(autos_b(), autos_per()[2])
    data.frame(Indicador = c("Pólizas con exposición", "Vigentes al corte", "Terminadas al corte", "Canceladas al corte", "Años-póliza de exposición", "Número de siniestros", "Monto reclamado", "Monto pagado",
                             "Frecuencia", "Severidad", "Prima pura", "Prima devengada", "Siniestralidad"),
               Valor = c(fmt(r$polizas, 0), fmt(e[["Vigentes"]], 0), fmt(e[["Terminadas"]], 0), fmt(e[["Canceladas"]], 0), fmt(r$expo, 2), fmt(r$siniestros, 0), fmt(r$monto_reclamado), fmt(r$monto_pagado),
                         fmt(r$frecuencia, 4), fmt(r$severidad), fmt(r$prima_pura), fmt(r$prima_devengada), pct(r$siniestralidad, 2)),
               Definicion = c("Con al menos un día de vigencia en el periodo", "inicio ≤ corte < fin", "Fin de vigencia ≤ corte (no cancelada)", "Estatus Cancelada con fin ≤ corte", "Σ días expuestos / 365.25",
                              "Ocurridos en el periodo", "Suma de montos reclamados", "Suma de montos pagados", "Siniestros / años-póliza", "Costo / siniestros", "Frecuencia × Severidad = costo / exposición",
                              "Σ prima_neta × días expuestos / días de vigencia", "Costo / prima devengada"), stringsAsFactors = FALSE)
  })
  output$act_a_tab <- renderDT(dt_simple(tabla_autos(), pageLength = 15))
  seg_autos <- reactive({
    v <- req(input$act_a_seg); validate(need(v != "ninguno", "Seleccione una variable de segmentación para ver el detalle."))
    t <- por_grupo(autos_b(), v, function(b) resumen_autos(b, input$act_a_base %||% "monto_pagado")); validate(need(!is.null(t), "Sin datos en los segmentos.")); t
  })
  output$act_a_seg_tab <- renderDT(dt_simple(bonito(seg_autos()), 4, c("Exposición (años)", "Monto reclamado", "Monto pagado", "Frecuencia", "Severidad", "Prima pura", "Prima devengada", "Siniestralidad")))
  output$act_a_hall <- renderUI({ t <- tryCatch(seg_autos(), error = function(e) NULL); r <- autos_r(); if (is.null(t) || is.null(r)) return(NULL); lista_div(hallazgos_segmentos(t, r), "nota") })
  act_a_plot <- reactive({
    t <- seg_autos(); l <- do.call(rbind, lapply(c("frecuencia", "severidad", "siniestralidad"), function(i) data.frame(Grupo = t$Grupo, indicador = i, valor = t[[i]])))
    l$Grupo <- factor(l$Grupo, levels = unique(t$Grupo))
    ggplot(l, aes(Grupo, valor)) + geom_col(fill = AZUL[["medio"]]) + facet_wrap(~indicador, scales = "free_y") +
      labs(title = "Indicadores por segmento", x = NULL, y = NULL) + tema_az() + theme(axis.text.x = element_text(angle = 30, hjust = 1))
  })
  output$act_a_plot <- renderPlotly(ggplotly(act_a_plot())); output$act_a_png <- dl_png("autos_segmentos", act_a_plot)
  # --- Vida
  vida_per <- reactive({ p <- req(input$act_v_per); validate(need(p[1] <= p[2], "El periodo es inválido.")); p })
  vida_b <- reactive({ p <- vida_per(); b <- base_vida(D(), p[1], p[2]); validate(need(!is.null(b), "No hay pólizas de vida registradas.")); b })
  vida_r <- reactive(resumen_vida(vida_b()))
  output$act_v_kpi <- renderUI({
    r <- vida_r(); validate(need(!is.null(r), "No hay exposición en el periodo seleccionado.")); b <- vida_b(); p <- vida_per()
    ic <- poisson.test(r$muertes, r$expo)$conf.int * 1000; vig <- b[b$vigente, , drop = FALSE]
    fila_kpi(kpi("Pólizas con exposición", format(r$polizas, big.mark = ",")), kpi("Vigentes al corte", format(nrow(vig), big.mark = ",")),
             kpi("Suma asegurada vigente", paste0("$", fmt(sum(vig$suma_asegurada) / 1e6, 1), " M")), kpi("Edad media vigentes", fmt(mean(vig$edad_corte), 1), if (nrow(vig)) sprintf("mediana %s", fmt(median(vig$edad_corte), 0))),
             kpi("Reclamaciones", format(r$muertes, big.mark = ",")), kpi("Monto indemnizado", paste0("$", fmt(r$monto_indemnizado / 1e6, 2), " M")),
             kpi("Años-persona", fmt(r$expo, 1)), kpi("Tasa mortalidad (x1,000)", fmt(r$tasa_mortalidad, 3), sprintf("IC 95 %%: %s–%s", fmt(ic[1], 2), fmt(ic[2], 2))))
  })
  output$act_v_av <- renderUI({ a <- avisos_vida(vida_r()); k <- grepl("^La mortalidad|^La tasa", a); tagList(lista_div(a[!k]), lista_div(a[k], "nota")) })
  tabla_vida <- reactive({
    r <- vida_r(); validate(need(!is.null(r), "Sin datos.")); b <- vida_b(); vig <- b[b$vigente, , drop = FALSE]
    data.frame(Indicador = c("Pólizas con exposición", "Vigentes al corte", "Terminadas al corte", "Suma asegurada total (cartera expuesta)", "Suma asegurada promedio", "Reclamaciones por fallecimiento", "Monto indemnizado",
                             "Edad promedio (vigentes)", "Años-persona de exposición", "Tasa de mortalidad observada (x1,000)", "q aproximada anual = 1 - exp(-m)"),
               Valor = c(fmt(r$polizas, 0), fmt(nrow(vig), 0), fmt(sum(b$inicio_vigencia <= vida_per()[2]) - nrow(vig), 0), fmt(r$suma_asegurada), fmt(r$suma_asegurada / r$polizas), fmt(r$muertes, 0), fmt(r$monto_indemnizado),
                         fmt(mean(vig$edad_corte), 1), fmt(r$expo, 2), fmt(r$tasa_mortalidad, 3), fmt(r$q_aprox, 5)), stringsAsFactors = FALSE)
  })
  output$act_v_tab <- renderDT(dt_simple(tabla_vida(), pageLength = 15))
  seg_vida <- reactive({
    v <- req(input$act_v_seg); validate(need(v != "ninguno", "Seleccione una variable para ver la mortalidad por grupo."))
    p <- vida_per(); b <- vida_b()
    t <- if (v == "edad") mortalidad_edad(b, p[1], p[2]) else por_grupo(b, v, resumen_vida)
    validate(need(!is.null(t) && nrow(t) > 0, "Sin datos en los grupos."))
    t$tasa_ic_inf <- NA_real_; t$tasa_ic_sup <- NA_real_
    for (i in seq_len(nrow(t))) if (t$expo[i] > 0) { ic <- poisson.test(t$muertes[i], t$expo[i])$conf.int * 1000; t$tasa_ic_inf[i] <- ic[1]; t$tasa_ic_sup[i] <- ic[2] }
    t[, intersect(c("Grupo", "expo", "muertes", "tasa_mortalidad", "tasa_ic_inf", "tasa_ic_sup"), names(t))]
  })
  output$act_v_seg_tab <- renderDT(dt_simple(bonito(setNames(seg_vida(), sub("tasa_ic_inf", "IC inf (x1,000)", sub("tasa_ic_sup", "IC sup (x1,000)", names(seg_vida()))))), 3))
  act_v_plot <- reactive({
    t <- seg_vida(); t$Grupo <- factor(t$Grupo, levels = unique(t$Grupo))
    ggplot(t, aes(Grupo, tasa_mortalidad)) + geom_col(fill = AZUL[["medio"]]) + geom_errorbar(aes(ymin = tasa_ic_inf, ymax = tasa_ic_sup), width = .3, colour = AZUL[["oscuro"]]) +
      labs(title = "Tasa de mortalidad observada (por 1,000 años-persona) con IC 95 %", x = NULL, y = "Tasa x 1,000") + tema_az()
  })
  output$act_v_plot <- renderPlotly(ggplotly(act_v_plot())); output$act_v_png <- dl_png("vida_mortalidad", act_v_plot)
  # --- Comparación
  comp_res <- reactive({
    a <- req(input$act_c_a); b <- req(input$act_c_b); d <- D(); validate(need(a[1] <= a[2] && b[1] <= b[2], "Los periodos son inválidos."))
    f <- function(p) if (input$act_c_seg == "Autos") resumen_autos(base_autos(d, p[1], p[2]), input$act_c_base) else resumen_vida(base_vida(d, p[1], p[2]))
    ra <- f(a); rb <- f(b); validate(need(!is.null(ra) && !is.null(rb), "Alguno de los periodos no tiene exposición."))
    cmp <- data.frame(Indicador = unname(NOM[names(ra)]), A = as.numeric(ra[1, ]), B = as.numeric(rb[1, ]), stringsAsFactors = FALSE)
    cmp$Var_abs <- cmp$B - cmp$A; cmp$Var_rel <- ifelse(!is.na(cmp$A) & cmp$A != 0, cmp$Var_abs / cmp$A, NA); list(cmp = cmp, ra = ra, rb = rb, id = names(ra))
  })
  output$act_c_tab <- renderDT({ c <- comp_res()$cmp; names(c) <- c("Indicador", "Periodo A", "Periodo B", "Var. absoluta", "Var. relativa"); datatable(c, rownames = FALSE, options = list(dom = "t", pageLength = 15, language = DT_ES)) %>% formatRound(2:4, 4) %>% formatPercentage(5, 1) })
  output$act_c_av <- renderUI({ r <- comp_res(); a <- c(if (r$ra$expo < 50 || r$rb$expo < 50) "Algún periodo tiene exposición baja: las variaciones pueden ser ruido estadístico.",
                                                        if (input$act_c_seg == "Autos" && (r$ra$siniestros < 30 || r$rb$siniestros < 30)) "Algún periodo tiene menos de 30 siniestros: no concluya cambios de frecuencia o severidad.",
                                                        if (input$act_c_seg == "Vida" && (r$ra$muertes < 30 || r$rb$muertes < 30)) "Algún periodo tiene menos de 30 fallecimientos: la comparación de tasas es poco confiable.",
                                                        "Periodos recientes pueden estar incompletos (IBNR); compare periodos con madurez similar."); lista_div(a) })
  act_c_plot <- reactive({
    r <- comp_res(); ids <- if (input$act_c_seg == "Autos") c("frecuencia", "severidad", "prima_pura", "siniestralidad") else c("tasa_mortalidad", "muertes", "q_aprox")
    l <- do.call(rbind, lapply(ids, function(i) data.frame(indicador = NOM[[i]], periodo = c("A", "B"), valor = c(r$ra[[i]], r$rb[[i]]))))
    ggplot(l, aes(periodo, valor, fill = periodo)) + geom_col() + facet_wrap(~indicador, scales = "free_y") +
      scale_fill_manual(values = c(A = AZUL[["claro"]], B = AZUL[["oscuro"]]), guide = "none") + labs(title = "Comparación de indicadores entre periodos", x = NULL, y = NULL) + tema_az()
  })
  output$act_c_plot <- renderPlotly(ggplotly(act_c_plot())); output$act_c_png <- dl_png("comparacion_periodos", act_c_plot)
  # --- Tendencias
  IND_AUTOS <- c("Frecuencia" = "frecuencia", "Severidad" = "severidad", "Prima pura" = "prima_pura", "Siniestralidad" = "siniestralidad", "Número de siniestros" = "siniestros", "Monto pagado" = "monto_pagado")
  IND_VIDA <- c("Tasa de mortalidad (x1,000)" = "tasa_mortalidad", "Número de reclamaciones" = "muertes", "Monto indemnizado" = "monto_indemnizado", "Años-persona de exposición" = "expo")
  output$act_t_ind_ui <- renderUI(selectInput("act_t_ind", "Indicador", if (req(input$act_t_seg) == "Autos") IND_AUTOS else IND_VIDA))
  tend_res <- reactive({
    seg <- req(input$act_t_seg); ind <- req(input$act_t_ind); gran <- req(input$act_t_gran); per <- req(input$act_t_per); h <- input$act_t_h
    validate(need(per[1] < per[2], "El periodo observado es inválido."), need(ind %in% c(IND_AUTOS, IND_VIDA), "Seleccione un indicador."))
    s <- serie_indicadores(seg, D(), per[1], per[2], gran); validate(need(!is.null(s) && nrow(s) > 0, "No hay datos en el periodo seleccionado."))
    if (isTRUE(input$act_t_comp)) s <- s[s$completo, , drop = FALSE]
    validate(need(nrow(s) >= 6, sprintf("Solo hay %d periodos completos; se requieren al menos 6. Use una granularidad más fina o un periodo más largo.", nrow(s))), need(ind %in% names(s), "Indicador no disponible."))
    met <- input$act_t_met; frec <- if (gran == "month") 12 else if (gran == "quarter") 4 else 1
    validate(need(!(met == "hw" && gran == "year"), "Holt-Winters estacional no aplica a datos anuales."))
    y <- s[[ind]]; pr <- con_mensaje(pronosticar(y, h, met, frec))
    fechas_f <- seq(max(s$periodo), by = gran, length.out = h + 1)[-1]
    s$ajuste <- pr$ajuste; fut <- cbind(data.frame(periodo = fechas_f), pr$futuro[, c("fit", "lwr", "upr")])
    list(serie = s, ind = ind, fut = fut, pr = pr, y = y, met_err = metricas_error(y, pr$ajuste), gran = gran, ind_nombre = names(c(IND_AUTOS, IND_VIDA))[match(ind, c(IND_AUTOS, IND_VIDA))])
  })
  output$act_t_av <- renderUI({
    t <- tend_res(); n_s <- if (t$ind %in% c("frecuencia", "severidad", "siniestralidad", "prima_pura")) sum(t$serie$siniestros) else NA
    lista_div(c(sprintf("Método: %s", t$pr$desc), "El pronóstico es una extrapolación estadística: asume que el comportamiento pasado continúa y no es un resultado garantizado.",
                if (!is.na(n_s) && n_s < 100) "Pocos siniestros en la serie: las fluctuaciones pueden ser aleatorias.",
                if (t$ind %in% c("frecuencia", "severidad", "siniestralidad", "prima_pura", "siniestros", "monto_pagado") && isTRUE(input$act_t_comp) == FALSE) "Se incluyen periodos incompletos: los conteos y montos pueden estar subestimados."), "nota")
  })
  act_t_plot <- reactive({
    t <- tend_res(); s <- t$serie
    ggplot() + geom_ribbon(data = t$fut, aes(periodo, ymin = lwr, ymax = upr), fill = AZUL[["claro"]], alpha = .3) +
      geom_line(data = s, aes(periodo, .data[[t$ind]]), colour = AZUL[["oscuro"]], linewidth = 1) + geom_point(data = s, aes(periodo, .data[[t$ind]]), colour = AZUL[["oscuro"]]) +
      geom_line(data = s[!is.na(s$ajuste), ], aes(periodo, ajuste), colour = "#17a2b8", linetype = "dashed") +
      geom_line(data = t$fut, aes(periodo, fit), colour = "#d64545", linewidth = 1, linetype = "dotted") + geom_point(data = t$fut, aes(periodo, fit), colour = "#d64545") +
      labs(title = paste(t$ind_nombre, "— serie, ajuste y pronóstico"), subtitle = "Negro azul: observado · turquesa: ajuste · rojo: pronóstico con intervalo 95 %", x = NULL, y = t$ind_nombre) + tema_az()
  })
  output$act_t_plot <- renderPlotly(ggplotly(act_t_plot())); output$act_t_png <- dl_png("tendencia_pronostico", act_t_plot)
  hall_tend <- function(t) {
    s <- t$serie; y <- s[[t$ind]]; ok <- !is.na(y); h <- character(0)
    h <- c(h, sprintf("Máximo en %s (%s) y mínimo en %s (%s).", s$etiqueta[which.max(y)], fmt(max(y, na.rm = TRUE), 4), s$etiqueta[which.min(y)], fmt(min(y, na.rm = TRUE), 4)))
    if (sum(ok) >= 2) { v <- tail(y[ok], 2); if (v[1] != 0) h <- c(h, sprintf("Variación del último periodo frente al anterior: %s.", pct((v[2] - v[1]) / v[1])))}
    e <- t$pr$extra
    if (!is.null(e) && "p-valor pendiente" %in% names(e)) h <- c(h, sprintf("Tendencia lineal: pendiente %.4g por periodo (p = %.3g) → %s al 5 %%.", e[["Pendiente por periodo"]], e[["p-valor pendiente"]], if (e[["p-valor pendiente"]] < 0.05) "estadísticamente significativa" else "no significativa"))
    if (!is.null(e) && "Autocorrelación residual (lag 1)" %in% names(e) && !is.na(e[["Autocorrelación residual (lag 1)"]]) && abs(e[["Autocorrelación residual (lag 1)"]]) > 0.5) h <- c(h, "Los residuos presentan autocorrelación alta: los intervalos de predicción de la tendencia lineal pueden ser demasiado optimistas.")
    h
  }
  output$act_t_hall <- renderUI(lista_div(hall_tend(tend_res()), "nota"))
  output$act_t_tab <- renderDT({ s <- tend_res()$serie; dt_simple(bonito(s[, c("etiqueta", tend_res()$ind, "ajuste")]), 4, pageLength = 8) })
  output$act_t_pron <- renderDT({ f <- tend_res()$fut; f$periodo <- format(f$periodo); names(f) <- c("Periodo", "Pronóstico", "Límite inf. 95 %", "Límite sup. 95 %"); dt_simple(f, 4, pageLength = 6) })
  output$act_t_met_tab <- renderDT({ t <- tend_res(); m <- c(t$met_err, t$pr$extra); dt_simple(data.frame(Medida = names(m), Valor = as.numeric(m)), 4, "Valor", 10) })
  # --- Modelos GLM
  mod_res <- eventReactive(input$act_m_ajustar, {
    per <- req(input$act_m_per); validate(need(per[1] < per[2], "Periodo inválido."))
    con_mensaje(ajustar_glm_autos(D(), per[1], per[2], input$act_m_tipo, input$act_m_pred, input$act_m_base))
  })
  output$act_m_av <- renderUI({ m <- mod_res(); lista_div(c(m$avisos, "Modelo estadístico descriptivo: no constituye una tarifa. Las pruebas y coeficientes dependen de la calidad y cantidad de los datos."), "aviso") })
  output$act_m_formula <- renderUI({ m <- mod_res(); div(class = "nota", strong("Modelo: "), switch(m$tipo, poisson = "GLM Poisson, enlace log", quasipoisson = "GLM Quasi-Poisson, enlace log", gamma = "GLM Gamma, enlace log"), " · fórmula: ", code(m$formula), " · n = ", m$n) })
  output$act_m_coef <- renderDT(dt_simple(mod_res()$tabla, 4, pageLength = 15))
  output$act_m_res <- renderDT(dt_simple(mod_res()$resumen, 4, "Valor", 10))
  output$act_m_met <- renderDT(dt_simple(mod_res()$metricas, 4, c("Dentro_muestra", "Validacion_20pct"), 5))
  output$act_m_g1 <- renderPlotly(ggplotly(mod_res()$g1)); output$act_m_g2 <- renderPlotly(ggplotly(mod_res()$g2))
  output$act_m_int <- renderUI(div(class = "nota", strong("Interpretación: "), mod_res()$interpretacion))
  # --- Reporte de la sección
  rep_act <- reactive({
    it <- list(); inter <- character(0); datos <- character(0)
    ra <- tryCatch(autos_r(), error = function(e) NULL)
    if (!is.null(ra)) { p <- autos_per(); datos <- c(datos, sprintf("Autos: periodo %s a %s, costo base: %s.", p[1], p[2], input$act_a_base))
    it <- c(it, list(it_tab("Indicadores de automóviles", tabla_autos())))
    sa <- tryCatch(seg_autos(), error = function(e) NULL); if (!is.null(sa)) it <- c(it, list(it_tab("Indicadores de automóviles por segmento", bonito(sa)), it_graf("Indicadores por segmento", act_a_plot())))
    inter <- c(inter, avisos_autos(ra)) }
    rv_ <- tryCatch(vida_r(), error = function(e) NULL)
    if (!is.null(rv_)) { p <- vida_per(); datos <- c(datos, sprintf("Vida: periodo %s a %s.", p[1], p[2])); it <- c(it, list(it_tab("Indicadores de vida", tabla_vida())))
    sv <- tryCatch(seg_vida(), error = function(e) NULL); if (!is.null(sv)) it <- c(it, list(it_tab("Mortalidad observada por grupo", bonito(sv)), it_graf("Mortalidad observada", act_v_plot())))
    inter <- c(inter, avisos_vida(rv_)) }
    cm <- tryCatch(comp_res(), error = function(e) NULL); if (!is.null(cm)) it <- c(it, list(it_tab("Comparación entre periodos (A vs. B)", cm$cmp), it_graf("Comparación", act_c_plot())))
    tr <- tryCatch(tend_res(), error = function(e) NULL)
    if (!is.null(tr)) { it <- c(it, list(it_graf("Tendencia y pronóstico", act_t_plot()), it_tab("Pronóstico", tr$fut), it_txt("Hallazgos de la serie", hall_tend(tr)))); inter <- c(inter, tr$pr$desc, "El pronóstico es una extrapolación y no un resultado garantizado.") }
    md <- tryCatch(mod_res(), error = function(e) NULL)
    if (!is.null(md)) { it <- c(it, list(it_txt("Modelo lineal generalizado", c(paste("Fórmula:", md$formula), paste("Observaciones:", md$n))), it_tab("Coeficientes", md$tabla), it_tab("Métricas", md$metricas), it_graf("Diagnóstico 1", md$g1), it_graf("Diagnóstico 2", md$g2))); inter <- c(inter, md$interpretacion, md$avisos) }
    if (!length(it)) it <- list(it_txt("Sin resultados", "No hay análisis válidos en este momento."))
    list(datos = c(datos, "Convenciones: vigencia [inicio, fin); exposición = días/365.25; prima devengada pro-rata."),
         procedimiento = c("Frecuencia = siniestros / años-póliza; Severidad = costo / siniestros; Prima pura = Frecuencia x Severidad; Siniestralidad = costo / prima devengada.", "Vida: tasa observada = fallecimientos / años-persona, con IC exacto de Poisson.", "Comparación de periodos, tendencia lineal / Holt / Holt-Winters y GLM Poisson/Gamma (si se ajustaron)."),
         resultados = it, interpretacion = c(unique(inter), "Los resultados son descriptivos y no sustituyen un estudio actuarial de tarificación o reservas."))
  })
  output$act_pdf <- manejador_pdf("reporte_actuarial", "Reporte de análisis actuarial y modelos predictivos", rep_act)
}

# =============================================================================
#  10. PRUEBAS AUTOMÁTICAS  (ejecutar con  Sys.setenv(ACTUARIAL_PRUEBAS = "1"); source("app.R"))
# =============================================================================
ejecutar_pruebas <- function() {
  res <- logical(0)
  prueba <- function(nombre, cond) {
    ok <- isTRUE(tryCatch(cond, error = function(e) { message("   error: ", conditionMessage(e)); FALSE }))
    res[[nombre]] <<- ok; cat(sprintf("[%s] %s\n", if (ok) "OK   " else "FALLA", nombre))
  }
  cerca <- function(a, b, tol = 1e-8) isTRUE(all.equal(a, b, tolerance = tol))
  # Datos
  prueba("edad_en: antes y después del cumpleaños", edad_en("2000-03-15", "2024-03-14") == 23 && edad_en("2000-03-15", "2024-03-15") == 24)
  prueba("coercionar: fechas, lógicos y choices", {
    x <- coercionar(data.frame(fecha_nacimiento = c("1990-05-01", "01/06/1985"), sexo = c("m", "x"), es_fumador = c("Sí", "no"), plazo_anios = c("10", "20"),
                               inicio_vigencia = "2020-01-01", fin_vigencia = "2030-01-01", suma_asegurada = 1, prima_neta = 1), "Polizas_Vida")
    x$fecha_nacimiento[2] == as.Date("1985-06-01") && x$sexo[1] == "M" && is.na(x$sexo[2]) && x$es_fumador[1] && !x$es_fumador[2] })
  # Toy dataset
  pa <- coercionar(data.frame(id_poliza = c("AUT-000001", "AUT-000002"), fecha_nacimiento_conductor = c("1990-01-01", "1985-01-01"), sexo_conductor = c("M", "F"),
                              codigo_postal = c("72000", "72100"), anio_vehiculo = c(2020, 2018), valor_vehiculo = c(200000, 250000), inicio_vigencia = c("2023-01-01", "2023-07-01"),
                              fin_vigencia = c("2024-01-01", "2024-07-01"), suma_asegurada = c(200000, 250000), prima_neta = c(1200, 2400), deducible = c(5000, 5000),
                              estatus = c("Terminada", "Vigente")), "Polizas_Autos")
  sa <- coercionar(data.frame(id_siniestro = sprintf("SIN-%06d", 1:4), id_poliza = c("AUT-000001", "AUT-000001", "AUT-000002", "AUT-000002"),
                              fecha_ocurrencia = c("2023-03-10", "2023-09-01", "2023-08-15", "2024-02-01"), monto_reclamado = c(10000, 5000, 7000, 2000), monto_pagado = c(8000, 4000, 6000, 1000)), "Siniestros_Autos")
  d <- list(Polizas_Autos = pa, Siniestros_Autos = sa, Polizas_Vida = crear_vacia("Polizas_Vida"), Reclamaciones_Vida = crear_vacia("Reclamaciones_Vida"))
  b <- base_autos(d, as.Date("2023-01-01"), as.Date("2023-12-31")); r <- resumen_autos(b)
  expo_esp <- (365 + 184) / DIAS_ANIO
  prueba("exposición en el periodo", cerca(r$expo, expo_esp))
  prueba("frecuencia = siniestros / exposición", r$siniestros == 3 && cerca(r$frecuencia, 3 / expo_esp))
  prueba("severidad = costo / siniestros", cerca(r$severidad, 18000 / 3))
  prueba("prima pura = frecuencia × severidad", cerca(r$prima_pura, r$frecuencia * r$severidad))
  prueba("siniestralidad = costo / prima devengada", cerca(r$siniestralidad, 18000 / (1200 + 2400 * 184 / 366)))
  prueba("estado de la cartera al corte", { e <- estado_autos(pa, as.Date("2023-12-31")); e[["Vigentes"]] == 2 && e[["Terminadas"]] == 0 })
  # Validaciones
  nuevo <- pa[1, ]; nuevo$id_poliza <- "AUT-000003"
  prueba("validación: duplicado por contenido", any(grepl("duplicado", validar_registro("Polizas_Autos", nuevo, d, "nuevo"))))
  nuevo$prima_neta <- 999; prueba("validación: registro válido", length(validar_registro("Polizas_Autos", nuevo, d, "nuevo")) == 0)
  mal <- nuevo; mal$fin_vigencia <- mal$inicio_vigencia - 1
  prueba("validación: vigencia inválida", length(validar_registro("Polizas_Autos", mal, d, "nuevo")) > 0)
  huerfano <- sa[1, ]; huerfano$id_siniestro <- "SIN-000009"; huerfano$id_poliza <- "AUT-999999"
  prueba("validación: siniestro sin póliza", any(grepl("no existe", validar_registro("Siniestros_Autos", huerfano, d, "nuevo"))))
  fuera <- sa[1, ]; fuera$id_siniestro <- "SIN-000010"; fuera$fecha_ocurrencia <- as.Date("2022-01-01")
  prueba("validación: siniestro fuera de vigencia", any(grepl("fuera de la vigencia", validar_registro("Siniestros_Autos", fuera, d, "nuevo"))))
  prueba("integridad: no eliminar póliza con siniestros", length(validar_eliminacion("Polizas_Autos", "AUT-000001", d)) == 1)
  prueba("siguiente_id", siguiente_id(pa, "Polizas_Autos") == "AUT-000003" && siguiente_id(crear_vacia("Polizas_Autos"), "Polizas_Autos") == "AUT-000001")
  csv <- data.frame(fecha_nacimiento_conductor = "1980-02-02", sexo_conductor = "M", codigo_postal = "72000", anio_vehiculo = 2019, valor_vehiculo = 100000,
                    inicio_vigencia = "2023-02-01", fin_vigencia = "2024-02-01", suma_asegurada = 100000, prima_neta = 5000, deducible = 3000, estatus = "Terminada")
  csv2 <- rbind(csv, transform(csv, sexo_conductor = "Z"))
  imp <- importar_csv("Polizas_Autos", csv2, d)
  prueba("importación: 1 válida y 1 rechazada", imp$n_ok == 1 && nrow(imp$rechazos) == 1 && nrow(imp$datos) == 3)
  tmp <- tempfile("rds_"); dd <- generar_demo(1); for (t in TABLAS) guardar_tabla(t, dd[[t]], tmp)
  d2 <- cargar_tablas(tmp)
  prueba("persistencia RDS ida y vuelta", all(vapply(TABLAS, function(t) isTRUE(all.equal(dd[[t]], d2[[t]])), logical(1))))
  prueba("demo coherente: todas las filas pasan validación", {
    ok <- TRUE; for (t in c("Siniestros_Autos", "Reclamaciones_Vida")) { df <- dd[[t]]; dd2 <- dd; dd2[[t]] <- df[0, ]
    for (i in head(seq_len(nrow(df)), 50)) ok <- ok && length(validar_registro(t, df[i, ], dd2, "nuevo")) == 0 }; ok })
  # Estadística
  rd <- resumen_descriptivo(1:10)
  prueba("descriptiva: media, varianza y mediana", cerca(rd$medidas$Valor[2], 5.5) && cerca(rd$medidas$Valor[5], 55 / 6) && cerca(rd$medidas$Valor[3], 5.5))
  prueba("descriptiva: moda con repetidos", moda(c(1, 2, 2, 3)) == 2)
  prueba("descriptiva: cuartiles tipo 7", cerca(rd$posicion$Valor[1], 3.25) && cerca(rd$posicion$Valor[3], 7.75))
  x <- 1:20; dfr <- data.frame(x = x, y = 3 * x + 2 + rep(c(-0.1, 0.1), 10))
  rg <- ajustar_regresion(dfr, "y", "x")
  prueba("regresión: coeficientes recuperados", abs(coef(rg$fit)[[2]] - 3) < 0.01 && abs(coef(rg$fit)[[1]] - 2) < 0.1)
  prueba("regresión rechaza variable constante", inherits(try(ajustar_regresion(data.frame(x = 1:20, y = 5), "y", "x"), silent = TRUE), "try-error"))
  prueba("correlación perfecta", cerca(analizar_correlacion(data.frame(a = 1:10, b = 2 * (1:10)), "a", "b")$r, 1))
  # Distribuciones
  Pb <- list(n = 10, p = 0.3)
  prueba("binomial: P(X≤3) = pbinom", cerca(calcular_dist("binomial", Pb, "le", x = 3)$valor, pbinom(3, 10, 0.3)))
  prueba("binomial: P(X<3) + P(X≥3) = 1", cerca(calcular_dist("binomial", Pb, "lt", x = 3)$valor + calcular_dist("binomial", Pb, "ge", x = 3)$valor, 1))
  prueba("binomial: P(2≤X≤4)", cerca(calcular_dist("binomial", Pb, "int", a = 2, b = 4)$valor, sum(dbinom(2:4, 10, 0.3))))
  prueba("poisson: suma de pmf ≈ 1 y media", cerca(sum(dpois(0:200, 4)), 1) && DISTS$poisson$media(list(lambda = 4)) == 4)
  prueba("geométrica (R): P(X=0) = p", cerca(calcular_dist("geometrica", list(p = 0.25), "igual", x = 0)$valor, 0.25))
  prueba("normal: cuantil 97.5 % = 1.959964", cerca(calcular_dist("normal", list(mu = 0, sigma = 1), "q", u = 0.975)$valor, 1.959964, 1e-6))
  prueba("gamma: media teórica por integración", cerca(integrate(function(x) x * dgamma(x, 3, rate = 2), 0, Inf)$value, DISTS$gamma$media(list(shape = 3, rate = 2)), 1e-6))
  prueba("weibull: media teórica por integración", cerca(integrate(function(x) x * dweibull(x, 1.5, 2), 0, Inf)$value, DISTS$weibull$media(list(shape = 1.5, scale = 2)), 1e-6))
  prueba("exponencial: P(X>x) = exp(-λx)", cerca(calcular_dist("exponencial", list(rate = 0.5), "gt", x = 2)$valor, exp(-1)))
  prueba("validación de parámetros inválidos", inherits(try(calcular_dist("normal", list(mu = 0, sigma = -1), "le", x = 0), silent = TRUE), "try-error"))
  # Vida y modelos con datos demo
  b1 <- base_vida(dd, as.Date("2018-01-01"), Sys.Date()); r1 <- resumen_vida(b1); me <- mortalidad_edad(b1, as.Date("2018-01-01"), Sys.Date())
  prueba("vida: exposición por edades suma la exposición total", cerca(sum(me$expo), r1$expo, 1e-6))
  prueba("vida: muertes por edades suman las muertes totales", sum(me$muertes) == r1$muertes)
  prueba("vida: tasa = muertes / exposición × 1000", cerca(r1$tasa_mortalidad, r1$muertes / r1$expo * 1000))
  prueba("serie por periodos devuelve filas", nrow(serie_indicadores("Autos", dd, as.Date("2021-01-01"), Sys.Date(), "year")) >= 3)
  prueba("GLM Poisson sobre datos demo", !is.null(ajustar_glm_autos(dd, as.Date("2021-01-01"), Sys.Date(), "poisson", c("sexo_conductor", "edad_inicio"))$tabla))
  prueba("GLM Gamma sobre datos demo", !is.null(ajustar_glm_autos(dd, as.Date("2021-01-01"), Sys.Date(), "gamma", c("sexo_conductor", "valor_vehiculo"))$tabla))
  prueba("GLM rechaza datos insuficientes", inherits(try(ajustar_glm_autos(d, as.Date("2023-01-01"), as.Date("2023-12-31"), "poisson", "sexo_conductor"), silent = TRUE), "try-error"))
  prueba("pronóstico lineal recupera pendiente", cerca(pronosticar(2 * (1:12) + 1, 3, "lm")$extra[["Pendiente por periodo"]], 2, 1e-6))
  cat(sprintf("\nResumen: %d de %d pruebas correctas.\n", sum(res), length(res)))
  invisible(all(res))
}

if (identical(Sys.getenv("ACTUARIAL_PRUEBAS"), "1")) {
  ejecutar_pruebas()
} else {
  shinyApp(ui, server)
}
