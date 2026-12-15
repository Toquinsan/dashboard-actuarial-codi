# webhook_pey.R — Receptor de webhooks CoDi de pey usando plumber
# Ejecutar en Terminal o RStudio:
#   Rscript -e "plumber::plumb('webhook_pey.R')$run(host = '0.0.0.0', port = 8000)"

library(plumber)
library(jsonlite)

RUTA_PAGOS <- file.path("data", "pagos_codi.rds")
WEBHOOK_TOKEN <- Sys.getenv("PEY_WEBHOOK_TOKEN", unset = "")

`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0) y else x
}

guardar_pagos_atomico <- function(pagos, ruta = RUTA_PAGOS) {
  if (!dir.exists("data")) dir.create("data", recursive = TRUE)
  tmp <- tempfile(tmpdir = "data", fileext = ".rds")
  saveRDS(pagos, tmp)
  file.rename(tmp, ruta)
  invisible(TRUE)
}

registrar_pago <- function(ref, payload = list(), pagado = TRUE) {
  if (is.null(ref) || !nzchar(as.character(ref))) return(FALSE)
  ref <- trimws(as.character(ref))
  
  pagos <- if (file.exists(RUTA_PAGOS)) {
    tryCatch(readRDS(RUTA_PAGOS), error = function(e) list())
  } else {
    list()
  }
  
  pagos[[ref]] <- list(
    pagado = isTRUE(pagado),
    confirmado_en = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    evento = payload
  )
  guardar_pagos_atomico(pagos, RUTA_PAGOS)
  TRUE
}

#* Recibe notificaciones de pago CoDi desde pey
#* @post /webhook/pey
#* @serializer unboxedJSON
function(req, res) {
  if (nzchar(WEBHOOK_TOKEN)) {
    auth_hdr <- req$HTTP_X_WEBHOOK_TOKEN %||% req$HTTP_AUTHORIZATION %||% ""
    if (!identical(auth_hdr, WEBHOOK_TOKEN) && !identical(auth_hdr, paste("Bearer", WEBHOOK_TOKEN))) {
      res$status <- 401
      return(list(ok = FALSE, error = "No autorizado"))
    }
  }
  
  cuerpo <- tryCatch(fromJSON(req$postBody, simplifyVector = FALSE), error = function(e) list())
  info <- if (!is.null(cuerpo$data) && is.list(cuerpo$data)) cuerpo$data else cuerpo
  
  evento_tipo <- tolower(as.character(info$type %||% cuerpo$type %||% info$status %||% cuerpo$status %||% ""))
  referencia  <- info$numRef %||% cuerpo$numRef %||% info$reference %||% cuerpo$reference %||% NULL
  
  es_pagado <- evento_tipo %in% c("", "paid", "completed", "approved", "pagado", "confirmado")
  
  if (!is.null(referencia) && nzchar(as.character(referencia))) {
    if (es_pagado) {
      registrar_pago(referencia, info, pagado = TRUE)
      message(sprintf("[webhook_pey] Referencia %s marcada como PAGADA (%s)", referencia, evento_tipo))
    } else {
      message(sprintf("[webhook_pey] Referencia %s recibida con estado '%s' (no marcada como pagada)", referencia, evento_tipo))
    }
  }
  
  res$status <- 200
  list(ok = TRUE, referencia = referencia, pagado = !is.null(referencia) && es_pagado)
}

#* Endpoint de salud para verificar que el webhook esta activo
#* @get /health
#* @serializer unboxedJSON
function() {
  list(status = "ok", servicio = "webhook_pey")
}