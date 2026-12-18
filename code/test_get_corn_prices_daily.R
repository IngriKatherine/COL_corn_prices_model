# =============================================================================
# Extracción de Precios de Maíz - DANE SIPSA Web Service
# WSDL: http://appweb.dane.gov.co/sipsaWS/SrvSipsaUpraBeanService?WSDL
# Servicio: promediosSipsaCiudad (precios diarios por ciudad)
# Namespace: http://servicios.sipsa.co.gov.dane/
# Protocolo: SOAP 1.2 / document-literal
# =============================================================================

# Instalar y cargar librerías necesarias
if (!require("httr"))      install.packages("httr")
if (!require("xml2"))      install.packages("xml2")
if (!require("dplyr"))     install.packages("dplyr")
if (!require("lubridate")) install.packages("lubridate")
if (!require("purrr"))     install.packages("purrr")
if (!require("readr"))     install.packages("readr")

library(httr)
library(xml2)
library(dplyr)
library(lubridate)
library(purrr)
library(readr)

# =============================================================================
# CONFIGURACIÓN  (extraída del WSDL adjunto)
# =============================================================================

SIPSA_ENDPOINT  <- "http://appweb.dane.gov.co:80/sipsaWS/SrvSipsaUpraBeanService"
SIPSA_NAMESPACE <- "http://servicios.sipsa.co.gov.dane/"

# Content-Type SOAP 1.2; SOAPAction vacío (confirmado en binding del WSDL)
SOAP_HEADERS <- c(
  "Content-Type" = 'application/soap+xml; charset=utf-8; action=""',
  "SOAPAction"   = '""'
)

# =============================================================================
# FUNCIÓN: Construir envelope SOAP 1.2 para cualquier operación del servicio
# Las 6 operaciones del WSDL no tienen parámetros de entrada (document/literal
# sin elementos hijo), por lo que el body es simplemente <tns:operacion/>
# =============================================================================

build_soap_envelope <- function(operation) {
  sprintf(
    '<?xml version="1.0" encoding="UTF-8"?>
<soap12:Envelope
  xmlns:soap12="http://www.w3.org/2003/05/soap-envelope"
  xmlns:tns="%s">
  <soap12:Header/>
  <soap12:Body>
    <tns:%s/>
  </soap12:Body>
</soap12:Envelope>',
    SIPSA_NAMESPACE,
    operation
  )
}

# =============================================================================
# FUNCIÓN: Llamar al endpoint y devolver texto XML de la respuesta
# =============================================================================

call_service <- function(operation, verbose = FALSE) {
  
  body <- build_soap_envelope(operation)
  
  resp <- tryCatch(
    POST(
      url     = SIPSA_ENDPOINT,
      body    = body,
      add_headers(.headers = SOAP_HEADERS),
      encode  = "raw",
      if (verbose) verbose() else NULL
    ),
    error = function(e) {
      message("  [ERROR HTTP] ", e$message)
      NULL
    }
  )
  
  if (is.null(resp)) return(NULL)
  
  if (http_error(resp)) {
    message("  [HTTP ", status_code(resp), "] ", http_status(resp)$message)
    message(content(resp, "text", encoding = "UTF-8"))
    return(NULL)
  }
  
  content(resp, "text", encoding = "UTF-8")
}

# =============================================================================
# FUNCIÓN: Parsear XML de respuesta → data.frame
# Campos de promediosSipsaCiudad:
#   ciudad, codProducto, enviado, fechaCaptura, fechaCreacion,
#   precioPromedio, producto, regId
# =============================================================================

parse_ciudad_response <- function(xml_text) {
  
  if (is.null(xml_text) || !nzchar(xml_text)) return(NULL)
  
  doc <- tryCatch(read_xml(xml_text), error = function(e) {
    message("  [PARSE ERROR] ", e$message)
    NULL
  })
  if (is.null(doc)) return(NULL)
  
  # Los nodos <return> están anidados dentro del envelope SOAP de respuesta
  nodes <- xml_find_all(doc, ".//*[local-name()='return']")
  
  if (length(nodes) == 0) {
    message("  Respuesta sin nodos <return>.")
    return(NULL)
  }
  
  get_txt <- function(node, tag) {
    n <- xml_find_first(node, paste0(".//*[local-name()='", tag, "']"))
    if (inherits(n, "xml_missing")) return(NA_character_)
    xml_text(n)
  }
  
  map_dfr(nodes, function(n) {
    tibble(
      ciudad         = get_txt(n, "ciudad"),
      codProducto    = as.integer(get_txt(n, "codProducto")),
      enviado        = as.integer(get_txt(n, "enviado")),
      fechaCaptura   = get_txt(n, "fechaCaptura"),
      fechaCreacion  = get_txt(n, "fechaCreacion"),
      precioPromedio = as.numeric(get_txt(n, "precioPromedio")),
      producto       = get_txt(n, "producto"),
      regId          = as.integer(get_txt(n, "regId"))
    )
  })
}

# =============================================================================
# FUNCIÓN PRINCIPAL: Extraer precios de maíz desde una fecha de inicio
#
# El servicio devuelve SOLO registros con enviado = 0 (no consultados aún).
# Cada llamada "consume" ese lote y marca los registros como enviados.
# Se itera hasta recibir una respuesta vacía.
# El filtrado por producto y fecha se aplica sobre los datos descargados.
# =============================================================================

extract_maiz <- function(desde    = as.Date("2004-01-01"),
                         hasta    = Sys.Date(),
                         max_iter = 500,
                         verbose  = FALSE) {
  
  message("========================================")
  message("  SIPSA - Extracción precios maíz")
  message("  Endpoint : ", SIPSA_ENDPOINT)
  message("  Período  : ", desde, " \u2192 ", hasta)
  message("========================================")
  
  acumulado  <- list()
  iter       <- 1L
  total_rows <- 0L
  
  repeat {
    
    message(sprintf("  Lote %03d | registros acum.: %d", iter, total_rows))
    
    xml_raw <- call_service("promediosSipsaCiudad", verbose = verbose)
    
    if (is.null(xml_raw)) {
      message("  Respuesta nula. Se detiene la iteración.")
      break
    }
    
    lote <- parse_ciudad_response(xml_raw)
    
    if (is.null(lote) || nrow(lote) == 0) {
      message("  Sin registros nuevos. Descarga completa.")
      break
    }
    
    acumulado[[iter]] <- lote
    total_rows        <- total_rows + nrow(lote)
    iter              <- iter + 1L
    
    if (iter > max_iter) {
      message("  Límite de iteraciones (", max_iter, ") alcanzado.")
      break
    }
    
    Sys.sleep(0.3)   # pausa cortés entre llamadas al servidor DANE
  }
  
  # ── Sin datos ──────────────────────────────────────────────────────────────
  if (length(acumulado) == 0) {
    message("\nNo se descargaron datos.")
    return(invisible(NULL))
  }
  
  df_all <- bind_rows(acumulado)
  message(sprintf("\n  Total registros descargados : %d", nrow(df_all)))
  
  # ── Filtrar maíz ───────────────────────────────────────────────────────────
  patron_maiz <- "ma[ií]z|choclo|mazorca|corn"
  
  df_maiz <- df_all %>%
    filter(grepl(patron_maiz, producto, ignore.case = TRUE))
  
  if (nrow(df_maiz) == 0) {
    message("\nATENCIÓN: No se encontraron registros de maíz.")
    message("Productos presentes en los datos:")
    walk(sort(unique(df_all$producto)), ~ message("  \u00b7 ", .x))
    message("\nSe devuelve el dataset completo para inspección.")
    return(df_all)
  }
  
  # ── Parsear fechas y filtrar rango ─────────────────────────────────────────
  # Formato del servicio: "2017-11-23T00:00:00-05:00"
  df_maiz <- df_maiz %>%
    mutate(
      fecha = as_date(
        parse_date_time(fechaCaptura, orders = "YmdHMS", tz = "America/Bogota")
      )
    ) %>%
    filter(fecha >= desde, fecha <= hasta) %>%
    arrange(fecha, ciudad)
  
  message(sprintf("  Registros de maíz en período  : %d", nrow(df_maiz)))
  message(sprintf("  Fecha mínima                  : %s", min(df_maiz$fecha, na.rm = TRUE)))
  message(sprintf("  Fecha máxima                  : %s", max(df_maiz$fecha, na.rm = TRUE)))
  message(sprintf("  Ciudades                       : %d", n_distinct(df_maiz$ciudad)))
  message(sprintf("  Variantes de producto          : %s",
                  paste(unique(df_maiz$producto), collapse = ", ")))
  
  df_maiz
}

# =============================================================================
# EJECUCIÓN
# =============================================================================

df_maiz <- extract_maiz(
  desde    = as.Date("2004-01-01"),
  hasta    = Sys.Date(),
  max_iter = 500,
  verbose  = FALSE
)

# ── Exportar resultados ────────────────────────────────────────────────────────
if (!is.null(df_maiz) && nrow(df_maiz) > 0) {
  
  output_file <- paste0("sipsa_maiz_", format(Sys.Date(), "%Y%m%d"), ".csv")
  
  df_maiz %>%
    select(fecha, ciudad, producto, codProducto,
           precioPromedio, regId, fechaCaptura, fechaCreacion) %>%
    write_csv(output_file)
  
  message("\nArchivo exportado: ", output_file)
  message("\nPrimeras filas:")
  print(head(df_maiz %>%
               select(fecha, ciudad, producto, precioPromedio), 10))
}

# =============================================================================
# REFERENCIA – OTRAS OPERACIONES DISPONIBLES (mismo endpoint, mismo patrón)
# =============================================================================
# Basta con cambiar el nombre de la operación en call_service():
#
#   "promediosSipsaSemanaMadr"     → max/min/prom semanal mayoristas  (Kg)
#   "promediosSipsaMesMadr"        → max/min/prom mensual mayoristas  (Kg)
#   "promediosSipsaParcial"        → prom parcial por ubicación/fuente
#   "promedioAbasSipsaMesMadr"     → abastecimiento mensual           (Ton)
#   "consultarInsumosSipsaMesMadr" → precios insumos agrícolas
# =============================================================================