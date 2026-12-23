library(httr)
library(jsonlite)
library(readxl)

# Configuracion
archivo <- "balcarce_EMC.xlsx"
ruta_dropbox <- "/balcarce_EMC.xlsx"

app_key <- trimws(Sys.getenv("DROPBOX_APP_KEY"))
app_secret <- trimws(Sys.getenv("DROPBOX_APP_SECRET"))
refresh_token <- trimws(Sys.getenv("DROPBOX_REFRESH_TOKEN"))

cat("App key:", nchar(app_key), "\n")
cat("App secret:", nchar(app_secret), "\n")
cat("Refresh Token:", nchar(refresh_token), "\n")

if (any(!nzchar(c(app_key, app_secret, refresh_token)))) {
  stop("Faltan credenciales de Dropbox.")
}

if (!file.exists(archivo)) {
  stop("No se encuentra balcarce_EMC.xlsx.")
}

# Obtener token de acceso
respuesta <- POST(
  "https://api.dropboxapi.com/oauth2/token",
  body = list(
    grant_type = "refresh_token",
    refresh_token = refresh_token,
    client_id = app_key,
    client_secret = app_secret
  ),
  encode = "form"
)

if (http_error(respuesta)) {
  detalle <- content(respuesta, as = "parsed")

  cat("ERROR EN AUTENTICACION DROPBOX\n")
  cat("HTTP:", status_code(respuesta), "\n")
  cat("Tipo de error:", detalle$error, "\n")

  cat("Longitud App key:", nchar(app_key), "\n")
  cat("Longitud App secret:", nchar(app_secret), "\n")
  cat("Longitud Refresh Token:", nchar(refresh_token), "\n")

  stop("No se pudo renovar el token de Dropbox.")
}

cat("Autenticacion Dropbox correcta\n")

token <- content(respuesta, as = "parsed")$access_token

# Obtener revision actual del archivo remoto
meta <- POST(
  "https://api.dropboxapi.com/2/files/get_metadata",
  add_headers(
    Authorization = paste("Bearer", token)
  ),
  body = list(path = ruta_dropbox),
  encode = "json"
)

if (http_error(meta)) {
  cat("ERROR AL CONSULTAR METADATOS\n")
  cat(content(meta, as = "text", encoding = "UTF-8"))
  stop("Error consultando el archivo.")
}

cat("Metadatos Dropbox correctos\n")

revision <- content(meta, as = "parsed")$rev

# Descargar temporalmente el Excel remoto
temporal <- tempfile(fileext = ".xlsx")

descarga <- POST(
  "https://content.dropboxapi.com/2/files/download",
  add_headers(
    Authorization = paste("Bearer", token),
    `Dropbox-API-Arg` = toJSON(
      list(path = paste0("rev:", revision)),
      auto_unbox = TRUE
    )
  ),
  write_disk(temporal, overwrite = TRUE)
)

if (http_error(descarga)) {
  cat("ERROR AL DESCARGAR EXCEL ANTERIOR\n")
  cat("HTTP:", status_code(descarga), "\n")
  cat(readLines(temporal, warn = FALSE), sep = "\n")
  stop("Error descargando Excel de Dropbox.")
}

cat("Excel anterior descargado correctamente\n")

# Leer y validar ambos Excel
leer_serie <- function(ruta) {
  x <- read_excel(ruta, sheet = 1)
  x$Fecha <- as.Date(x$Fecha)
  x[!is.na(x$Fecha), , drop = FALSE]
}

nuevo <- leer_serie(archivo)
anterior <- leer_serie(temporal)

if (!nrow(nuevo) || !nrow(anterior)) {
  stop("Uno de los Excel no contiene datos validos.")
}

if (!identical(names(nuevo), names(anterior))) {
  stop("Las columnas no coinciden.")
}

if (anyDuplicated(nuevo$Fecha)) {
  stop("El Excel contiene fechas duplicadas.")
}

if (!all(anterior$Fecha %in% nuevo$Fecha)) {
  stop("Se perderian fechas historicas.")
}

if (max(nuevo$Fecha) < max(anterior$Fecha)) {
  stop("El Excel nuevo termina antes que el de Dropbox.")
}

if (max(nuevo$Fecha) > Sys.Date()) {
  stop("El Excel contiene fechas futuras.")
}

cat("Registros Dropbox:", nrow(anterior), "\n")
cat("Registros actualizados:", nrow(nuevo), "\n")
cat("Ultima fecha:", format(max(nuevo$Fecha)), "\n")

# Evitar subidas innecesarias
if (
  identical(
    tools::md5sum(archivo)[[1]],
    tools::md5sum(temporal)[[1]]
  )
) {
  cat("Dropbox ya esta actualizado.\n")
  unlink(temporal)
  quit(save = "no", status = 0)
}


# Subir el Excel conservando su ubicacion
argumentos <- jsonlite::toJSON(
  list(
    path = ruta_dropbox,
    mode = list(
      ".tag" = "update",
      update = revision
    ),
    autorename = FALSE,
    mute = TRUE,
    strict_conflict = TRUE
  ),
  auto_unbox = TRUE
)

cat("Iniciando subida del Excel a Dropbox...\n")

subida <- httr::POST(
  "https://content.dropboxapi.com/2/files/upload",
  httr::add_headers(
    Authorization = paste("Bearer", token),
    `Dropbox-API-Arg` = argumentos
  ),
  body = httr::upload_file(
    archivo,
    type = "application/octet-stream"
  ),
  httr::timeout(600)
)

if (httr::http_error(subida)) {
  cat("ERROR AL SUBIR EL EXCEL\n")
  cat("HTTP:", httr::status_code(subida), "\n")
  cat(
    httr::content(
      subida,
      as = "text",
      encoding = "UTF-8"
    ),
    "\n"
  )

  stop("No se pudo actualizar el Excel en Dropbox.")
}

cat("Excel actualizado correctamente en Dropbox.\n")

confirmacion <- httr::content(subida, as = "parsed")

cat("Archivo:", confirmacion$name, "\n")
cat("Ruta:", confirmacion$path_display, "\n")
cat("Modificado:", confirmacion$server_modified, "\n")

unlink(temporal)
