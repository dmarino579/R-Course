# ============================================================
# Importación de tabla de renovables usando "CANA BRAVA"
# como primera columna de la tabla de interés
# ============================================================

library(readxl)
library(dplyr)
library(purrr)
library(stringr)
library(tibble)
library(lubridate)
library(fs)
library(stringi)

# ------------------------------------------------------------
# 1. Configuración de rutas
# ------------------------------------------------------------
#ruta_base <- "C:/Users/damarino/Documents/05 Paper RER/Data/Anexo1_Despacho_PDO/2025"
ruta_base <- "C:/Users/damarino/Documents/05 Paper RER/Data/Anexo1_Despacho_PDO/2025/01_ENERO"

# Lista todos los archivos .xlsx en todas las subcarpetas
archivos <- dir_ls(
  path    = ruta_base,
  recurse = TRUE,
  regexp  = "Anexo1_Despacho_\\d{8}\\.xlsx$"
)

cat("Archivos encontrados:", length(archivos), "\n")

# ------------------------------------------------------------
# 2. Función principal: procesa un archivo
# ------------------------------------------------------------
extraer_renovables <- function(ruta) {

  # --- 2.1 Extraer fecha del nombre del archivo ---
  nombre    <- path_file(ruta)
  fecha_str <- str_extract(nombre, "\\d{8}")
  fecha     <- ymd(fecha_str)

  # --- 2.2 Leer toda la hoja como texto ---
  hoja <- suppressMessages(
    read_excel(ruta, sheet = 1, col_names = FALSE, col_types = "text")
  )

  # --- 2.3 Función para normalizar textos (preserva NA como NA) ---
  # BUG FIX: la versión anterior hacía as.character(NA) = "NA" (string),
  # lo que producía diagnósticos de error confusos.
  normalizar <- function(x) {
    ifelse(
      is.na(x),
      NA_character_,
      x %>%
        as.character() %>%
        stringi::stri_trans_general("Latin-ASCII") %>%  # quita tildes
        stringr::str_replace_all("\\s+", " ") %>%       # espacios múltiples -> uno
        stringr::str_trim() %>%                          # quita bordes
        stringr::str_to_upper()
    )
  }

  # --- 2.4 Validar número mínimo de filas ---
  # BUG FIX: sin esta validación, hoja[7:54, ...] lanzaba
  # 'subscript out of bounds' en archivos con menos de 54 filas.
  if (nrow(hoja) < 7) {
    stop("El archivo tiene muy pocas filas (", nrow(hoja), "): ", nombre)
  }

  # --- 2.5 Buscar "CANA BRAVA" en la fila 6 ---
  fila6      <- as.character(unlist(hoja[6, ]))
  fila6_norm <- normalizar(fila6)

  col_inicio <- which(fila6_norm == "CANA BRAVA")

  if (length(col_inicio) == 0) {
    # BUG FIX: ahora imprime fila6_norm (lo que el código realmente ve)
    # en vez de fila6 (raw con tildes y espacios raros).
    cat("\nContenido normalizado en fila 6 del archivo:", nombre, "\n")
    print(fila6_norm)
    stop("No se encontró 'CANA BRAVA' en la fila 6 de: ", nombre)
  }

  if (length(col_inicio) > 1) {
    warning("Se encontró 'CANA BRAVA' más de una vez en: ", nombre,
            " — se usará la primera ocurrencia.")
    col_inicio <- col_inicio[1]
  }

  # --- 2.6 Localizar columna fin: primera columna vacía a la derecha ---
  # BUG FIX: el loop anterior empezaba en col_inicio, lo que provocaba
  # que celdas fusionadas (NA) inmediatamente después de CAÑA BRAVA
  # cortaran el rango a una sola columna. Ahora empieza en col_inicio + 1.
  col_fin <- NA_integer_

  for (j in (col_inicio + 1):ncol(hoja)) {
    if (is.na(fila6[j]) || str_trim(fila6[j]) == "") {
      col_fin <- j - 1
      break
    }
  }

  if (is.na(col_fin)) col_fin <- ncol(hoja)

  if (col_fin < col_inicio) {
    stop("La columna final detectada es menor que la columna inicial en: ", nombre)
  }

  # --- 2.7 Determinar rango de filas de datos (robusto ante archivos cortos) ---
  # BUG FIX: hoja[7:54, ...] fallaba con 'subscript out of bounds' si
  # nrow(hoja) < 54. Ahora se ajusta al número real de filas disponibles.
  fila_inicio_datos <- 7L
  fila_fin_datos    <- 54L

  if (nrow(hoja) < fila_fin_datos) {
    warning(
      "El archivo tiene solo ", nrow(hoja), " filas (se esperaban al menos ",
      fila_fin_datos, "). Ajustando rango a fila ", nrow(hoja), ": ", nombre
    )
    fila_fin_datos <- nrow(hoja)
  }

  # --- 2.8 Extraer encabezados (fila 6) y datos ---
  encabezados <- as.character(unlist(hoja[6, col_inicio:col_fin]))
  encabezados <- str_trim(encabezados)

  # Reemplazar encabezados vacíos/NA con placeholder para evitar columnas sin nombre
  vacios <- is.na(encabezados) | encabezados == ""
  encabezados[vacios] <- paste0("col_", which(vacios))

  datos <- hoja[fila_inicio_datos:fila_fin_datos, col_inicio:col_fin]
  colnames(datos) <- encabezados

  # Convertir columnas a numérico (reemplaza coma decimal por punto)
  datos <- datos %>%
    mutate(across(everything(), ~ as.numeric(str_replace_all(as.character(.x), ",", "."))))

  # --- 2.9 Extraer columna de hora (columna B = 2) ---
  hora <- as.character(unlist(hoja[fila_inicio_datos:fila_fin_datos, 2]))
  hora <- str_trim(hora)

  # --- 2.10 Construir tibble final ---
  resultado <- tibble(
    fecha = fecha,
    hora  = hora
  ) %>%
    bind_cols(datos)

  # --- 2.11 Metadatos para el log ---
  attr(resultado, "n_centrales") <- length(encabezados)
  attr(resultado, "col_inicio")  <- col_inicio
  attr(resultado, "col_fin")     <- col_fin
  attr(resultado, "archivo")     <- nombre

  resultado
}

# ------------------------------------------------------------
# 3. Iterar sobre todos los archivos con manejo de errores
# ------------------------------------------------------------
extraer_seguro <- safely(extraer_renovables)

resultados_brutos <- map(archivos, extraer_seguro, .progress = TRUE)

exitos  <- map(resultados_brutos, "result")
errores <- map(resultados_brutos, "error")

archivos_ok    <- archivos[!map_lgl(exitos, is.null)]
archivos_fallo <- archivos[!map_lgl(errores, is.null)]

cat("\n--- Resumen de procesamiento ---\n")
cat("Archivos procesados con éxito:", length(archivos_ok), "\n")
cat("Archivos con error:           ", length(archivos_fallo), "\n")

# ------------------------------------------------------------
# 4. Log detallado
# ------------------------------------------------------------
log_proceso <- tibble(
  archivo       = path_file(archivos),
  estado        = if_else(map_lgl(exitos, is.null), "ERROR", "OK"),
  n_centrales   = map_int(exitos, ~ if (is.null(.x)) NA_integer_ else attr(.x, "n_centrales")),
  col_inicio    = map_int(exitos, ~ if (is.null(.x)) NA_integer_ else attr(.x, "col_inicio")),
  col_fin       = map_int(exitos, ~ if (is.null(.x)) NA_integer_ else attr(.x, "col_fin")),
  mensaje_error = map_chr(errores, ~ if (is.null(.x)) NA_character_ else .x$message)
)

print(log_proceso, n = 50)

write.csv(
  log_proceso,
  file = file.path(ruta_base, "log_importacion_renovables.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# ------------------------------------------------------------
# 5. Consolidar archivos exitosos en un solo data frame WIDE
# ------------------------------------------------------------
exitos_validos <- compact(exitos)

panel_renovables_wide <- bind_rows(exitos_validos)

cat("\n--- Panel consolidado ---\n")
cat("Filas:        ", nrow(panel_renovables_wide), "\n")
cat("Columnas:     ", ncol(panel_renovables_wide), "\n")
cat("Centrales únicas detectadas:", ncol(panel_renovables_wide) - 2, "\n")

if (nrow(panel_renovables_wide) > 0) {
  cat("Rango de fechas:", as.character(min(panel_renovables_wide$fecha)),
      "a", as.character(max(panel_renovables_wide$fecha)), "\n")
}

# ------------------------------------------------------------
# 6. Guardar el panel wide
# ------------------------------------------------------------
saveRDS(
  panel_renovables_wide,
  file = file.path(ruta_base, "panel_renovables_wide_2025.rds")
)

# Opcional: también en CSV
# write.csv(
#   panel_renovables_wide,
#   file = file.path(ruta_base, "panel_renovables_wide_2025.csv"),
#   row.names = FALSE,
#   fileEncoding = "UTF-8"
# )

cat("\n✓ Proceso completado.\n")
