# ============================================================
# app.R   (GoM_LOBSTER_PLUMES / 02_Apps / APP_Lobster_freq)
# Plume x Lobster Settlement (VAST Freq, annual)
#
# Plumas: area diaria de pluma por zona cuenca->mar derivada de las plumas
# FVCOM/NECOFS segmentadas con salinidad (2002-2023). Una sola especie
# (langosta), una sola variable objetivo (Freq), una sola agregacion (Annual).
#
# La serie de pluma une dos modelos (GOM3 2002-2016 y malla fina 2017-2023)
# que NO dan la misma area absoluta: la app ofrece cuatro "Series version"
# (todo crudo, todo con z-score dentro de cada modelo, solo GOM3, solo malla
# fina) y colorea cada punto del scatter segun el modelo de su anio de pluma.
#
# Interfaz (bslib, mismo estilo que GoM River Plumes Viewer): barra lateral con los
# logos arriba, los autores debajo y los filtros; en el panel principal, indicadores,
# tabla ordenada y la combinacion elegida (mapa + scatter con datos reales).
#
# RUTAS: no hay ninguna ruta de ninguna maquina en este archivo. La app resuelve
# su propia carpeta (APP_DIR) y, si la necesita, la carpeta madre del proyecto
# (GOM_MOTHER) subiendo directorios hasta encontrar la carpeta marcadora. Corre
# igual en cualquier Mac, en cualquier clon del repositorio y en shinyapps.io.
# Para correrla en local:
#   shiny::runApp("<.../GoM_LOBSTER_PLUMES/02_Apps/APP_Lobster_freq>")
# Requiere: shiny, bslib, shinycssloaders, DT, dplyr, readr, plotly, leaflet, sf  (opcional: minerva, para el MIC en vivo)
# ============================================================
library(shiny)
library(bslib)
library(shinycssloaders)
library(DT)
library(dplyr)
library(readr)
library(plotly)
library(leaflet)
library(sf)

# ── PANEL DE CONTROL (editar aqui) ─────────────────────────
LOGO_HEIGHT_PX <- 74     # alto de los dos logos institucionales arriba de la barra lateral (px); el ancho sigue la imagen
LOGO_GAP_PX    <- 14     # separacion horizontal entre los dos logos (px)

APP_DIR_HINT   <- ""                        # ruta fija a la carpeta de la app; vacio = buscarla sola
APP_FOLDER     <- "APP_Lobster_freq"        # nombre de la carpeta de la app
APP_MARKER     <- "core_functions_freq.R"   # archivo que confirma que es la carpeta correcta
MOTHER_MARKER  <- "06_Logo"                 # carpeta que identifica la carpeta madre del proyecto
MOTHER_HINT    <- ""                        # ruta fija a la carpeta madre; vacio = buscarla sola
MAX_UP         <- 6                         # cuantos niveles subir como maximo

# ── RESOLUCION DE RUTAS (no tocar) ─────────────────────────
# APP_DIR: la carpeta de la app. Se prueban, en orden: la ruta fija del panel de
# control, la variable de entorno, la ruta del propio archivo (source / runApp),
# el archivo abierto en RStudio, el working directory y el arbol hacia arriba.
# Gana la primera que contenga APP_MARKER. Si ninguna sirve, el error dice cuales
# se probaron. Lo normal es lanzarla con el boton Run App o con shiny::runApp().
APP_DIR <- local({
  cand <- character(0)
  add  <- function(x) if (length(x) == 1L && !is.na(x) && nzchar(x)) cand <<- c(cand, x)
  
  add(APP_DIR_HINT)
  add(Sys.getenv("LOBSTERFREQ_APP_DIR"))
  
  for (i in rev(seq_len(sys.nframe()))) {
    f <- tryCatch(get("ofile", envir = sys.frame(i), inherits = FALSE), error = function(e) NULL)
    if (is.character(f) && length(f) == 1L && nzchar(f)) add(dirname(normalizePath(f, mustWork = FALSE)))
  }
  
  p <- tryCatch(if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable())
    rstudioapi::getSourceEditorContext()$path else "", error = function(e) "")
  if (length(p) == 1L && !is.na(p) && nzchar(p)) add(dirname(normalizePath(p, mustWork = FALSE)))
  
  d <- normalizePath(getwd(), mustWork = FALSE)
  add(d)
  for (i in seq_len(MAX_UP)) {
    add(file.path(d, APP_FOLDER))
    add(file.path(d, "02_Apps", APP_FOLDER))
    up <- dirname(d)
    if (identical(up, d)) break
    d <- up
  }
  
  cand <- unique(cand)
  hit  <- cand[file.exists(file.path(cand, APP_MARKER))]
  if (!length(hit)) {
    stop("No encuentro la carpeta de la app (ninguna contiene ", APP_MARKER, ").\n",
         "Working directory: ", getwd(), "\n",
         "Probadas:\n  ", paste(cand, collapse = "\n  "), "\n",
         "Lanzala con el boton Run App o con shiny::runApp(\"<carpeta de la app>\"), ",
         "o escribe la ruta en APP_DIR_HINT.")
  }
  normalizePath(hit[1])
})
app_path <- function(...) file.path(APP_DIR, ...)

# GOM_MOTHER: la carpeta madre del proyecto, solo para los logos. Orden:
# MOTHER_HINT -> variable de entorno GOM_MOTHER -> subir desde APP_DIR buscando
# MOTHER_MARKER. Si no aparece queda NA y la app usa su copia interna de logos.
GOM_MOTHER <- local({
  for (p in c(MOTHER_HINT, Sys.getenv("GOM_MOTHER"))) {
    if (nzchar(p) && dir.exists(p)) return(normalizePath(p))
  }
  d <- APP_DIR
  for (i in seq_len(MAX_UP)) {
    if (dir.exists(file.path(d, MOTHER_MARKER))) return(d)
    up <- dirname(d)
    if (identical(up, d)) break
    d <- up
  }
  NA_character_
})

CORE_R            <- app_path("core_functions_freq.R")
GRID_RDS          <- app_path("grid_search_filtered.rds")
BASIN_RECORDS_CSV <- app_path("basin_records_master.csv")
BZ_PLUME_AREA_CSV <- app_path("basin_plume_area.csv")
PLUME_DAYS_CSV    <- app_path("plume_days.csv")
BASIN_ZONES_GPKG  <- app_path("basin_zones_multilevel_wgs84.gpkg")
DOMAIN_GPKG       <- app_path("plume_domain_wgs84.gpkg")
GRID_STAMP_RDS    <- app_path("grid_check_stamp.rds")   # lo escribe la app; va al .gitignore

source(CORE_R)

local({
  need <- c(GRID_RDS, BASIN_RECORDS_CSV, BZ_PLUME_AREA_CSV, PLUME_DAYS_CSV)
  falta <- need[!file.exists(need)]
  if (length(falta)) {
    stop("Faltan archivos de datos en la carpeta de la app (", APP_DIR, "):\n  ",
         paste(basename(falta), collapse = "\n  "))
  }
})

grid_data  <- readRDS(GRID_RDS)
df_grid    <- grid_data$data
df_master  <- read_csv(BASIN_RECORDS_CSV, show_col_types = FALSE)
bz_plume_area <- read_csv(BZ_PLUME_AREA_CSV, show_col_types = FALSE) |> mutate(date = as.Date(date))
bz_plume_days <- read_csv(PLUME_DAYS_CSV, show_col_types = FALSE) |> mutate(date = as.Date(date), has_data = as.logical(has_data))

basin_fid_cols <- grep("^basin_fid_lev", names(df_master), value = TRUE)
levels_avail   <- sub("^basin_fid_", "", basin_fid_cols)
all_ref_level  <- if ("lev06" %in% levels_avail) "lev06" else levels_avail[1]

YEAR_MIN <- min(df_master$Year, na.rm = TRUE)
YEAR_MAX <- max(df_master$Year, na.rm = TRUE)

MAX_N_OBSERVED <- max(df_grid$n, na.rm = TRUE)
SHARE_LOW      <- round(100 * mean(df_grid$Confidence %in% c("Insufficient", "Low")))

# ── Combinacion -> serie anual con las funciones ACTUALES (la misma que usa el scatter) ──
ON_SHINYAPPS <- identical(Sys.getenv("R_CONFIG_ACTIVE"), "shinyapps")
HAS_MINERVA  <- requireNamespace("minerva", quietly = TRUE)
live_join <- function(combo) {
  plume_col  <- unname(BZ_PLUME_VARS[as.character(combo$Plume_variable)])
  agg_choice <- if (as.character(combo$Plume_value) == "Sum") "sum" else "mean"
  ver <- bz_split_version(as.character(combo$Series_version))
  yrs <- bz_period_years(ver$period, YEAR_MIN, YEAR_MAX)
  bz_build_ts(df_master, bz_plume_area, plume_col, "Annual", combo$Lag,
              as.character(combo$Basin_level), combo$Basin_FID, agg_choice, BZ_PLUME_SOURCE,
              all_ref_level, yrs[1], yrs[2], plume_days = bz_plume_days, plume_norm = ver$norm)
}
# r de Pearson, MIC (si minerva esta instalado; alpha = 0.6 como en el grid search) y n de los anios con dato valido
live_metrics <- function(res) {
  if (is.null(res) || is.null(res$joined)) return(list(n = 0L, r = NA_real_, mic = NA_real_))
  d <- res$joined; ok <- is.finite(d$plume_val) & is.finite(d$lobster_val)
  x <- d$plume_val[ok]; y <- d$lobster_val[ok]; n <- length(x)
  varia <- n >= 3 && sd(x) > 0 && sd(y) > 0
  list(n = n, r = if (varia) cor(x, y) else NA_real_,
       mic = if (HAS_MINERVA && varia && n >= 4) tryCatch(minerva::mine(x, y, alpha = 0.6)$MIC, error = function(e) NA_real_) else NA_real_)
}

# ── ¿La tabla del grid search sigue al dia? ──
# Antes bastaba con que core_functions_freq.R tuviera fecha mas nueva que grid_search_filtered.rds para mostrar el aviso,
# aunque el cambio no tocara el calculo (un comentario, un ajuste de graficos). Ahora, si la fecha es mas nueva, la app
# RECALCULA una muestra de filas (las 20 de mayor MIC + 30 al azar) con las funciones actuales y compara n y r:
#   - coinciden todas -> la tabla esta al dia: no hay aviso
#   - alguna difiere  -> aviso con cuantas difieren y como regenerarla
# El resultado se guarda en grid_check_stamp.rds (huella de los dos archivos), asi el chequeo corre una sola vez por cambio.
# En shinyapps.io no se evalua (las fechas de los archivos las pone el servidor; el script de deploy ya lo revisa).
GRID_CHECK <- list(status = "ok", n_checked = 0L, n_bad = 0L)
if (!ON_SHINYAPPS) {
  t_rds <- file.info(GRID_RDS)$mtime; t_core <- file.info(CORE_R)$mtime
  if (!is.na(t_rds) && !is.na(t_core) && t_core > t_rds) {
    key   <- paste(unname(tools::md5sum(c(GRID_RDS, CORE_R))), collapse = "_")
    old   <- tryCatch(readRDS(GRID_STAMP_RDS), error = function(e) NULL)
    if (!is.null(old) && identical(old$key, key)) {
      GRID_CHECK <- old$res
    } else {
      message("[grid check] core_functions_freq.R is newer than ", basename(GRID_RDS), ": re-checking a sample of rows with the current functions...")
      ok_rows <- which(is.finite(df_grid$r_pearson))
      set.seed(1)
      idx <- unique(c(head(ok_rows[order(-df_grid$MIC[ok_rows])], 20),
                      if (length(ok_rows)) ok_rows[sample.int(length(ok_rows), min(30, length(ok_rows)))]))
      done <- 0L; bad <- 0L
      for (i in idx) {
        m <- tryCatch(live_metrics(live_join(df_grid[i, ])), error = function(e) NULL)
        if (is.null(m)) next
        done <- done + 1L
        if (as.numeric(m$n) != as.numeric(df_grid$n[i]) || !isTRUE(abs(m$r - df_grid$r_pearson[i]) < 0.005)) bad <- bad + 1L
      }
      GRID_CHECK <- list(status = if (done < 10) "unverified" else if (bad == 0) "verified" else "stale", n_checked = done, n_bad = bad)
      try(saveRDS(list(key = key, res = GRID_CHECK), GRID_STAMP_RDS), silent = TRUE)
      message(sprintf("[grid check] %s: %d of %d re-computed rows differ from the table", GRID_CHECK$status, bad, done))
    }
  }
}
GRID_IS_STALE <- GRID_CHECK$status %in% c("stale", "unverified")


bz_basin_zones_sf <- tryCatch({
  g <- st_read(BASIN_ZONES_GPKG, quiet = TRUE)
  if (is.na(st_crs(g))) st_crs(g) <- 4326
  st_make_valid(g)
}, error = function(e) { message("Aviso: no se pudo cargar ", basename(BASIN_ZONES_GPKG), ": ", e$message); NULL })

bz_coast_sf <- tryCatch({
  g <- st_read(DOMAIN_GPKG, quiet = TRUE)
  if (is.na(st_crs(g))) st_crs(g) <- 4326
  st_make_valid(g)
}, error = function(e) NULL)

# ── LOGOS INSTITUCIONALES (arriba de la barra lateral; tamano y separacion en el PANEL DE CONTROL) ──
# 06_Logo (carpeta madre) es la fuente: la app busca ahi PRIMERO, asi que basta con reemplazar el archivo ahi.
# Orden: <GOM_MOTHER>/06_Logo -> ./logo (copia para shinyapps.io) -> ./www/logo. GOM_MOTHER se resuelve
# arriba subiendo desde la carpeta de la app, sin ninguna ruta fija de ninguna maquina.
# Cada logo se identifica por nombre ("gmri", "northeastern"; png/jpg/svg/webp). Cuando la carpeta madre esta
# disponible, ./logo se mantiene sincronizada con 06_Logo (si el archivo cambio se copia de nuevo), y la URL
# lleva "?v=" con la huella del archivo, asi el navegador nunca muestra un logo viejo en cache.
LOGO_BUNDLE <- normalizePath(app_path("logo"), mustWork = FALSE)
LOGO_DIRS <- unique(c(if (!is.na(GOM_MOTHER)) file.path(GOM_MOTHER, MOTHER_MARKER),
                      LOGO_BUNDLE, app_path("www", "logo")))
logo_files <- function(d, key) {
  f <- list.files(d, pattern = "\\.(png|jpe?g|svg|webp)$", ignore.case = TRUE, full.names = TRUE)
  f[grepl(key, basename(f), ignore.case = TRUE)]
}
find_logo <- function(key) {
  for (d in LOGO_DIRS[dir.exists(LOGO_DIRS)]) { f <- logo_files(d, key); if (length(f)) return(normalizePath(f[1])) }
  NA_character_
}
LOGO_KEYS  <- c(GMRI = "gmri", Northeastern = "northeastern")
LOGO_PATHS <- vapply(LOGO_KEYS, find_logo, "")
for (k in names(LOGO_PATHS)) {                                    # copia sincronizada dentro de la app (para el deploy)
  p <- LOGO_PATHS[[k]]
  if (is.na(p) || dirname(p) == LOGO_BUNDLE) next
  try({
    dir.create(LOGO_BUNDLE, showWarnings = FALSE)
    old <- logo_files(LOGO_BUNDLE, LOGO_KEYS[[k]]); dst <- file.path(LOGO_BUNDLE, basename(p))
    same <- file.exists(dst) && identical(unname(tools::md5sum(dst)), unname(tools::md5sum(p)))
    if (!same) { file.remove(old[file.exists(old)]); file.copy(p, dst, overwrite = TRUE); message("[logo] ", k, ": ./logo updated from ", p) }
  }, silent = TRUE)
}
LOGO_SRC <- character(0)
for (k in names(LOGO_PATHS)) if (!is.na(LOGO_PATHS[[k]])) {
  addResourcePath(paste0("logo_", tolower(k)), dirname(LOGO_PATHS[[k]]))
  LOGO_SRC[k] <- paste0("logo_", tolower(k), "/", URLencode(basename(LOGO_PATHS[[k]])), "?v=", substr(unname(tools::md5sum(LOGO_PATHS[[k]])), 1, 8))
  message("[logo] ", k, " served from: ", LOGO_PATHS[[k]])
}

BZ_MAP_COLORS <- c("#1565C0","#C62828","#2E7D32","#E65100","#4A148C","#00695C","#4E342E")
BZ_MODEL_COLORS <- c("GOM3 (2002-2016)" = "#1565C0", "Fine mesh (2017-2023)" = "#E65100")

# ── FUNCIONES DE APOYO PARA LA UI (mapa + scatter) ────────
build_basin_map <- function(level, highlight_fid) {
  # Mapas base SIN API key (Esri y OpenStreetMap son de uso libre); el
  # usuario cambia entre ellos con el control de capas (arriba a la izquierda).
  m <- leaflet() |>
    addProviderTiles("Esri.OceanBasemap",   group = "Esri Ocean")      |>
    addProviderTiles("Esri.WorldImagery",   group = "Esri Satellite")  |>
    addProviderTiles("Esri.WorldGrayCanvas", group = "Esri Gray")      |>
    addProviderTiles("OpenStreetMap.Mapnik", group = "OpenStreetMap")  |>
    addProviderTiles("CartoDB.Positron",    group = "Carto Light")     |>
    addLayersControl(baseGroups = c("Esri Ocean", "Esri Satellite", "Esri Gray", "OpenStreetMap", "Carto Light"),
                     options = layersControlOptions(collapsed = TRUE), position = "topleft") |>
    setView(lng = -68, lat = 44, zoom = 6)
  if (!is.null(bz_coast_sf)) {
    m <- tryCatch(m |> addPolygons(data = bz_coast_sf, fillColor = "transparent",
                                   color = "#444", weight = 1.5, opacity = 0.6, dashArray = "5 3"),
                  error = function(e) m)
  }
  
  if (is.null(bz_basin_zones_sf) || level == BZ_ALL_LEVEL_VALUE) {
    if (!is.null(bz_basin_zones_sf)) {
      z_all <- bz_basin_zones_sf |> filter(level == all_ref_level) |>
        mutate(lid = paste0(all_ref_level, "|", basin_fid))
      m <- m |> addPolygons(data = z_all, layerId = ~lid, fillColor = "#1565C0", fillOpacity = 0.35,
                            color = "#1565C0", weight = 1.5, opacity = 0.8,
                            highlightOptions = highlightOptions(weight = 3, color = "#FFD600", bringToFront = FALSE),
                            label = ~paste0("Basin FID ", basin_fid, " (click to select)"))
    }
    return(m |> addControl(html = "<b>Whole domain</b> (sum across all basins)", position = "topright"))
  }
  
  z_lvl <- bz_basin_zones_sf |> filter(level == !!level)
  if (nrow(z_lvl) == 0) {
    return(m |> addControl(html = sprintf("<i>No basin polygons found for level '%s'</i>", level),
                           position = "topright"))
  }
  bs <- sort(unique(z_lvl$basin_fid))
  map_col <- function(fid) BZ_MAP_COLORS[(which(bs == fid)[1] - 1) %% length(BZ_MAP_COLORS) + 1]
  z_lvl <- z_lvl |> mutate(fill_col = vapply(basin_fid, map_col, character(1)),
                           lid = paste0(!!level, "|", basin_fid))
  m <- m |> addPolygons(data = z_lvl, layerId = ~lid, fillColor = ~fill_col, fillOpacity = 0.45, color = "#333333",
                        weight = 1.5, opacity = 0.8,
                        highlightOptions = highlightOptions(weight = 3, color = "#FFD600", bringToFront = FALSE),
                        label = ~paste0("Basin FID ", basin_fid, " (click to select)"))
  z_hi <- z_lvl |> filter(basin_fid == highlight_fid)
  if (nrow(z_hi) > 0) m <- m |> addPolygons(data = z_hi, fillColor = "#FFD600", fillOpacity = 0.55,
                                            color = "#FFD600", weight = 4, opacity = 1)
  m
}

make_freq_scatter <- function(res, plume_lbl, metric_type = "MIC", normalize = FALSE, lag = 0) {
  if (is.null(res) || is.null(res$joined) || nrow(res$joined) < 3) return(NULL)
  d <- res$joined
  d <- d[is.finite(d$plume_val) & is.finite(d$lobster_val), , drop = FALSE]   # anios sin dato valido no se dibujan
  if (nrow(d) < 3) return(NULL)
  d$Year <- as.integer(format(d$period_date, "%Y"))
  # modelo del anio de PLUMA (el anio de langosta menos el lag)
  d$model <- ifelse(d$Year - round(lag) <= BZ_MODEL_SPLIT_YEAR, "GOM3 (2002-2016)", "Fine mesh (2017-2023)")
  # El texto al pasar el mouse SIEMPRE muestra los valores REALES (sin
  # normalizar) -- normalize solo cambia donde cae el punto en el
  # grafico, no lo que se lee en el tooltip.
  d$tt <- paste0("Settlement year: ", d$Year, " (plume year ", d$Year - round(lag), ", ", d$model, ")<br>", plume_lbl, ": ", round(d$plume_val, 3),
                 "<br>Settlement Freq: ", round(d$lobster_val, 1))
  
  # r de Pearson NO cambia con la escala de los ejes (es invariante a
  # cualquier reescalado lineal) -- normalizar es solo una ayuda VISUAL
  # para comparar mas facil entre combinaciones distintas, no cambia
  # ningun numero de la tabla.
  x_lbl <- plume_lbl
  y_lbl <- "Settlement frequency (Freq)"
  if (normalize) {
    x_rng0 <- range(d$plume_val, na.rm = TRUE); x_span0 <- diff(x_rng0)
    y_rng0 <- range(d$lobster_val, na.rm = TRUE); y_span0 <- diff(y_rng0)
    d$plot_x <- if (is.finite(x_span0) && x_span0 > 0) (d$plume_val - x_rng0[1]) / x_span0 else d$plume_val
    d$plot_y <- if (is.finite(y_span0) && y_span0 > 0) (d$lobster_val - y_rng0[1]) / y_span0 else d$lobster_val
    x_lbl <- paste0(plume_lbl, " [0-1]")
    y_lbl <- "Settlement frequency [0-1]"
  } else {
    d$plot_x <- d$plume_val
    d$plot_y <- d$lobster_val
  }
  
  # Etiquetas de ano SIN solaparse: cada etiqueta se coloca (en pixeles
  # aproximados) en la posicion libre mas cercana a su punto, evitando
  # otras etiquetas y otros puntos; si queda lejos se une con una linea fina.
  lbl_off <- bz_label_offsets(d$plot_x, d$plot_y)
  d$lbl <- as.character(d$Year)
  
  p <- plot_ly() |>
    add_trace(data = d, x = ~plot_x, y = ~plot_y, type = "scatter", mode = "markers",
              color = ~model, colors = BZ_MODEL_COLORS,
              marker = list(size = 9, opacity = 0.85, line = list(color = "white", width = 1)),
              hovertext = ~tt, hoverinfo = "text", showlegend = TRUE)
  year_annotations <- lapply(seq_len(nrow(d)), function(i) {
    list(x = d$plot_x[i], y = d$plot_y[i], text = d$lbl[i], xref = "x", yref = "y",
         # showarrow debe ser TRUE siempre: con FALSE plotly ignora ax/ay y deja
         # el texto encima del punto. La linea guia solo se ve si la etiqueta
         # quedo lejos (si no, arrowcolor transparente).
         showarrow = TRUE, arrowhead = 0, arrowwidth = 0.6,
         arrowcolor = if (lbl_off$leader[i]) "#999999" else "rgba(0,0,0,0)",
         standoff = 5, startstandoff = 0,
         ax = lbl_off$dx[i], ay = lbl_off$dy[i], axref = "pixel", ayref = "pixel",
         xanchor = "center", yanchor = "middle", font = list(size = 10, color = "#333"))
  })
  
  x_rng <- range(d$plot_x, na.rm = TRUE)
  x_varies <- is.finite(diff(x_rng)) && diff(x_rng) > 0
  
  # Que curva de tendencia se dibuja depende de que metrica se esta
  # usando para ordenar el ranking (input$metric_sel, ver server) --
  # mostrar SIEMPRE ambas (lm + LOESS) confundia: r de Pearson mide
  # ajuste a una RECTA (lm es lo relevante), MIC capta relacion NO
  # lineal (LOESS es lo relevante) -- se dibuja solo la que corresponde
  # a la metrica que el usuario eligio para priorizar.
  show_lm    <- metric_type == "abs_r"
  show_loess <- metric_type == "MIC"
  
  if (show_lm && x_varies && nrow(d) >= 4) {
    fit_lm <- tryCatch(lm(plot_y ~ plot_x, data = d), error = function(e) NULL)
    if (!is.null(fit_lm)) {
      xs <- seq(x_rng[1], x_rng[2], length.out = 40)
      ys <- tryCatch(predict(fit_lm, newdata = data.frame(plot_x = xs)), error = function(e) rep(NA, 40))
      p <- p |> add_trace(x = xs, y = ys, type = "scatter", mode = "lines", name = "Linear trend (lm)",
                          line = list(color = "#333", width = 1.5, dash = "dash"), hoverinfo = "skip")
    }
  }
  
  # LOESS -- la curva que representa la relacion NO lineal que MIC
  # capta y que lm() (solo lineal) no puede mostrar. Con n tan chico
  # (5-8 puntos) esta curva puede ser inestable -- se muestra igual,
  # ya que es justamente lo que hace visible por que un MIC alto no
  # implica una recta clara (ver banner de advertencia de la app).
  if (show_loess && x_varies && nrow(d) >= 5) {
    fit_loess <- tryCatch(loess(plot_y ~ plot_x, data = d, span = 1, family = "symmetric"),
                          error = function(e) NULL)
    if (!is.null(fit_loess)) {
      xs <- seq(x_rng[1], x_rng[2], length.out = 60)
      ys <- tryCatch(predict(fit_loess, newdata = data.frame(plot_x = xs)), error = function(e) rep(NA, 60))
      loess_d <- data.frame(xs = xs, ys = ys) |> filter(is.finite(ys))
      if (nrow(loess_d) >= 3) {
        p <- p |> add_trace(data = loess_d, x = ~xs, y = ~ys, type = "scatter", mode = "lines",
                            name = "LOESS (non-linear / MIC)",
                            line = list(color = "#E65100", width = 2), hoverinfo = "skip")
      }
    }
  }
  
  # Una sola lista de anotaciones (evita que un segundo layout() pise
  # a un primero -- plotly REEMPLAZA la lista de anotaciones entera en
  # cada llamada a layout(), no la combina). MIC/r/n YA se muestran en
  # las insignias arriba del mapa -- no se repiten aca adentro para no
  # amontonar texto en un espacio chico.
  annotations <- year_annotations
  if (!x_varies) {
    annotations <- c(year_annotations, list(list(
      text = sprintf("%s is constant across these years (%.3f) -- no trend line can be drawn.",
                     plume_lbl, mean(d$plume_val, na.rm = TRUE)),
      xref = "paper", yref = "paper", x = 0.5, y = -0.22, xanchor = "center", yanchor = "top",
      showarrow = FALSE, font = list(size = 10, color = "#B23A48"))))
  }
  
  # Margen inferior generoso (110px) para que entren, sin pisarse: el
  # titulo del eje X, despues la leyenda (lm/LOESS), y -- solo si
  # plume_lbl no varia -- el aviso de "valor constante" debajo de todo.
  p |> layout(
    xaxis = list(title = list(text = x_lbl, standoff = 12), automargin = TRUE, zeroline = FALSE),
    yaxis = list(title = list(text = y_lbl, standoff = 12), automargin = TRUE, zeroline = FALSE),
    # Leyenda ARRIBA del grafico (fuera del area de puntos y lejos del titulo del eje X)
    legend = list(orientation = "h", x = 0.5, xanchor = "center", y = 1.14, yanchor = "bottom",
                  font = list(size = 10), tracegroupgap = 4),
    hovermode = "closest",
    annotations = annotations,
    margin = list(t = 60, b = 80, l = 70, r = 30))
}

# ── Colocacion de etiquetas sin solapamiento (base R) ──────────
# x, y en unidades de datos; W/H = tamano aproximado del area de graficos en px.
bz_label_offsets <- function(x, y, W = 640, H = 300, lw = 30, lh = 13, pr = 6) {
  n <- length(x)
  if (n == 0 || !all(is.finite(x)) || !all(is.finite(y)))
    return(data.frame(dx = rep(0, n), dy = rep(-13, n), leader = rep(FALSE, n)))
  xs <- diff(range(x, na.rm = TRUE)); ys <- diff(range(y, na.rm = TRUE))
  if (!is.finite(xs) || xs <= 0) xs <- 1
  if (!is.finite(ys) || ys <= 0) ys <- 1
  px <- (x - min(x, na.rm = TRUE)) / xs * W
  py <- (max(y, na.rm = TRUE) - y) / ys * H           # y hacia abajo, como plotly (ay)
  rad <- c(13, 22, 34, 48, 64)
  ang <- seq(90, 90 + 315, by = 45) * pi / 180         # primero arriba, luego en circulo
  cand <- do.call(rbind, lapply(rad, function(r) cbind(r = r, dx = r * cos(ang), dy = -r * sin(ang))))
  # mas apiñados primero
  dens <- vapply(seq_len(n), function(i) sum(sqrt((px - px[i])^2 + (py - py[i])^2) < 45) - 1, 0)
  ord <- order(-dens)
  bx <- rep(NA_real_, n); by <- rep(NA_real_, n)
  ov <- function(cx1, cy1, w1, h1, cx2, cy2, w2, h2) {
    pmax(0, (w1 + w2) / 2 - abs(cx1 - cx2)) * pmax(0, (h1 + h2) / 2 - abs(cy1 - cy2))
  }
  dx_out <- numeric(n); dy_out <- numeric(n); leader <- logical(n)
  for (i in ord) {
    best <- Inf; bj <- 1
    for (j in seq_len(nrow(cand))) {
      cx <- px[i] + cand[j, "dx"]; cy <- py[i] + cand[j, "dy"]
      cost <- cand[j, "r"] * 0.15
      placed <- which(!is.na(bx))
      if (length(placed)) cost <- cost + 3 * sum(ov(cx, cy, lw, lh, bx[placed], by[placed], lw, lh))
      cost <- cost + 3 * sum(ov(cx, cy, lw, lh, px, py, 2 * pr, 2 * pr))   # no tapar ningun punto
      if (cx - lw / 2 < -30 || cx + lw / 2 > W + 30) cost <- cost + 5000
      if (cy - lh / 2 < -20 || cy + lh / 2 > H + 20) cost <- cost + 5000
      if (cost < best) { best <- cost; bj <- j }
    }
    dx_out[i] <- cand[bj, "dx"]; dy_out[i] <- cand[bj, "dy"]
    bx[i] <- px[i] + dx_out[i]; by[i] <- py[i] + dy_out[i]
    leader[i] <- cand[bj, "r"] > 22
  }
  data.frame(dx = dx_out, dy = dy_out, leader = leader)
}

# ── UI ─────────────────────────────────────────────────────
# Alto comun de los dos paneles (tabla | mapa+scatter). Cambia solo este numero
# si quieres paneles mas altos o mas bajos; la tabla se ajusta sola.
PANE_H   <- 780   # px, alto del cuerpo de cada panel
TABLE_SY <- PANE_H - 110   # px de la zona con scroll de la tabla (resto: buscador e info)
MAP_H    <- 270
SCAT_H   <- PANE_H - MAP_H - 150

# Paleta (una sola, igual que el visor de plumas pero con el morado propio de LobsterFreq)
INK <- "#1F2340"; MUTED <- "#667085"; LINE <- "#E4E7EC"; BG <- "#F5F6FA"; ACCENT <- "#5B4BB7"; ACCENT2 <- "#E65100"
FONT <- font_collection("Inter", "system-ui", "-apple-system", "Segoe UI", "Roboto", "Helvetica Neue", "Arial", "sans-serif")
theme <- bs_theme(version = 5, bg = "#FFFFFF", fg = INK, primary = ACCENT, secondary = MUTED,
                  base_font = FONT, heading_font = FONT, "border-radius" = "0.6rem")
options(spinner.color = ACCENT, spinner.type = 8, spinner.size = 0.7)

css <- paste0("
  body,.bslib-page-sidebar{background:", BG, "}
  .app-head{display:flex;align-items:center;justify-content:space-between;gap:12px;width:100%}
  .app-head .ttl{font-weight:800;color:", INK, ";letter-spacing:-.01em} .app-head .sub{font-weight:400;color:", MUTED, "}
  .btn-about{border-radius:999px;padding:3px 14px;font-size:13px}
  /* barra lateral: logos arriba, autores debajo, filtros */
  .side-logos{display:flex;flex-wrap:wrap;align-items:center;justify-content:flex-start;column-gap:", LOGO_GAP_PX, "px;row-gap:8px;padding:2px 2px 12px;margin-bottom:10px;border-bottom:1px solid ", LINE, "}
  .side-logo{display:block;min-width:0;width:auto;height:", LOGO_HEIGHT_PX, "px;max-width:100%;object-fit:contain}
  .inst-name{font-weight:700;color:", INK, ";font-size:12px;line-height:1.35}
  .credits{font-size:12px;line-height:1.45;color:", INK, ";padding-bottom:10px;margin-bottom:10px;border-bottom:1px solid ", LINE, "}
  .credits .lbl,.sec{font-size:11px;font-weight:700;letter-spacing:.08em;text-transform:uppercase;color:", MUTED, ";margin-bottom:6px}
  .credits .who{margin-bottom:8px} .credits .who:last-child{margin-bottom:0} .credits .nm{font-weight:600}
  .credits a{color:", ACCENT, ";text-decoration:none;word-break:break-all} .credits a:hover{text-decoration:underline}
  .sidebar .shiny-input-container{margin-bottom:10px}
  .sidebar .control-label{font-size:12px;font-weight:600;color:", INK, "}
  .hint{font-size:11.5px;color:", MUTED, ";line-height:1.45;margin-top:4px}
  .btn-wide{width:100%}
  /* indicadores */
  .vb{background:#fff!important;color:", INK, "!important;border:1px solid ", LINE, ";border-left-width:5px;border-radius:12px;box-shadow:none}
  .vb .value-box-title{color:", MUTED, "!important;font-size:11.5px;font-weight:700;text-transform:uppercase;letter-spacing:.06em}
  .vb .value-box-value{color:", INK, "!important;font-weight:800;font-size:1.6rem}
  .vb-a{border-left-color:", ACCENT, "} .vb-b{border-left-color:#2E7D32} .vb-c{border-left-color:#0D47A1} .vb-d{border-left-color:", ACCENT2, "}
  /* tarjetas */
  .card{background:#fff;border:1px solid ", LINE, ";border-radius:12px;box-shadow:0 1px 2px rgba(16,24,40,.04)}
  .card-header{background:#fff;color:", INK, ";font-weight:700;border-bottom:1px solid ", LINE, "}
  .c-head{display:flex;flex-wrap:wrap;align-items:baseline;gap:4px 12px} .c-hint{font-weight:400;font-size:12px;color:", MUTED, "}
  .pane-body{height:", PANE_H, "px;overflow-y:auto;overflow-x:hidden}
  /* avisos */
  .notes{background:#fff;border:1px solid ", LINE, ";border-left:4px solid ", ACCENT2, ";border-radius:12px;padding:10px 16px;font-size:12.5px;color:#5D4037;line-height:1.5}
  .notes summary{cursor:pointer;font-weight:700;outline:none;color:", INK, "} .notes p{margin:8px 0 0 0}
  .stale-banner{background:#FFF4F2;border:1px solid #F7C9C1;border-left:4px solid #C62828;border-radius:12px;padding:10px 16px;font-size:12.5px;color:#7A1C1C;line-height:1.5}
  .stale-banner code{background:#fff;color:#7A1C1C}
  /* combinacion elegida */
  .combo-desc{font-size:13px;color:", INK, ";margin-bottom:8px;line-height:1.5}
  .opt-badge{color:#fff;border-radius:999px;padding:3px 11px;font-size:12px;font-weight:700;margin-right:6px;display:inline-block;margin-bottom:4px}
  .badge-n{font-size:12px;color:", MUTED, "}
  .live-note{font-size:11.5px;color:#7A1C1C;background:#FFF4F2;border-radius:8px;padding:4px 8px;margin:2px 0 6px;display:inline-block}
  .norm-line{font-size:12px;color:", MUTED, ";margin:6px 0 0 0} .norm-line .checkbox{margin:0}
  /* tabla */
  table.dataTable.compact tbody td{padding:5px 8px;font-size:12px}
  table.dataTable thead th{font-size:12px;color:", INK, "}
  table.dataTable tbody tr.selected>*{box-shadow:inset 0 0 0 9999px rgba(91,75,183,.85)!important;color:#fff!important}
  .dataTables_wrapper .dataTables_filter,.dataTables_wrapper .dataTables_info{font-size:12px;color:", MUTED, "}
  .dataTables_wrapper .dataTables_filter input{border:1px solid ", LINE, ";border-radius:8px;padding:3px 8px}
  /* pie */
  .inst-copy{text-align:center;font-size:12px;color:", MUTED, ";padding:14px 0 10px;border-top:2px solid ", ACCENT, ";margin-top:6px}
")

logos_ui <- div(class = "side-logos",
                if (length(LOGO_SRC)) lapply(names(LOGO_SRC), function(k) tags$img(src = LOGO_SRC[[k]], alt = k, title = k, class = "side-logo"))
                else tags$span(class = "inst-name", "Gulf of Maine Research Institute · Northeastern University"),
                if (length(LOGO_SRC) && length(LOGO_SRC) < 2) tags$small(style = paste0("color:", MUTED),
                                                                         paste0("Logo not found: ", paste(setdiff(c("GMRI", "Northeastern"), names(LOGO_SRC)), collapse = ", "))))

credits_ui <- div(class = "credits",
                  div(class = "lbl", "Developed by"),
                  div(class = "who", div(class = "nm", "Iván Felipe Benavides-Martinez"),
                      tags$a(href = "mailto:ivanbenavides@udd.cl", "ivanbenavides@udd.cl")),
                  div(class = "who", div(class = "nm", "Cristiam Victoriano Portilla-Cabrera"),
                      tags$a(href = "mailto:cvportillac@unal.edu.co", "cvportillac@unal.edu.co")))

stale_ui <- if (GRID_IS_STALE) div(class = "stale-banner",
                                   tags$b(if (GRID_CHECK$status == "stale") "The ranking table is out of date. " else "The ranking table could not be checked. "),
                                   if (GRID_CHECK$status == "stale")
                                     sprintf("%d of %d sampled combinations give a different n or r with the current calculation functions, so the table order and its MIC/r may be off. ",
                                             GRID_CHECK$n_bad, GRID_CHECK$n_checked)
                                   else "core_functions_freq.R is newer than grid_search_filtered.rds and the automatic re-check did not run. ",
                                   "The badges and the scatter on the right are always recalculated live, so they are correct. To refresh the table, run ",
                                   tags$code("01_Codes/02_Codes_Plumes_Lobster/05_grid_search_correlations.R"), " and ", tags$code("06_prepare_grid_search_data.R"),
                                   ", then restart the app.")

ui <- page_sidebar(
  title = div(class = "app-head",
              tags$span(class = "ttl", "LobsterFreq", tags$span(class = "sub", " · river plume × lobster settlement explorer")),
              actionButton("info_btn", HTML("&#9432;&nbsp; How to read"), class = "btn-sm btn-outline-secondary btn-about")),
  window_title = "LobsterFreq · Plume × Lobster Settlement", theme = theme, fillable = FALSE,
  tags$head(
    tags$script(HTML("
      Shiny.addCustomMessageHandler('dt_scroll', function(msg) {
        var t = $('#top_table table.dataTable').DataTable();
        if (t && t.scroller) t.scroller.toPosition(Math.max(0, msg.row - 3));
      });
    ")),
    tags$style(HTML(css))),
  sidebar = sidebar(
    width = 300, bg = "#FFFFFF",
    logos_ui,                       # 1) logos institucionales (mismo lugar y tamano que el visor de plumas)
    credits_ui,                     # 2) autores
    div(class = "sec", "Filters"),  # 3) filtros
    selectInput("version_sel", "Series version", choices = BZ_VERSIONS, selected = "all|zmodel", width = "100%"),
    selectInput("metric_sel", "Sort by", choices = c("MIC" = "MIC", "Pearson r (absolute)" = "abs_r"), selected = "MIC", width = "100%"),
    selectInput("level_filter", "Basin level",
                choices = c("All levels" = "__all__", setNames(c(BZ_ALL_LEVEL_VALUE, setdiff(levels_avail, "lev04")),
                                                               c("Whole domain", paste0("Basin (", setdiff(levels_avail, "lev04"), ")")))),
                selected = "__all__", width = "100%"),
    downloadButton("download_table", "Download table (CSV)", class = "btn-sm btn-outline-primary btn-wide"),
    div(class = "hint", "Click a row in the table or a basin on the map: table, map and scatter stay linked.")
  ),
  stale_ui,
  layout_columns(col_widths = c(3, 3, 3, 3), fill = FALSE,
                 value_box("Combinations shown", textOutput("v_ncomb"), class = "vb vb-a"),
                 value_box("Settlement years", sprintf("%d–%d", YEAR_MIN, YEAR_MAX), class = "vb vb-b"),
                 value_box("Max paired years", MAX_N_OBSERVED, class = "vb vb-c"),
                 value_box("Low / insufficient confidence", paste0(SHARE_LOW, "%"), class = "vb vb-d")),
  tags$details(class = "notes",
               tags$summary("Read before interpreting: two models in one series (2016/2017) and few years per combination"),
               tags$p(tags$b("Two models in one series: "),
                      "plumes come from FVCOM salinity, GOM3 coarse mesh (2002-2016) and NECOFS fine mesh (2017-2023). In the Cape Cod river mouths tested, the fine mesh ",
                      "accepts plume seeds about four times more often than GOM3 (it is not a mesh-size effect: averaging the fine salinity onto the coarse nodes does not change it), ",
                      "so absolute plume areas are not comparable across 2016/2017. Use \"z-score within model\" or the single-model versions, and read the points colour-coded by model in the scatter."),
               tags$p(tags$b("Limited data: "), sprintf(
                 "VAST settlement years %d-%d; at most %d paired years per combination, and %d%% of the combinations are in the \"Low\" or \"Insufficient\" confidence tiers (n < 30). ",
                 YEAR_MIN, YEAR_MAX, MAX_N_OBSERVED, SHARE_LOW),
                 "Treat MIC/r as exploratory: with this few points an algorithm can often find a curve that fits well by chance alone.")),
  layout_columns(col_widths = c(6, 6), fill = FALSE,
                 card(card_header(div(class = "c-head", "Ranked combinations", tags$span(class = "c-hint", "click a row to view it"))),
                      card_body(div(class = "pane-body", withSpinner(DTOutput("top_table"))))),
                 card(card_header(div(class = "c-head", "Selected combination", tags$span(class = "c-hint", "basin map and real-data scatter"))),
                      card_body(div(class = "pane-body",
                                    uiOutput("selection_status"),
                                    uiOutput("combo_description"),
                                    uiOutput("combo_metrics"),
                                    withSpinner(leafletOutput("map_combo", height = MAP_H)),
                                    div(class = "norm-line",
                                        checkboxInput("normalize_axes", "Normalize axes to [0-1] (r/MIC unchanged; easier to compare)", value = FALSE)),
                                    withSpinner(plotlyOutput("scatter_combo", height = SCAT_H)))))),
  tags$footer(class = "inst-copy",
              HTML(paste0(
                "Developed with the Gulf of Maine Research Institute (GMRI) and Northeastern University<br>",
                "&copy; ", format(Sys.Date(), "%Y"),
                " LobsterFreq &mdash; released under the MIT License<br>",
                "Cite as: Benavides-Martínez, Mills &amp; Portilla-Cabrera (2026). ",
                "<a href='https://doi.org/10.5281/zenodo.24661710' target='_blank' rel='noopener'>doi.org/10.5281/zenodo.24661710</a>",
                " &middot; ",
                "<a href='https://github.com/FelipeBenavidesMz/plume-lobster-settlement' target='_blank' rel='noopener'>source code</a>")))
)

# ── SERVER ─────────────────────────────────────────────────
server <- function(input, output, session) {
  
  # ── Ventana de informacion (como se hizo + como interpretarlo) ──
  observeEvent(input$info_btn, {
    showModal(modalDialog(
      title = "How to read this app", size = "l", easyClose = TRUE, footer = modalButton("Close"),
      tags$div(style = "font-size:13px;line-height:1.55",
               tags$h4("What it answers"),
               tags$p("Whether years with more (or differently shaped) river plume in a basin coincide with higher lobster settlement in the same basin. ",
                      "It is a screening tool: it ranks thousands of combinations by how well the two yearly series move together."),
               tags$h4("Table, map and scatter are linked"),
               tags$p("Click a row in the table, or click a basin on the map: the other one follows and the scatter updates. ",
                      "Clicking a basin keeps the current plume variable, lag and Sum/Mean when that combination exists for the basin; otherwise it picks the best-ranked row of that basin."),
               tags$h4("How it was built"),
               tags$ul(
                 tags$li(tags$b("Plumes: "), "daily FVCOM salinity segmented into proximal and distal plume (2002-2023). GOM3 coarse mesh up to 2016, NECOFS fine mesh from 2017."),
                 tags$li(tags$b("Lobster: "), "VAST settlement frequency (Freq) per grid cell and year. Cells are assigned to a basin by centroid; Freq is summed per basin and year."),
                 tags$li(tags$b("Basins: "), "HydroBASINS watersheds extended to the sea as zones (levels 5-8: larger number = smaller basins). \"Whole domain\" sums everything."),
                 tags$li(tags$b("Yearly plume value: "), "daily plume areas are aggregated to one value per year (sum or mean over the days) and paired with that year's settlement."),
                 tags$li(tags$b("Grid search: "), "every combination of series version x basin level x basin x plume variable x lag x aggregation is scored.")),
               tags$h4("Series version"),
               tags$ul(
                 tags$li(tags$b("All years - raw: "), "plume values as they are. Mixes two models whose plume sizes are not comparable, so a jump at 2016/2017 can look like a relation."),
                 tags$li(tags$b("All years - z-score within model: "), "each yearly value is standardized within its own model (mean 0, sd 1 for GOM3 and for the fine mesh separately). Removes the model offset; keeps the year-to-year variability. Recommended default."),
                 tags$li(tags$b("GOM3 only (2002-2016) / Fine mesh only (2017-2023): "), "one model at a time. No model mixing, but fewer years (15 and 7).")),
               tags$h4("Plume variables, lag and aggregation"),
               tags$ul(
                 tags$li(tags$b("Proximal / Distal-only / Total area: "), "area (km2) of the near-mouth plume, the offshore part only, or both. ",
                         tags$b("Proximal-total ratio: "), "share of the plume that is proximal (shape, not size)."),
                 tags$li(tags$b("Lag: "), "years between the plume and the settlement. Lag 1 pairs the plume of year t-1 with the settlement of year t."),
                 tags$li(tags$b("Sum / Mean: "), "total or average of the daily values within the year. Sum and Mean usually give the same r because the number of days per year is nearly constant.")),
               tags$h4("Metrics and confidence"),
               tags$ul(
                 tags$li(tags$b("Pearson r: "), "strength and sign of a straight-line relation (-1 to 1). Sorted by absolute value."),
                 tags$li(tags$b("MIC: "), "0 to 1; also detects curved relations, but says nothing about direction. The orange LOESS curve goes with MIC; the dashed line goes with r."),
                 tags$li(tags$b("n: "), "paired years. ", tags$b("Confidence: "), "Insufficient (n < 5), Low (5-29), Moderate for r only (30-49), Adequate (50+). With one value per year n never exceeds 23, so everything is at best Low.")),
               tags$h4("How to interpret"),
               tags$ul(
                 tags$li("Look for relations that repeat across neighbouring basins, levels or lags, not for one top-ranked row."),
                 tags$li("Hundreds of combinations are tested on ~20 points: a high MIC or r can appear by chance."),
                 tags$li("Both settlement and plume may share a time trend or a model change, so compare the within-model versions and check whether the pattern holds inside each model (point colours)."),
                 tags$li("A single extreme year can drive r and MIC; check the scatter before trusting a number."),
                 tags$li("Association is not causation: plume area is an indicator of river input and coastal circulation, not a measured cause of larval settlement."))
      )))
  })
  
  df_ranked <- reactive({
    req(input$metric_sel)
    metric_col <- if (input$metric_sel == "MIC") "MIC" else "abs_r"
    req(input$version_sel)
    d <- df_grid |> filter(as.character(Series_version) == input$version_sel)
    if (metric_col == "abs_r") d <- d |> mutate(abs_r = abs(r_pearson))
    if (input$level_filter != "__all__") d <- d |> filter(as.character(Basin_level) == input$level_filter)
    d |>
      filter(!is.na(.data[[metric_col]])) |>
      arrange(desc(.data[[metric_col]])) |>
      mutate(Rank = row_number())
  })
  
  top_filtered <- reactive({
    # Sin tope aqui: el numero de filas visibles lo controla el "Show N entries" de la tabla
    df_ranked()
  })
  
  # Misma seleccion/orden de columnas para la tabla en pantalla Y para
  # la descarga -- una sola fuente de verdad, evita que se desincronicen.
  table_display <- reactive({
    d <- top_filtered()
    validate(need(nrow(d) > 0, "No combinations match this filter."))
    d |> select(Rank, Series_version, Basin_level, Basin_FID, Plume_variable, Lag, Plume_value, n, MIC, r_pearson)   # sin Confidence (sigue en la insignia de la combinacion)
  })
  
  output$top_table <- renderDT({
    # Scroller: scroll continuo dentro del panel (sin paginas, sin filas vacias abajo)
    datatable(table_display(), selection = "single", class = "compact stripe hover",
              extensions = "Scroller", rownames = FALSE,
              options = list(dom = "fti", scrollX = TRUE, scrollY = paste0(TABLE_SY, "px"), scroller = TRUE,
                             deferRender = TRUE, scrollCollapse = FALSE))
  })
  
  output$download_table <- downloadHandler(
    filename = function() sprintf("lobsterfreq_top_combinations_%s.csv", format(Sys.Date(), "%Y%m%d")),
    content = function(file) write_csv(table_display(), file)
  )
  
  # ── Sincronizacion mapa -> tabla ──
  # Click en una cuenca del mapa = seleccionar en la tabla la fila de ESA cuenca.
  # Se conservan variable de pluma, lag y Sum/Mean de la combinacion actual si
  # existen para esa cuenca; si no, se toma la fila mejor clasificada de la cuenca.
  observeEvent(input$map_combo_shape_click, {
    id <- input$map_combo_shape_click$id
    req(!is.null(id), nzchar(id))
    parts <- strsplit(id, "|", fixed = TRUE)[[1]]
    req(length(parts) == 2)
    d   <- top_filtered()
    cur <- selected_row()
    cand <- which(as.character(d$Basin_level) == parts[1] & as.character(d$Basin_FID) == parts[2])
    if (length(cand) == 0) {
      showNotification(sprintf("No ranked combination for basin %s at level %s with the current filters. Set Basin level to 'All levels' or to %s.",
                               parts[2], parts[1], parts[1]), type = "warning", duration = 6)
      return(invisible())
    }
    same <- cand[as.character(d$Plume_variable[cand]) == as.character(cur$Plume_variable) &
                   d$Lag[cand] == cur$Lag &
                   as.character(d$Plume_value[cand]) == as.character(cur$Plume_value)]
    idx <- if (length(same)) same[1] else cand[1]
    selectRows(dataTableProxy("top_table"), idx)
    session$sendCustomMessage("dt_scroll", list(row = idx))
  })
  
  selected_row <- reactive({
    d <- top_filtered()
    sel <- input$top_table_rows_selected
    if (is.null(sel) || length(sel) == 0 || sel[1] > nrow(d)) return(d[1, ])
    d[sel[1], ]
  })
  
  combo_result <- reactive({
    combo <- selected_row()
    validate(need(nrow(combo) > 0, "No combination selected."))
    tryCatch(live_join(combo), error = function(e) NULL)       # misma funcion que el chequeo de la tabla
  })
  output$v_ncomb <- renderText(format(nrow(df_ranked()), big.mark = ","))
  
  output$selection_status <- renderUI({
    sel <- input$top_table_rows_selected
    if (is.null(sel) || length(sel) == 0) {
      div(class = "opt-info-note", style = "font-size:11px;color:#777;margin-bottom:6px",
          "Showing the top-ranked combination. Click a row in the table or a basin on the map to view another one.")
    } else {
      div(style = "font-size:11px;color:#777;margin-bottom:6px",
          strong("Showing the combination selected in the table or on the map."))
    }
  })
  
  # Descripcion legible de la combinacion mostrada -- se actualiza con
  # selected_row(), que a su vez depende de input$top_table_rows_selected:
  # al hacer clic en cualquier fila de la tabla, esto (y el mapa, y el
  # scatter, que tambien dependen de selected_row()/combo_result())
  # se recalculan juntos automaticamente. Sin esto, solo se veian las
  # metricas (MIC/r/n) pero no CUAL combinacion las produjo.
  output$combo_description <- renderUI({
    combo <- selected_row()
    if (nrow(combo) == 0) return(NULL)
    level_txt <- if (as.character(combo$Basin_level) == BZ_ALL_LEVEL_VALUE) {
      "Whole domain"
    } else {
      sprintf("Basin level %s, FID %s", combo$Basin_level, combo$Basin_FID)
    }
    div(class = "combo-desc",
        tags$b(level_txt), " · ",
        as.character(combo$Plume_variable), " (", as.character(combo$Plume_value), ")",
        " · Lag ", combo$Lag, " year(s) · ", names(BZ_VERSIONS)[BZ_VERSIONS == as.character(combo$Series_version)])
  })
  
  # Insignias = valores recalculados EN VIVO con los mismos anios que dibuja el scatter (siempre coinciden con el grafico).
  # Si difieren de la tabla (tabla desactualizada) se avisa y se muestran los de la tabla al lado.
  output$combo_metrics <- renderUI({
    combo <- selected_row()
    if (nrow(combo) == 0) return(NULL)
    m <- tryCatch(live_metrics(combo_result()), error = function(e) NULL)
    mic <- if (!is.null(m) && is.finite(m$mic)) m$mic else combo$MIC
    r   <- if (!is.null(m) && is.finite(m$r)) m$r else combo$r_pearson
    n   <- if (!is.null(m) && m$n > 0) m$n else combo$n
    f3  <- function(v) if (is.finite(v)) sprintf("%.3f", v) else "–"
    differs <- !is.null(m) && (as.numeric(m$n) != as.numeric(combo$n) ||
                                 (is.finite(m$r) && is.finite(combo$r_pearson) && abs(m$r - combo$r_pearson) >= 0.005))
    badge <- function(label, val, color) tags$span(class = "opt-badge", style = paste0("background:", color), paste0(label, " = ", val))
    div(style = "margin-bottom:8px",
        badge("MIC", f3(mic), "#2E7D32"), badge("r", f3(r), "#0D47A1"),
        tags$span(class = "badge-n", paste0("n = ", n, " years (", combo$Confidence, ")")),
        if (differs) div(class = "live-note", sprintf("Recalculated live; the table says MIC %s, r %s, n %s (table out of date).",
                                                      f3(combo$MIC), f3(combo$r_pearson), combo$n)))
  })
  
  output$map_combo <- renderLeaflet({
    combo <- selected_row()
    validate(need(nrow(combo) > 0, ""))
    build_basin_map(as.character(combo$Basin_level), combo$Basin_FID)
  })
  
  output$scatter_combo <- renderPlotly({
    combo <- selected_row()
    res <- combo_result()
    validate(need(!is.null(res) && !is.null(res$joined) && nrow(res$joined) > 2,
                  "Not enough overlapping years between plume and settlement to plot this combination."))
    n_ok <- sum(is.finite(res$joined$plume_val) & is.finite(res$joined$lobster_val))
    validate(need(n_ok >= 3, sprintf(
      "Only %d year(s) with valid data for this combination: in the other years the plume variable is undefined (e.g. the basin has no plume) or there is no settlement record. At least 3 are needed for a scatter.", n_ok)))
    plume_lbl <- as.character(combo$Plume_variable)
    if (as.character(combo$Normalization) == "zmodel") plume_lbl <- paste0(plume_lbl, " (z-score within model)")
    p <- tryCatch(make_freq_scatter(res, plume_lbl, metric_type = input$metric_sel,
                                    normalize = isTRUE(input$normalize_axes), lag = combo$Lag),
                  error = function(e) NULL)
    validate(need(!is.null(p), "The scatter could not be drawn for this combination (too few valid years or a constant series). Pick another row or basin."))
    p
  })
}

shinyApp(ui, server)