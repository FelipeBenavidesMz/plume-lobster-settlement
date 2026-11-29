# ============================================================
# core_functions_freq.R   (GoM_LOBSTER_PLUMES / 02_Apps / APP_Lobster_freq)
# Funciones de calculo (sin Shiny/leaflet/sf). Se hace source() desde
# 05_grid_search_correlations.R y desde app.R -- NO reimplementar esta
# logica en otro lado.
#
# Una sola especie (langosta), una sola variable objetivo (Freq VAST,
# anual) y una sola agregacion temporal posible (Annual).
#
# Fuente de pluma: area diaria de pluma por zona cuenca->mar (proximal,
# distal sola, total) derivada de las plumas segmentadas con salinidad
# FVCOM/NECOFS 2002-2023 (basin_plume_area.csv + plume_days.csv).
#
# DISCONTINUIDAD DE MODELO (2016/2017): la serie de pluma une la malla
# gruesa GOM3 (2002-2016) y la malla fina NECOFS (2017-2023). Los dos
# modelos no dan la misma area absoluta de pluma (diagnostico en bocas y
# boyas), asi que se ofrecen tres maneras de tratarlo:
#   - Period "all"  : toda la serie (solo comparable con normalizacion)
#   - Period "gom3" : solo 2002-2016
#   - Period "fine" : solo 2017-2023
#   - plume_norm "zmodel" : z-score DENTRO de cada modelo (cada anio de
#     pluma se estandariza con la media y desviacion de los anios de su
#     propio modelo); pierde el nivel absoluto, conserva la variabilidad
#     entre anios de cada modelo.
# ============================================================
library(dplyr)
library(readr)
library(minerva)

BZ_ALL_LEVEL_VALUE <- "all"
BZ_FREQ_COL        <- "Freq"
BZ_PLUME_SOURCE    <- "fvcom"        # valor de plume_source en basin_plume_area.csv (lo escribe 04_basin_compute_plume_area.py)
BZ_MODEL_SPLIT_YEAR <- 2016          # ultimo anio de la malla gruesa GOM3; desde el siguiente, malla fina

BZ_TARGET_VARS <- c("Settlement frequency" = BZ_FREQ_COL)

BZ_PLUME_VARS <- c(
  "Proximal area"        = "basin_area_proximal_km2",
  "Distal-only area"     = "basin_area_distal_km2",
  "Total area"           = "basin_area_total_km2",
  "Proximal-total ratio" = "basin_ratio_prox_total"
)
BZ_PLUME_SUM_COLS <- c("basin_area_proximal_km2", "basin_area_distal_km2", "basin_area_total_km2")

BZ_LAG_CONFIG <- list(Annual = list(days_per_unit = 365))

# Versiones de la serie: "<periodo>|<normalizacion>". La normalizacion solo tiene
# sentido con "all" (r de Pearson y MIC no cambian con un reescalado lineal dentro de un solo modelo).
BZ_VERSIONS <- c(
  "All years - raw"                        = "all|raw",
  "All years - z-score within model"       = "all|zmodel",
  "GOM3 only (2002-2016)"                  = "gom3|raw",
  "Fine mesh only (2017-2023)"             = "fine|raw"
)

bz_split_version <- function(v) {
  p <- strsplit(as.character(v), "|", fixed = TRUE)[[1]]
  list(period = p[1], norm = p[2])
}

# Rango de anios (de pluma Y de langosta) para cada periodo
bz_period_years <- function(period, year_min, year_max) {
  switch(period,
         all  = c(year_min, year_max),
         gom3 = c(year_min, min(year_max, BZ_MODEL_SPLIT_YEAR)),
         fine = c(max(year_min, BZ_MODEL_SPLIT_YEAR + 1), year_max),
         c(year_min, year_max))
}

bz_basins_for_level <- function(bz_df_all, level) {
  if (level == BZ_ALL_LEVEL_VALUE) return(1L)
  col <- paste0("basin_fid_", level)
  sort(unique(na.omit(bz_df_all[[col]])))
}

bz_filter_basin <- function(df, level, basin_id, all_ref_level) {
  if (level == BZ_ALL_LEVEL_VALUE) {
    if (is.na(all_ref_level)) return(df[0, ])
    ref_col <- paste0("basin_fid_", all_ref_level)
    return(df |> filter(!is.na(.data[[ref_col]])))
  }
  fid_col <- paste0("basin_fid_", level)
  df |> filter(.data[[fid_col]] == basin_id)
}

# ── Umbrales de n (Bujang & Baharum 2016 para r; Reshef et al. 2011 / Albanese et al. 2018 para MIC) ──
MIN_N_ABSOLUTE <- 5
MIN_N_PEARSON  <- 30
MIN_N_MIC      <- 50

bz_confidence_level <- function(n) {
  if (is.na(n) || n < MIN_N_ABSOLUTE) return("Insufficient")
  if (n < MIN_N_PEARSON)              return("Low")
  if (n < MIN_N_MIC)                  return("Moderate (r only)")
  "Adequate"
}

bz_safe_stats <- function(x, y) {
  ok <- is.finite(x) & is.finite(y)
  n  <- sum(ok)
  if (n < MIN_N_ABSOLUTE) return(list(MIC = NA, r = NA, n = n, confidence = "Insufficient"))
  xv <- as.numeric(x[ok]); yv <- as.numeric(y[ok])
  # serie constante (p. ej. una cuenca sin pluma en ningun dia): no hay correlacion definida
  if (sd(xv) == 0 || sd(yv) == 0) return(list(MIC = NA, r = NA, n = n, confidence = bz_confidence_level(n)))
  tryCatch({
    r  <- round(cor(xv, yv, method = "pearson"), 3)
    mic_val <- tryCatch(round(mine(xv, yv, alpha = 0.6)$MIC, 3), error = function(e) NA_real_)
    list(MIC = mic_val, r = r, n = n, confidence = bz_confidence_level(n))
  }, error = function(e) list(MIC = NA, r = NA, n = n, confidence = "Insufficient"))
}

bz_add_period_cols <- function(df, unidad) {
  switch(unidad,
         Daily = df |> mutate(period_key = as.character(date), period_date = date),
         Weekly = df |> mutate(
           period_key  = sprintf("%04d-W%02d", Year, as.integer(format(date, "%V"))),
           period_date = as.Date(paste0(sprintf("%04d", Year), "-",
                                        sprintf("%02d", as.integer(format(date, "%V"))), "-1"), "%Y-%W-%u")),
         Monthly = df |> mutate(
           period_key  = sprintf("%04d-%02d", Year, Month),
           period_date = as.Date(paste0(sprintf("%04d-%02d", Year, Month), "-01"))),
         Seasonal = df |> mutate(
           bz_season = dplyr::case_when(
             Month %in% c(3,4,5)   ~ "Spring", Month %in% c(6,7,8)   ~ "Summer",
             Month %in% c(9,10,11) ~ "Fall",   Month %in% c(12,1,2)  ~ "Winter", TRUE ~ NA_character_),
           bz_season_month = dplyr::case_when(
             bz_season == "Spring" ~ "03", bz_season == "Summer" ~ "06",
             bz_season == "Fall"   ~ "09", bz_season == "Winter" ~ "12", TRUE ~ NA_character_),
           period_key  = paste0(Year, "-", bz_season),
           period_date = as.Date(paste0(Year, "-", bz_season_month, "-01"))),
         Annual = df |> mutate(period_key = as.character(Year), period_date = as.Date(paste0(Year, "-01-01")))
  )
}

# Cache de las series diarias por (nivel, cuenca): filtrar basin_plume_area.csv (millones de filas) en cada
# combinacion del grid search seria muy lento. Llamar bz_clear_cache() si se recarga basin_plume_area.csv en la misma sesion.
.bz_cache <- new.env(parent = emptyenv())
bz_clear_cache <- function() invisible(rm(list = ls(.bz_cache), envir = .bz_cache))

# Serie DIARIA de area de pluma (proximal, distal sola, total y razon) de una cuenca o del dominio completo.
# basin_plume_area.csv solo trae las filas con area > 0: si se pasa `plume_days` (plume_days.csv: date, has_data),
# los dias sin fila se completan con 0 (sin esto el promedio anual se calcularia solo sobre los dias CON pluma y
# quedaria sobreestimado).
bz_daily_plume <- function(bz_plume_area, level, basin_id, plume_source, all_ref_level, plume_days = NULL) {
  key <- paste(level, basin_id, all_ref_level, plume_source, !is.null(plume_days), sep = "||")
  if (exists(key, envir = .bz_cache, inherits = FALSE)) return(get(key, envir = .bz_cache, inherits = FALSE))

  if (level == BZ_ALL_LEVEL_VALUE) {
    if (is.na(all_ref_level)) return(NULL)
    d <- bz_plume_area |>
      filter(level == all_ref_level, plume_source == !!plume_source) |>
      group_by(date) |>
      summarise(area_proximal_km2 = sum(area_proximal_km2, na.rm = TRUE),
                area_distal_km2   = sum(area_distal_km2,   na.rm = TRUE),
                area_total_km2    = sum(area_total_km2,    na.rm = TRUE),
                .groups = "drop")
  } else {
    d <- bz_plume_area |>
      filter(level == !!level, basin_fid == basin_id, plume_source == !!plume_source) |>
      select(date, area_proximal_km2, area_distal_km2, area_total_km2)
  }

  if (!is.null(plume_days)) {
    d <- plume_days |>
      filter(has_data) |>
      select(date) |>
      left_join(d, by = "date") |>
      mutate(area_proximal_km2 = coalesce(area_proximal_km2, 0),
             area_distal_km2   = coalesce(area_distal_km2,   0),
             area_total_km2    = coalesce(area_total_km2,    0))
  }

  d <- d |>
    filter(!is.na(date)) |>
    mutate(
      basin_area_proximal_km2 = area_proximal_km2,
      basin_area_distal_km2   = area_distal_km2,
      basin_area_total_km2    = area_total_km2,
      basin_ratio_prox_total  = ifelse(area_total_km2 > 0, area_proximal_km2 / area_total_km2, NA_real_),
      Year  = as.integer(format(date, "%Y")), Month = as.integer(format(date, "%m")))
  assign(key, d, envir = .bz_cache)
  d
}

# Serie de pluma agregada por periodo (Annual) para una combinacion; aplica rango de anios, Sum/Mean,
# normalizacion (plume_norm = "zmodel": z-score del valor anual dentro de cada modelo, ver cabecera) y desfase (lag).
bz_build_plume_series_from_basin <- function(bz_plume_area, level, basin_id, plume_col, unidad,
                                             lag_units, plume_agg_choice, plume_source, all_ref_level,
                                             year_min = -Inf, year_max = Inf,
                                             plume_days = NULL, plume_norm = "raw") {
  if (is.null(bz_plume_area)) return(NULL)
  d <- bz_daily_plume(bz_plume_area, level, basin_id, plume_source, all_ref_level, plume_days)
  if (is.null(d)) return(NULL)
  d <- d |> filter(Year >= year_min, Year <= year_max)
  if (nrow(d) == 0) return(NULL)

  is_summable <- plume_col %in% BZ_PLUME_SUM_COLS
  agg_fn   <- if (is_summable && plume_agg_choice == "sum") sum else mean

  d_period <- d |>
    bz_add_period_cols(unidad) |>
    group_by(period_key, period_date) |>
    summarise(plume_val = agg_fn(.data[[plume_col]], na.rm = TRUE), .groups = "drop")

  if (unidad == "Annual" && identical(plume_norm, "zmodel")) {
    d_period <- d_period |>
      mutate(.mod = ifelse(as.integer(format(period_date, "%Y")) <= BZ_MODEL_SPLIT_YEAR, "gom3", "fine")) |>
      group_by(.mod) |>
      mutate(.n  = sum(is.finite(plume_val)),
             .sd = sd(plume_val, na.rm = TRUE),
             .mu = mean(plume_val, na.rm = TRUE),
             plume_val = ifelse(.n >= 3 & is.finite(.sd) & .sd > 0, (plume_val - .mu) / .sd, NA_real_)) |>
      ungroup() |>
      filter(is.finite(plume_val)) |>
      select(-.mod, -.n, -.sd, -.mu)
    if (nrow(d_period) == 0) return(NULL)
  }

  if (unidad == "Annual") {
    # desplazar por ANOS CALENDARIO enteros (no por 365 dias: se desalinea en bisiestos)
    d_period |>
      mutate(shift_year  = as.integer(format(period_date, "%Y")) + as.integer(round(lag_units)),
             period_date = as.Date(paste0(shift_year, "-01-01"))) |>
      select(-shift_year)
  } else {
    lag_days <- as.integer(round(lag_units * BZ_LAG_CONFIG[[unidad]]$days_per_unit))
    d_period |> mutate(period_date = period_date + lag_days)
  }
}

# Serie anual de Freq (suma sobre las celdas de la cuenca; "all" = suma sobre todas las cuencas del nivel de referencia)
bz_build_freq_series <- function(df, level, basin_id, all_ref_level, year_min = -Inf, year_max = Inf) {
  df_b <- df |>
    bz_filter_basin(level, basin_id, all_ref_level) |>
    filter(!is.na(Year)) |>
    filter(Year >= year_min, Year <= year_max)
  if (nrow(df_b) == 0) return(NULL)

  df_b |>
    group_by(Year) |>
    summarise(lobster_val = sum(.data[[BZ_FREQ_COL]], na.rm = TRUE), .groups = "drop") |>
    mutate(period_key = as.character(Year), period_date = as.Date(paste0(Year, "-01-01"))) |>
    select(period_key, period_date, lobster_val)
}

# Serie conjunta pluma x Freq. 'lobster_s' es opcional (se puede calcular una vez por cuenca y reutilizar).
bz_build_ts <- function(df, bz_plume_area, plume_col, unidad, lag_units,
                        level, basin_id, plume_agg_choice, plume_source, all_ref_level,
                        year_min = -Inf, year_max = Inf, lobster_s = NULL,
                        plume_days = NULL, plume_norm = "raw") {

  if (is.null(lobster_s)) {
    lobster_s <- bz_build_freq_series(df, level, basin_id, all_ref_level, year_min, year_max)
  }
  if (is.null(lobster_s) || nrow(lobster_s) < MIN_N_ABSOLUTE) return(NULL)

  plume_s <- bz_build_plume_series_from_basin(bz_plume_area, level, basin_id, plume_col, unidad,
                                              lag_units, plume_agg_choice, plume_source, all_ref_level,
                                              year_min, year_max, plume_days = plume_days, plume_norm = plume_norm)
  if (is.null(plume_s) || nrow(plume_s) == 0) return(NULL)

  plume_for_join <- plume_s |>
    mutate(Y_lag = as.integer(format(period_date, "%Y")),
           key_lag = as.character(Y_lag))

  joined <- inner_join(
    plume_for_join |> select(period_date, key_lag, plume_val),
    lobster_s |> rename(key_lag = period_key) |> select(key_lag, lobster_val),
    by = "key_lag") |> arrange(period_date)
  if (nrow(joined) == 0) return(NULL)

  st <- bz_safe_stats(joined$plume_val, joined$lobster_val)
  list(joined = joined, stats = st, n_plume = nrow(plume_s), n_lobster = nrow(lobster_s), n_overlap = nrow(joined))
}
