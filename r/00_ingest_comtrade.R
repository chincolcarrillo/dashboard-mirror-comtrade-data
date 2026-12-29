# Se carga sin realizar solicitudes. La red requiere online = TRUE.
source("r/00_config.R", encoding = "UTF-8")
pacman::p_load(tidyverse, 
               readxl, 
               janitor, 
               httr2, 
               jsonlite, 
               digest, 
               countrycode,
               comtradr)

health_products <- function() {
  products <- read_excel("data/rev_paho_2026.xlsx", sheet = "exportable", col_types = "text") |>
    filter(hc == "1", !is.na(hc_cat2)) |>
    mutate(code = str_pad(as.character(code), 6, pad = "0"))
  stopifnot(nrow(products) > 0, !anyDuplicated(products$code),
            all(str_detect(products$code, "^[0-9]{6}$")),
            all(products$hc_cat2 %in% hc_cat2_levels))
  products
}

# La clave de origen incluye la revisión declarada, no el año de comercio.
health_crosswalk <- function(products = health_products()) {
  conversion <- read_excel("data/conversion_HS_a_HS2007.xlsx", sheet = "conversion_hs07",
                           col_types = "text") |>
    transmute(classificationCode = str_trim(hs_version),
              original = str_pad(str_trim(code_original), 6, pad = "0"),
              cmdCode = str_pad(str_trim(code_hs07_mod), 6, pad = "0"))
  stopifnot(all(c("H4", "H5", "H6") %in% conversion$classificationCode),
            all(str_detect(conversion$classificationCode, "^H[012456]$")),
            all(str_detect(conversion$original, "^[0-9]{6}$")),
            all(str_detect(conversion$cmdCode, "^[0-9]{6}$")),
            !anyDuplicated(conversion[c("classificationCode", "original")]))
  bind_rows(tibble(classificationCode = "H3", original = products$code, cmdCode = products$code),
            filter(conversion, cmdCode %in% products$code))
}

batches <- function(values, size) {
  values <- sort(unique(values))
  split(values, ceiling(seq_along(values) / size))
}

plan_comtrade <- function() {
  crosswalk <- health_crosswalk()
  list(cobertura = crosswalk |> group_by(classificationCode) |>
         summarise(origen = n(), destino = n_distinct(cmdCode), .groups = "drop"),
       lotes = batches(crosswalk$original, comtrade_batch_size))
}

# Una sola ejecución por proyecto. Contar intentos antes de contactar a la API.
reserve_call <- function() {
  dir.create(comtrade_raw_dir, showWarnings = FALSE, recursive = TRUE)
  log <- file.path(comtrade_raw_dir, "consultas.txt")
  now <- as.numeric(Sys.time())
  history <- if (file.exists(log)) scan(log, what = double(), quiet = TRUE) else numeric()
  if (sum(history > now - 86400) >= comtrade_daily_budget) {
    stop("Presupuesto de 24 horas alcanzado. Vuelva a ejecutar descargar_comtrade() cuando se renueve.")
  }
  if (length(history)) Sys.sleep(max(0, 6.1 - (now - max(history))))
  cat(sprintf("%.3f\n", as.numeric(Sys.time())), file = log, append = TRUE)
}

comtrade_query <- function(year, reporters = "everything", flow = c("X", "M"),
                           codes = "TOTAL", bilateral = FALSE, online = FALSE,
                           probe = FALSE) {
  query <- list(year = as.integer(year), reporters = unname(reporters), flow = flow,
                codes = unname(codes), bilateral = bilateral, limit = comtrade_limit)
  path <- file.path(comtrade_raw_dir, year, paste0(digest::digest(query), ".rds"))
  if (!probe && file.exists(path)) {
    cached <- readRDS(path)
    stopifnot(identical(cached$query, query))
    return(cached$data)
  }
  if (!online) stop("Falta ", path, ". Complete descargar_comtrade().")
  key <- Sys.getenv("COMTRADE_API_KEY")
  if (!nzchar(key)) stop("Falta COMTRADE_API_KEY.")
  if (!requireNamespace("comtradr", quietly = TRUE)) stop("Instale comtradr.")
  message(year, " ", paste(reporters, collapse = ","), if (bilateral) " socios " else " Mundo ",
          paste(codes, collapse = ","))
  reserve_call()
  response <- comtradr::ct_get_data(
    type = "goods", frequency = "A", commodity_classification = "HS",
    commodity_code = codes, flow_direction = unname(c(X = "Export", M = "Import")[flow]),
    reporter = reporters, partner = if (bilateral) "everything" else "World",
    start_date = year, end_date = year, primary_token = key, process = FALSE,
    requests_per_second = 10/60, extra_params = list(maxRecords = comtrade_limit),
    cache = FALSE
  ) |> httr2::resp_body_json(simplifyVector = TRUE)
  if (length(response$error) && any(nzchar(unlist(response$error)))) {
    stop("Comtrade informó un error en ", year, ". Revise la suscripción y los parámetros.")
  }
  data <- response$data
  if (length(response$count) != 1L || response$count != NROW(data) ||
      response$count >= comtrade_limit) stop("Respuesta incompleta o al límite. Revise el lote.")
  if (!NROW(data)) {
    if (probe) return(tibble())
    if (identical(codes, "TOTAL")) stop("Sin TOTAL para ", year)
    data <- tibble()
  } else {
    data <- as_tibble(data) |>
      select(period, classificationCode, reporterCode, reporterISO, reporterDesc,
             partnerCode, partnerISO, partnerDesc, partner2Code, customsCode,
             motCode, flowCode, cmdCode, primaryValue) |>
      filter(!reporterCode %in% comtrade_excluded_areas)
    stopifnot(all(data$period == year), all(data$partner2Code == 0),
              all(data$customsCode == "C00"), all(data$motCode == 0),
              all(data$flowCode %in% flow), all(data$cmdCode %in% codes),
              identical(reporters, "everything") || all(data$reporterISO %in% reporters),
              bilateral || all(data$partnerCode == 0), is.numeric(data$primaryValue),
              all(is.finite(data$primaryValue)),
              !anyDuplicated(data[c("reporterCode", "partnerCode", "flowCode", "cmdCode")]))
  }
  if (probe) return(data)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(tmpdir = dirname(path))
  saveRDS(list(query = query, retrieved = Sys.time(), data = data), tmp)
  if (!file.rename(tmp, path)) stop("No se pudo guardar ", path)
  data
}

area_lookup <- function(areas) {
  regions <- read_excel("data/country-class.xlsx") |> clean_names()
  labels <- c("Latin America & Caribbean" = "ALC", "North America" = "América del Norte",
              "Europe" = "Europa", "Central Asia" = "Asia central",
              "East Asia & Pacific" = "Asia oriental y el Pacífico",
              "South Asia" = "Asia meridional",
              "Middle East, North Africa, Afghanistan & Pakistan" = "MENA",
              "Sub-Saharan Africa" = "África al sur del Sahara")
  areas |>
    distinct(country_code, .keep_all = TRUE) |>
    left_join(select(regions, code, region), by = c("iso" = "code"), na_matches = "never",
              relationship = "many-to-one") |>
    mutate(region = case_when(
      country_code == 490L ~ "Asia oriental y el Pacífico",
      country_code %in% c(533L, 531L, 796L, 92L, 534L) ~ unclassified_region,
      TRUE ~ coalesce(unname(labels[region]), unclassified_region)),
      region_longname = unname(region_long_labels[region]),
      country_name = coalesce(countrycode::countrycode(iso, "iso3c", "cldr.name.es", warn = FALSE), country_name)) |>
    select(-iso)
}


convert_health <- function(rows, crosswalk) {
  if (!nrow(rows)) return(tibble())
  rows |>
    rename(original = cmdCode) |>
    inner_join(crosswalk, by = c("classificationCode", "original"), relationship = "many-to-one") |>
    group_by(period, reporterCode, reporterISO, reporterDesc,
             partnerCode, partnerISO, partnerDesc, flowCode, cmdCode) |>
    summarise(primaryValue = sum(primaryValue), .groups = "drop")
}

comtrade_year <- function(year, crosswalk, online = FALSE, cutoff = target_year_partner) {
  fetch <- function(...) comtrade_query(year, ..., online = online)
  totals <- fetch()
  areas <- area_lookup(transmute(totals, country_code = reporterCode,
                                  iso = reporterISO, country_name = reporterDesc))
  lots <- batches(crosswalk$original, comtrade_batch_size)
  raw <- map_dfr(lots, function(batch) fetch(codes = batch))
  if (!nrow(raw)) stop("Sin productos para ", year)
  missing <- setdiff(unique(raw$classificationCode), crosswalk$classificationCode)
  if (length(missing)) {
    message("Sin equivalencias en ", year, " para ", paste(missing, collapse = ", "),
            ". Consulte cobertura.csv al procesar.")
  }
  world <- convert_health(raw, crosswalk)
  if (!nrow(world)) stop("Sin equivalencias de salud en ", year)
  coverage <- totals |>
    transmute(year = as.integer(period), reporterCode, flowCode, classificationCode,
              total_usd = primaryValue, mapped = classificationCode %in% crosswalk$classificationCode) |>
    left_join(areas, by = c("reporterCode" = "country_code")) |>
    left_join(count(world, reporterCode, flowCode, name = "n_health"),
              by = c("reporterCode", "flowCode")) |>
    mutate(n_health = coalesce(n_health, 0L))
  if (nrow(anti_join(world, filter(coverage, mapped), by = c("reporterCode", "flowCode")))) {
    stop("Hay productos sin TOTAL en ", year, ". Revise las respuestas antes de calcular RCA.")
  }
  detail <- tibble()
  if (year %in% c(sankey_reference_years, cutoff)) {
    ids <- world |>
      filter(reporterCode %in% areas$country_code[areas$region == "ALC"]) |>
      pull(reporterISO)
    if (!length(ids) || anyNA(ids)) stop("Sin reportantes válidos de ALC en ", year)
    directions <- if (year == cutoff) c("X", "M") else "X"
    detail <- map_dfr(batches(ids, comtrade_reporter_batch), function(group) {
      # Los códigos de cada grupo corresponden a las revisiones que declaró.
      revisions <- unique(raw$classificationCode[raw$reporterISO %in% group])
      origin <- crosswalk$original[crosswalk$classificationCode %in% revisions]
      rows <- map_dfr(batches(origin, comtrade_batch_size), function(batch) {
        fetch(reporters = group, flow = directions, codes = batch, bilateral = TRUE)
      })
      if (!nrow(rows)) stop("Sin respuesta bilateral en ", year, " para ", paste(group, collapse = ","))
      rows |> filter(!partnerCode %in% comtrade_excluded_areas) |> convert_health(crosswalk)
    })
  }
  rca_years <- c(cutoff, cutoff - emerging_pairs_lookback_years)
  list(health = bind_rows(world, detail),
       exports = world |> filter(.env$year %in% rca_years, flowCode == "X") |>
         transmute(year = as.integer(period), exporter = reporterCode,
                   product = cmdCode, value_1000usd = primaryValue / 1000),
       coverage = coverage)
}

ultimo_anio_comtrade <- function(crosswalk = health_crosswalk()) {
  last_closed <- as.integer(format(Sys.Date(), "%Y")) - 1L
  for (year in seq.int(last_closed, 2007L)) {
    totals <- comtrade_query(year, codes = "TOTAL", online = TRUE, probe = TRUE)
    if (!nrow(totals)) next
    if (nrow(totals) >= comtrade_limit) stop("Lista de reportantes posiblemente incompleta.")
    areas <- area_lookup(transmute(totals, country_code = reporterCode,
                                   iso = reporterISO, country_name = reporterDesc))
    pairs <- totals |>
      filter(reporterCode %in% areas$country_code[areas$region == "ALC"],
             classificationCode %in% crosswalk$classificationCode) |>
      count(reporterCode) |>
      filter(n == 2L)
    if (nrow(pairs)) {
      message("Corte ", year, ". Economías de ALC con ambos flujos en TOTAL: ", nrow(pairs))
      return(year)
    }
  }
  stop("No se encontró un año disponible para ALC.")
}

descargar_comtrade <- function(years = NULL) {
  crosswalk <- health_crosswalk()
  full <- is.null(years)
  cutoff <- if (full) ultimo_anio_comtrade(crosswalk) else max(years, target_year_partner, na.rm = TRUE)
  if (full) years <- 2007L:cutoff
  for (year in years) {
    result <- comtrade_year(year, crosswalk, online = TRUE, cutoff = cutoff)
    message(year, " completado. Reportantes con TOTAL: ", n_distinct(result$coverage$reporterCode))
  }
  if (full) saveRDS(cutoff, comtrade_cutoff_path)
  invisible(cutoff)
}


probar_comtrade <- function() {
  rows <- comtrade_query(2024L, reporters = "MEX", codes = "300490",
                         bilateral = TRUE, online = TRUE, probe = TRUE)
  if (!nrow(rows)) stop("Comtrade devolvió cero filas para México, 2024, 300490.")
  rows |> count(classificationCode, flowCode, mundo = partnerCode == 0)
}

orient_comtrade <- function(health) {
  health |>
    transmute(year = as.integer(period), product = cmdCode, flow = flowCode,
              bilateral = partnerCode != 0,
              exporter = if_else(flow == "X", reporterCode, partnerCode),
              importer = if_else(flow == "M", reporterCode, partnerCode),
              value_1000usd = primaryValue / 1000)
}
