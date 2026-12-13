# Match required sheet name against English and Thai aliases (case-insensitive)
.match_sheet <- function(all_sheets, candidates) {
  idx <- match(tolower(candidates), tolower(all_sheets))
  idx <- idx[!is.na(idx)]
  if (length(idx) == 0) {
    stop(
      sprintf("Required sheet not found. Expected one of: %s", paste(candidates, collapse = ", ")),
      call. = FALSE
    )
  }
  all_sheets[idx[1]]
}

# Read tabular sheet automatically handling an optional Row-1 title banner
.read_table_auto <- function(path, sheet) {
  raw <- readxl::read_excel(path, sheet = sheet, col_names = FALSE)
  first_non_na <- sum(!is.na(unlist(raw[1, , drop = TRUE])))
  skip_n <- if (first_non_na <= 1L && nrow(raw) > 1L) 1L else 0L
  readxl::read_excel(path, sheet = sheet, skip = skip_n)
}

# Automatically locate the numeric parameter column (supports 3-col and 5-col layouts)
.extract_param_col <- function(df, sheet_name) {
  if (ncol(df) < 2) {
    stop(sprintf("Sheet '%s' has fewer than 2 columns.", sheet_name), call. = FALSE)
  }
  for (j in 2:ncol(df)) {
    vals <- suppressWarnings(as.numeric(df[[j]]))
    if (any(!is.na(vals))) {
      return(vals[!is.na(vals)])
    }
  }
  stop(sprintf("No numeric parameter column found in sheet '%s'.", sheet_name), call. = FALSE)
}

#' Read swine finishing marketing input workbook (Thai or English)
#' @param path Path to input Excel file (.xlsx)
#' @param lang Output language: "auto" (detect from workbook), "th", or "en"
#' @param premium_coef Quadratic coefficients c(a, b, c) for carcass premium calculation
#' @param fcr_live data.frame(live_wt, fcr) for farm-gate live-weight system (90-135 kg)
#' @export
read_pig_input <- function(
    path,
    lang = c("auto", "th", "en"),
    premium_coef = c(a = -0.015, b = 3.6, c = -212.5),
    fcr_live = data.frame(
      live_wt = seq(90, 135, by = 5),
      fcr = c(NA_real_, 2.75, 2.90, 3.05, 3.25, 3.45, 3.70, 3.95, 4.25, 4.60)
    )
) {
  lang <- match.arg(lang)
  sheets <- readxl::excel_sheets(path)

  sh_lw  <- .match_sheet(sheets, c("live_weight", "weights", "sampling", "น้ำหนักมีชีวิต", "สุ่มชั่ง"))
  sh_fcr <- .match_sheet(sheets, c("fcr", "fcr_carcass", "อัตราแลกเนื้อ"))
  sh_car <- .match_sheet(sheets, c("carcass", "ข้อมูลซาก", "ซาก"))
  sh_hse <- .match_sheet(sheets, c("house", "barn", "โรงเรือน", "ข้อมูลโรงเรือน"))
  sh_fin <- .match_sheet(sheets, c("finisher_farm", "live_farm", "live_weight_farm", "ฟาร์มขายมีชีวิต"))

  # 1. live_weight
  lw_raw <- .read_table_auto(path, sh_lw)
  live_weight <- data.frame(
    id        = as.integer(lw_raw[[1]]),
    pen       = as.character(lw_raw[[2]]),
    pig_no    = as.integer(lw_raw[[3]]),
    weight_kg = as.numeric(lw_raw[[4]]),
    stringsAsFactors = FALSE
  )
  live_weight <- live_weight[!is.na(live_weight$weight_kg), , drop = FALSE]

  # 2. fcr
  fcr_raw <- .read_table_auto(path, sh_fcr)
  fcr_carcass <- data.frame(
    live_wt = as.numeric(fcr_raw[[1]]),
    fcr     = suppressWarnings(as.numeric(fcr_raw[[2]]))
  )
  fcr_carcass <- fcr_carcass[!is.na(fcr_carcass$live_wt), , drop = FALSE]

  # 3. carcass
  car_raw  <- readxl::read_excel(path, sheet = sh_car, col_names = FALSE)
  car_vals <- .extract_param_col(car_raw, sh_car)
  carcass <- list(
    hot_carcass_wt     = car_vals[1],
    farm_live_wt       = car_vals[2],
    carcass_base_price = car_vals[3],
    feed_price         = car_vals[4],
    late_adg           = car_vals[5],
    facility_cost      = car_vals[6]
  )

  # 4. house
  house_raw  <- readxl::read_excel(path, sheet = sh_hse, col_names = FALSE)
  house_vals <- .extract_param_col(house_raw, sh_hse)
  house <- list(
    total_pigs     = house_vals[1],
    cut1_threshold = house_vals[2],
    cut2_threshold = house_vals[3],
    truck_capacity = house_vals[4]
  )

  # 5. finisher_farm (supports both 3-column and 5-column layouts)
  fin_raw  <- readxl::read_excel(path, sheet = sh_fin, col_names = FALSE)
  fin_vals <- .extract_param_col(fin_raw, sh_fin)
  finisher_farm <- list(
    base_live_price     = fin_vals[1],
    feed_price          = fin_vals[2],
    late_adg            = fin_vals[3],
    facility_cost       = fin_vals[4],
    target_min          = fin_vals[5],
    target_max          = fin_vals[6],
    overweight_pen_5kg  = fin_vals[7],
    underweight_penalty = if (length(fin_vals) >= 8) fin_vals[8] else 2
  )

  detected_lang <- if (lang == "auto") {
    opt_lang <- getOption("pigmarketR.lang", default = NULL)
    if (!is.null(opt_lang) && tolower(as.character(opt_lang)[1]) %in% c("th", "en")) {
      tolower(as.character(opt_lang)[1])
    } else {
      .detect_lang_from_df(list(car_raw, house_raw, fin_raw, lw_raw))
    }
  } else {
    lang
  }

  PigMarketInput(
    live_weight   = live_weight,
    fcr_carcass   = fcr_carcass,
    fcr_live      = fcr_live,
    carcass       = carcass,
    premium_coef  = premium_coef,
    house         = house,
    finisher_farm = finisher_farm,
    lang          = detected_lang
  )
}
