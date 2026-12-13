.extract_param_col <- function(df, sheet_name) {
  if (ncol(df) < 2) {
    stop(sprintf("แท็บ '%s' มีจำนวนคอลัมน์น้อยกว่า 2 คอลัมน์", sheet_name), call. = FALSE)
  }
  for (j in 2:ncol(df)) {
    vals <- suppressWarnings(as.numeric(df[[j]]))
    if (any(!is.na(vals))) {
      return(vals[!is.na(vals)])
    }
  }
  stop(sprintf("ไม่พบคอลัมน์ค่าตัวเลขในแท็บ '%s'", sheet_name), call. = FALSE)
}

#' อ่านข้อมูลนำเข้าจากไฟล์ Excel ของฟาร์มสุกรขุน
#' @param path เส้นทางไฟล์ input_การวิเคราะห์การตลาดสุกรขุน.xlsx
#' @param premium_coef สัมประสิทธิ์กำลังสอง c(a, b, c) สำหรับคำนวณ Premium ระบบซาก
#' @param fcr_live data.frame(live_wt, fcr) สำหรับระบบขายมีชีวิต (90-135 กก.)
#' @export
read_pig_input <- function(
    path,
    premium_coef = c(a = -0.015, b = 3.6, c = -212.5),
    fcr_live = data.frame(
      live_wt = seq(90, 135, by = 5),
      fcr = c(NA_real_, 2.75, 2.90, 3.05, 3.25, 3.45, 3.70, 3.95, 4.25, 4.60)
    )
) {
  # 1. live_weight (แถว 2 เป็นหัวตาราง, คอลัมน์ A:D)
  lw_raw <- readxl::read_excel(path, sheet = "live_weight", skip = 1)
  live_weight <- data.frame(
    id        = as.integer(lw_raw[[1]]),
    pen       = as.character(lw_raw[[2]]),
    pig_no    = as.integer(lw_raw[[3]]),
    weight_kg = as.numeric(lw_raw[[4]]),
    stringsAsFactors = FALSE
  )
  live_weight <- live_weight[!is.na(live_weight$weight_kg), , drop = FALSE]

  # 2. fcr (แถว 2 เป็นหัวตาราง, คอลัมน์ A:B)
  fcr_raw <- readxl::read_excel(path, sheet = "fcr", skip = 1)
  fcr_carcass <- data.frame(
    live_wt = as.numeric(fcr_raw[[1]]),
    fcr     = suppressWarnings(as.numeric(fcr_raw[[2]]))
  )
  fcr_carcass <- fcr_carcass[!is.na(fcr_carcass$live_wt), , drop = FALSE]

  # 3. carcass
  car_raw <- readxl::read_excel(path, sheet = "carcass", col_names = FALSE, skip = 1)
  car_vals <- .extract_param_col(car_raw, "carcass")
  carcass <- list(
    hot_carcass_wt     = car_vals[1],
    farm_live_wt       = car_vals[2],
    carcass_base_price = car_vals[3],
    feed_price         = car_vals[4],
    late_adg           = car_vals[5],
    facility_cost      = car_vals[6]
  )

  # 4. house
  house_raw <- readxl::read_excel(path, sheet = "house", col_names = FALSE, skip = 1)
  house_vals <- .extract_param_col(house_raw, "house")
  house <- list(
    total_pigs     = house_vals[1],
    cut1_threshold = house_vals[2],
    cut2_threshold = house_vals[3],
    truck_capacity = house_vals[4]
  )

  # 5. finisher_farm (รองรับทั้งโครงสร้าง 3 คอลัมน์ใหม่ และ 5 คอลัมน์เดิม)
  fin_raw <- readxl::read_excel(path, sheet = "finisher_farm", col_names = FALSE, skip = 1)
  fin_vals <- .extract_param_col(fin_raw, "finisher_farm")
  finisher_farm <- list(
    base_live_price     = fin_vals[1],
    feed_price          = fin_vals[2],
    late_adg            = fin_vals[3],
    facility_cost       = fin_vals[4],
    target_min          = fin_vals[5],
    target_max          = fin_vals[6],
    overweight_pen_5kg  = fin_vals[7],
    underweight_penalty = 2
  )

  PigMarketInput(
    live_weight   = live_weight,
    fcr_carcass   = fcr_carcass,
    fcr_live      = fcr_live,
    carcass       = carcass,
    premium_coef  = premium_coef,
    house         = house,
    finisher_farm = finisher_farm
  )
}
