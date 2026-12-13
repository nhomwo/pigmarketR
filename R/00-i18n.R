#' Set or get default output language for pigmarketR
#' @param lang One of "auto", "th", or "en". Use "en" to force English for all results and plots.
#' @export
set_pigmarket_lang <- function(lang = c("auto", "th", "en")) {
  lang <- match.arg(lang)
  if (lang == "auto") {
    options(pigmarketR.lang = NULL)
  } else {
    options(pigmarketR.lang = lang)
  }
  invisible(lang)
}

#' @rdname set_pigmarket_lang
#' @export
get_pigmarket_lang <- function() {
  opt <- getOption("pigmarketR.lang", default = NULL)
  if (is.null(opt)) return("auto")
  tolower(as.character(opt)[1])
}

# Normalize and validate language argument ("th" or "en")
.resolve_lang <- function(lang = NULL, fallback = "th") {
  if (is.null(lang)) {
    opt <- getOption("pigmarketR.lang", default = NULL)
    if (!is.null(opt) && tolower(as.character(opt)[1]) %in% c("th", "en")) {
      lang <- opt
    } else {
      lang <- fallback
    }
  }
  lang <- tolower(as.character(lang)[1])
  if (!lang %in% c("th", "en")) {
    stop("`lang` must be either 'th' or 'en'.", call. = FALSE)
  }
  lang
}

# Locale-safe Thai language detector using Unicode codepoints.
# Checks Thai letters (U+0E01-U+0E3A, U+0E40-U+0E5B) and intentionally excludes
# the Baht currency symbol U+0E3F so English workbooks with "฿" stay "en".
.detect_lang_from_df <- function(df) {
  dfs <- if (is.data.frame(df)) list(df) else df
  pieces <- unlist(lapply(dfs, function(d) {
    c(names(d), unlist(lapply(d, as.character), use.names = FALSE))
  }), use.names = FALSE)
  pieces <- pieces[!is.na(pieces)]
  if (length(pieces) == 0) return("en")
  txt <- enc2utf8(paste(pieces, collapse = " "))
  cps <- utf8ToInt(txt)
  is_thai_letter <- (cps >= 0x0E01L & cps <= 0x0E3AL) | (cps >= 0x0E40L & cps <= 0x0E5BL)
  if (sum(is_thai_letter) >= 3L) "th" else "en"
}

# Translate standard pen labels between Thai ("คอกที่ N") and English ("Pen N")
.normalize_pen_labels <- function(pen, lang = "th") {
  pen <- as.character(pen)
  if (lang == "en") {
    pen <- sub("^\\s*\u0E04\u0E2D\u0E01\u0E17\u0E35\u0E48\\s*", "Pen ", pen)
    pen <- sub("^\\s*\u0E04\u0E2D\u0E01\\s*", "Pen ", pen)
  } else {
    pen <- sub("^\\s*[Pp]en\\s*", "\u0E04\u0E2D\u0E01\u0E17\u0E35\u0E48 ", pen)
  }
  pen
}

# Bilingual label dictionary for Thai ("th") and English ("en")
.i18n <- function(lang = "th") {
  lang <- .resolve_lang(lang)
  if (lang == "en") {
    list(
      dec_base = "Baseline weight",
      dec_keep = "Keep feeding (positive margin)",
      dec_opt  = "Optimum market weight (sell)",
      dec_stop = "Stop feeding (marginal loss)",
      cv_good  = "Excellent (CV <= 10%)",
      cv_mod   = "Moderate (10-12%)",
      cv_high  = "High variation (>12%)",
      stat_metrics = c(
        "Sample Size (n)",
        "Mean Weight",
        "Median Weight",
        "Standard Deviation (SD)",
        "Coefficient of Variation (CV%)",
        "Minimum Weight (Min)",
        "Maximum Weight (Max)",
        "Weight Range (Max - Min)"
      ),
      stat_units = c("pigs", "kg", "kg", "kg", "%", "kg", "kg", "kg"),
      stat_interp = c(
        "Minimum standard: 75 pigs",
        "Estimated barn mean weight",
        "Close to mean = symmetric distribution",
        "Within-barn weight dispersion",
        NA_character_,
        "Lightest sampled pig",
        "Heaviest sampled pig",
        "Spread between lightest and heaviest pig"
      ),
      pen_heavy = "Heavier than mean (sell first)",
      pen_avg   = "Near barn mean",
      pen_light = "Lighter than mean (keep feeding)",
      cut1      = "Cut 1",
      cut2      = "Cut 2",
      closeout  = "Close-out",
      cut_total = "Barn Total",
      note_cut1 = "Ready for immediate sale",
      note_cut2 = "Sell in 1-2 weeks",
      note_cl   = "Continue feeding until close-out",
      kpi = c(
        "Optimum Market Weight (Carcass)",
        "Optimum Market Weight (Live Weight)",
        "Barn Mean Weight (Mean)",
        "Standard Deviation (SD)",
        "Flock Uniformity (CV%)",
        "Pigs Ready for Cut 1",
        "Truckloads for Cut 1"
      ),
      u_kg = "kg", u_pigs = "pigs", u_loads = "loads", u_curr = "THB",
      hdr_dash  = "=== Swine Finishing Marketing Analysis Dashboard (pigmarketR) ===\n",
      hdr_split = "\n--- Split Marketing Plan ---\n",
      series_lbl = c(
        "Incremental Revenue (THB)",
        "Incremental Total Cost (THB)",
        "Incremental MOFFC (THB)"
      ),
      car_title  = "Incremental Revenue, Cost, and MOFFC (Carcass System)",
      car_sub    = "Optimum market weight = %.0f kg (Inc. MOFFC = %+.2f THB/pig)",
      live_title = "Incremental Revenue, Cost, and MOFFC (Live-Weight System)",
      live_sub   = "Recommended market weight = %.0f kg (Inc. MOFFC = %+.2f THB/pig)",
      x_live_wt  = "Live Weight (kg)",
      y_baht_pig = "THB / pig",
      prem_title = "Carcass Premium / Discount Curve (THB/kg carcass)",
      prem_y     = "Premium Value (THB/kg carcass)",
      pen_title  = "Sampled Pen Mean Weights (kg)",
      pen_sub    = "Red dashed line = Barn mean (%.2f kg)",
      pen_x      = "Sampled Pen",
      pen_y      = "Mean Weight (kg)",
      dist_title = "Forecasted Barn Head Count by Weight Bracket (Normal Distribution)",
      dist_sub   = "Total barn inventory = %s pigs",
      dist_x     = "Weight Bracket (kg)",
      dist_y     = "Expected Head Count (pigs)",
      sens_car_sys   = "Carcass System - Carcass Base Price (THB/kg carcass)",
      sens_live_sys  = "Live-Weight System - Base Live Price (Target Window: THB/kg)",
      sens_print_hdr = "=== Sensitivity Analysis: Optimum Market Weight (kg) - %s ===\n",
      sens_print_sub = "Baseline: Pig Price = %.2f | Feed Price = %.2f THB/kg\n\n",
      sens_car_ttl   = "2D Sensitivity Heatmap - Carcass Marketing System",
      sens_live_ttl  = "2D Sensitivity Heatmap - Farm-Gate Live-Weight System",
      sens_sub       = "Black border = Baseline (Pig %.0f THB | Feed %.2f THB/kg) | Parentheses show Inc. MOFFC",
      sens_x         = "Late-Finishing Feed Price (THB/kg)",
      sens_fill      = "Optimum Weight (kg)",
      sens_cell      = "%.0f kg\n(%+.0f THB)",
      sheets = c(
        dash    = "Dashboard_Summary",
        carcass = "1_MOFFC_Carcass",
        sample  = "2_Barn_Sampling_75",
        dist    = "3_Weight_Forecast",
        live    = "4_MOFFC_Live_Weight"
      )
    )
  } else {
    list(
      dec_base = "น้ำหนักฐานเปรียบเทียบ",
      dec_keep = "เลี้ยงต่อ (กำไรเพิ่ม)",
      dec_opt  = "จุดเหมาะสมที่สุด (จับขาย)",
      dec_stop = "หยุดเลี้ยง (ขาดทุนเพิ่ม)",
      cv_good  = "ดีเยี่ยม (CV <= 10%)",
      cv_mod   = "ปานกลาง (10-12%)",
      cv_high  = "ความแปรปรวนสูง (>12%)",
      stat_metrics = c(
        "จำนวนสุกรที่ชั่งจริง (Sample Size, n)",
        "ค่าเฉลี่ยน้ำหนัก (Mean)",
        "ค่ามัธยฐาน (Median)",
        "ส่วนเบี่ยงเบนมาตรฐาน (SD)",
        "สัมประสิทธิ์การแปรผัน (CV%)",
        "น้ำหนักต่ำสุด (Min)",
        "น้ำหนักสูงสุด (Max)",
        "พิสัยความต่าง (Range = Max - Min)"
      ),
      stat_units = c("ตัว", "กก.", "กก.", "กก.", "%", "กก.", "กก.", "กก."),
      stat_interp = c(
        "มาตรฐานขั้นต่ำ 75 ตัว",
        "ใช้เป็นค่ากลางของโรงเรือน",
        "ใกล้เคียง Mean = กระจายสมมาตร",
        "ความกระจายตัวของน้ำหนักในเล้า",
        NA_character_,
        "ตัวที่เบาที่สุดในการสุ่ม",
        "ตัวที่หนักที่สุดในการสุ่ม",
        "ช่วงกว้างระหว่างตัวเบาสุด-หนักสุด"
      ),
      pen_heavy = "หนักกว่าเฉลี่ย (คัดจับก่อน)",
      pen_avg   = "ใกล้เคียงค่าเฉลี่ย",
      pen_light = "เบากว่าเฉลี่ย (ขุนต่อ)",
      cut1      = "รอบที่ 1 (Cut 1)",
      cut2      = "รอบที่ 2 (Cut 2)",
      closeout  = "รอบปิดเล้า (Close-out)",
      cut_total = "รวมทั้งโรงเรือน",
      note_cut1 = "พร้อมจับขายทันที",
      note_cut2 = "จับขายในอีก 1-2 สัปดาห์",
      note_cl   = "เลี้ยงขุนต่อถึงปิดเล้า",
      kpi = c(
        "น้ำหนักส่งตลาดเหมาะสม (ระบบซาก)",
        "น้ำหนักส่งตลาดเหมาะสม (ขายมีชีวิต)",
        "น้ำหนักเฉลี่ยในโรงเรือน (Mean)",
        "ส่วนเบี่ยงเบนมาตรฐาน (SD)",
        "ความสม่ำเสมอของฝูง (CV%)",
        "สุกรพร้อมจับรอบที่ 1 (Cut 1)",
        "จำนวนเที่ยวรถรอบที่ 1"
      ),
      u_kg = "กก.", u_pigs = "ตัว", u_loads = "เที่ยวรถ", u_curr = "บาท",
      hdr_dash  = "=== แดชบอร์ดสรุปผลการวิเคราะห์การตลาดสุกรขุน (pigmarketR) ===\n",
      hdr_split = "\n--- แผนแบ่งรอบจับขาย (Split Marketing Plan) ---\n",
      series_lbl = c(
        "รายได้ส่วนเพิ่ม (บาท)",
        "ต้นทุนเพิ่มรวม (บาท)",
        "Incremental MOFFC (บาท)"
      ),
      car_title  = "วิเคราะห์รายได้ส่วนเพิ่ม ต้นทุนเพิ่ม และ Incremental MOFFC (ระบบซาก)",
      car_sub    = "น้ำหนักส่งตลาดเหมาะสมที่สุด = %.0f กก. (Inc. MOFFC = %+.2f บาท/ตัว)",
      live_title = "วิเคราะห์กำไรส่วนเพิ่ม (Incremental MOFFC) — ระบบขายสุกรมีชีวิต",
      live_sub   = "น้ำหนักจับขายที่แนะนำ = %.0f กก. (Inc. MOFFC = %+.2f บาท/ตัว)",
      x_live_wt  = "น้ำหนักมีชีวิต (กก.)",
      y_baht_pig = "บาท / ตัว",
      prem_title = "เส้นโค้งมูลค่าส่วนเพิ่ม (Premium Value: บาท/กก.ซาก)",
      prem_y     = "Premium Value (บาท/กก.ซาก)",
      pen_title  = "น้ำหนักเฉลี่ยรายคอกจากการสุ่มชั่ง (กก.)",
      pen_sub    = "เส้นประสีแดง = ค่าเฉลี่ยโรงเรือน (%.2f กก.)",
      pen_x      = "คอกที่สุ่ม",
      pen_y      = "น้ำหนักเฉลี่ย (กก.)",
      dist_title = "พยากรณ์จำนวนสุกรในโรงเรือนรายช่วงน้ำหนัก (Normal Distribution)",
      dist_sub   = "จำนวนสุกรทั้งหมด = %s ตัว",
      dist_x     = "ช่วงน้ำหนัก (กก.)",
      dist_y     = "จำนวนสุกรคาดการณ์ (ตัว)",
      sens_car_sys   = "ระบบซาก — ราคาซากพื้นฐาน (Carcass Base Price: บาท/กก.ซาก)",
      sens_live_sys  = "ระบบขายมีชีวิตหน้าฟาร์ม — ราคาสุกรมีชีวิตฐาน (ช่วงน้ำหนักเป้าหมาย: บาท/กก.)",
      sens_print_hdr = "=== การวิเคราะห์ความไว: น้ำหนักส่งตลาดเหมาะสม (กก.) — %s ===\n",
      sens_print_sub = "ค่าฐานปัจจุบัน: ราคาสุกร = %.2f | ราคาอาหาร = %.2f บาท/กก.\n\n",
      sens_car_ttl   = "การวิเคราะห์ความไว (Sensitivity Heatmap) — ระบบขายซาก",
      sens_live_ttl  = "การวิเคราะห์ความไว (Sensitivity Heatmap) — ระบบขายสุกรมีชีวิตหน้าฟาร์ม",
      sens_sub       = "กรอบสีดำ = ค่าฐานปัจจุบัน (ราคาสุกร %.0f บาท | อาหาร %.2f บาท/กก.) | ตัวเลขในวงเล็บคือ Inc. MOFFC",
      sens_x         = "ราคาอาหารระยะขุนปลาย (บาท/กก.)",
      sens_fill      = "น้ำหนักเหมาะสม (กก.)",
      sens_cell      = "%.0f กก.\n(%+.0f ฿)",
      sheets = c(
        dash    = "Dashboard_สรุปผล",
        carcass = "1_MOFFC_ระบบซาก_บาท",
        sample  = "2_สุ่มชั่ง_75ตัว",
        dist    = "3_พยากรณ์ช่วงน้ำหนัก",
        live    = "4_MOFFC_ขายมีชีวิต_บาท"
      )
    )
  }
}
