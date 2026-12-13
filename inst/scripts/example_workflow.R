# ตัวอย่างการใช้งานแพ็กเกจ pigmarketR แบบครบวงจร
library(pigmarketR)

# 1. โหลดไฟล์ Excel ตัวอย่างที่แนบมากับแพ็กเกจ (inst/extdata/sample_pig_input.xlsx)
input_path <- system.file("extdata", "sample_pig_input.xlsx", package = "pigmarketR")
inp <- read_pig_input(input_path)

# 2. วิเคราะห์ข้อมูลทั้งหมด (MOFFC ระบบซาก/มีชีวิต, สุ่มชั่ง 75 ตัว, พยากรณ์ช่วงน้ำหนัก)
res <- analyze_market(inp)
print(res)
summary(res)

# 3. สร้างกราฟ ggplot2 (เปลี่ยน base_family เป็นชื่อฟอนต์ไทยในเครื่อง เช่น "Sarabun")
font_th <- "sans"
p_car_moffc <- plot_carcass_moffc(res, base_family = font_th)
p_car_prem  <- plot_carcass_premium(res, base_family = font_th)
p_pens      <- plot_pen_weights(res, base_family = font_th)
p_dist      <- plot_weight_distribution(res, base_family = font_th)
p_live      <- plot_live_moffc(res, base_family = font_th)

print(p_car_moffc)
print(p_dist)

# 4. ส่งออกผลลัพธ์เป็นไฟล์ Excel 5 แท็บพร้อมกราฟ
export_excel(res, "output_การตลาดสุกรขุน_R.xlsx", base_family = font_th)

# 5. วิเคราะห์ความไว (Sensitivity Analysis)
sens_car <- run_sensitivity(
  res,
  system      = "carcass",
  feed_prices = c(14.5, 15.5, 16.5, 17.5, 18.5),
  pig_prices  = c(86, 91, 96, 101, 106)
)
print(sens_car)
print(plot_sensitivity(sens_car, base_family = font_th))
export_excel(sens_car, "sensitivity_carcass.xlsx", base_family = font_th)
