# ตัวอย่างการใช้งานแพ็กเกจ pigmarketR แบบครบวงจร (v0.2.0)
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
print(plot_carcass_moffc(res, base_family = font_th))
print(plot_weight_distribution(res, base_family = font_th))
print(plot_live_moffc(res, base_family = font_th))

# 4. ส่งออกผลลัพธ์หลักเป็นไฟล์ Excel 5 แท็บพร้อมกราฟ
export_excel(res, "output_การตลาดสุกรขุน_R.xlsx", base_family = font_th)

# 5. วิเคราะห์ความไวพร้อมกันทั้งระบบซาก (Carcass Base Price) และขายมีชีวิต (Base Live Price)
sens_both <- run_sensitivity(
  res,
  system              = "both",
  feed_prices         = c(14.5, 15.5, 16.5, 17.5, 18.5),
  carcass_base_prices = c(86, 91, 96, 101, 106),
  base_live_prices    = c(62, 67, 72, 77, 82)
)
print(sens_both)
plot_sensitivity(sens_both, base_family = font_th)

# ส่งออกผลความไวทั้งสองระบบ (4 แท็บ + Heatmap 2 ชุด) ลงในไฟล์ Excel เดียว
export_excel(sens_both, "sensitivity_both_systems.xlsx", base_family = font_th)
