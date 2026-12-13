# pigmarketR

R Package ที่พัฒนาด้วยระบบ OOP สมัยใหม่ **S7** สำหรับวิเคราะห์น้ำหนักส่งตลาดสุกรขุนที่เหมาะสมที่สุด (MOFFC ทั้งระบบซากและขายมีชีวิต), สถิติการสุ่มชั่ง 75 ตัว, พยากรณ์ช่วงน้ำหนักด้วย Normal Distribution (`NORM.DIST`), การวิเคราะห์ความไว 2 มิติ (Sensitivity Analysis), สร้างกราฟด้วย **ggplot2** และส่งออกเป็นไฟล์ Excel 5 แท็บ

## การติดตั้ง

```r
install.packages("pigmarketR_0.1.1.tar.gz", repos = NULL, type = "source")
```

## ตัวอย่างการใช้งาน (ใช้ไฟล์ตัวอย่างใน `inst/extdata/`)

```r
library(pigmarketR)

# ดูคู่มือการใช้งานฟังก์ชัน (จากโฟลเดอร์ man/)
?read_pig_input
?analyze_market
?run_sensitivity

# อ่านไฟล์ตัวอย่างที่แนบมากับแพ็กเกจ (inst/extdata/sample_pig_input.xlsx)
sample_file <- system.file("extdata", "sample_pig_input.xlsx", package = "pigmarketR")
inp <- read_pig_input(sample_file)

# รันการวิเคราะห์หลักทั้งหมด
res <- analyze_market(inp)
print(res)
summary(res)

# สร้างกราฟ ggplot2
plot(res, type = "dashboard", base_family = "Sarabun")

# ส่งออกไฟล์ Excel 5 แท็บพร้อมกราฟ
export_excel(res, "output_การตลาดสุกรขุน_R.xlsx", base_family = "Sarabun")

# วิเคราะห์ความไว (Sensitivity Analysis)
sens_carcass <- run_sensitivity(res, system = "carcass")
print(sens_carcass)
plot_sensitivity(sens_carcass, base_family = "Sarabun")
```
