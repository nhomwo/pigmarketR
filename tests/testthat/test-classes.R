test_that("PigMarketInput validator ตรวจจับข้อมูลที่ไม่ถูกต้องได้", {
  valid_inp <- make_sample_input()
  expect_true(S7::S7_inherits(valid_inp, PigMarketInput))

  bad_lw <- valid_inp@live_weight
  bad_lw$weight_kg[1] <- -10
  expect_error(
    PigMarketInput(
      live_weight = bad_lw, fcr_carcass = valid_inp@fcr_carcass,
      fcr_live = valid_inp@fcr_live, carcass = valid_inp@carcass,
      house = valid_inp@house, finisher_farm = valid_inp@finisher_farm
    ),
    "น้ำหนักสุกรทุกตัวต้องมีค่ามากกว่า 0"
  )

  bad_house <- valid_inp@house
  bad_house$total_pigs <- 0
  expect_error(
    PigMarketInput(
      live_weight = valid_inp@live_weight, fcr_carcass = valid_inp@fcr_carcass,
      fcr_live = valid_inp@fcr_live, carcass = valid_inp@carcass,
      house = bad_house, finisher_farm = valid_inp@finisher_farm
    ),
    "จำนวนสุกรและความจุรถบรรทุกต้องมากกว่า 0"
  )
})
