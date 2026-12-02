tar_source("R/iotable")

target_iotable_producer_price <- tar_plan(
  target_iotable_producer_price_06_yamagata,
  target_iotable_producer_price_09_tochigi,
  target_iotable_producer_price_14_kanagawa,
)
