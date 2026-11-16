devtools::load_all()

years <- 1990:2025

septembers <- lapply(years, function(y) {
  get_temps(paste0(y, "-09-01"), paste0(y, "-09-30"))
}) |>
  dplyr::bind_rows()

usethis::use_data(septembers, overwrite = TRUE)
