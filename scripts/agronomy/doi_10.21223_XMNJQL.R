# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {
  
  "
Dataset for: Validation trials to validate AKILIMO recommendations in Rwanda

A set of 260 validation trials was conducted from the season 2021B onwards to compare AKILIMO recommendations with the blanket fertilizer recommendations in Rwanda
"
  
issues <- "
	Two yields above 100 t/ha are not possible and set to NA.
	Planting year is estimated from the harvest date.
	No variety or irrigation information.
"

  uri <- "doi:10.21223/XMNJQL"
  group <- "agronomy"
  ff <- carobiner::get_data(uri, path, group)
  
  meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
    data_organization = "CIP",
    publication = NA,
    project = "AKILIMO",
    design = NA,
    data_type = "on-farm experiment",
    treatment_vars = "N_fertilizer;P_fertilizer;K_fertilizer;fertilizer_type",
    response_vars = "yield;tuber_density",
    notes = NA,
    carob_contributor = "Maryam Yahya",
    carob_date = "2026-11-30",
    carob_LLM = "Claude Opus 5.5",
    carob_completion = 90,
    carob_effort = 1.0
  )
  
  f <- ff[basename(ff) == "01_Scaling_AKILIMO_yield_data.csv"]
  r <- read.csv(f, check.names=FALSE)
  country <- trimws(r$country)
  if (any(country != "RW")) stop("unexpected country code")
  
  # Rwanda AKILIMO 50 kg bag/ha protocol: NPK 17-17-17, DAP 18-46-0, Urea 46-0-0, MOP/KCl 0-0-60
  fert_tab <- data.frame(
    treat = c("NPK6", "NPK11", "NPK4_MOP2", "NPK4_DAP2", "NPK4_UREA2"),
    N = c(300*0.17, 550*0.17, 200*0.17, 200*0.17 + 100*0.18, 200*0.17 + 100*0.46),
    P = c(300*0.17, 550*0.17, 200*0.17, 200*0.17 + 100*0.46, 200*0.17) / 2.29,
    K = c(300*0.17, 550*0.17, 200*0.17 + 100*0.60, 200*0.17, 200*0.17) / 1.2051,
    amount = c(300, 550, 300, 300, 300),
    ftype = c("NPK", "NPK", "NPK;KCl", "NPK;DAP", "NPK;urea")
  )
  tr <- trimws(as.character(r$treat))
  fi <- match(tr, fert_tab$treat)
  
  # Parse ODK harvest evaluation date (dd-Mon-yy, English month abbreviations)
  lct <- Sys.getlocale("LC_TIME")
  Sys.setlocale("LC_TIME", "C")
  hdate <- as.character(as.Date(trimws(as.character(r$today)), "%d-%b-%y"))
  Sys.setlocale("LC_TIME", lct)
  
  area_m2 <- r$plotLength * r$plotWidth
  d <- data.frame(
    crop = "potato",
    country = "Rwanda",
    location = trimws(as.character(r$site)),
    latitude = r$Latitude,
    longitude = r$Longitude,
    elevation = r$Altitude,
    geo_from_source = TRUE,
    planting_date = ifelse(hdate < "2021-03-01", "2020", "2021"),
    harvest_date = hdate,
    treatment = tr,
    fertilizer_used = TRUE,
    fertilizer_type = fert_tab$ftype[fi],
    fertilizer_amount = fert_tab$amount[fi],
    N_fertilizer = fert_tab$N[fi],
    P_fertilizer = fert_tab$P[fi],
    K_fertilizer = fert_tab$K[fi],
    trial_id = trimws(as.character(r$KEY1)),
    plot_id = as.character(r$numeration),
    plot_area = area_m2,
    plot_length = r$plotLength,
    plot_width = r$plotWidth,
    plant_density = r$nrPlants / area_m2 * 10000,
    tuber_density = r$tubersNr / area_m2 * 10000,
    yield = r$tuberY * 1000,
    yield_part = "tubers",
    yield_isfresh = TRUE,
    yield_moisture = NA,
    on_farm = TRUE,
    is_survey = FALSE,
    irrigated = NA
  )
  
  # yields above 100 t/ha are not possible for potato
  d$yield[d$yield > 100000] <- NA
  
  carobiner::write_files(path, meta, d, issues=issues)
}
