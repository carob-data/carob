# R script for "carob"

carob_script <- function(path) {
  
"The International Bread Wheat Screening Nursery (IBWSN) is designed to rapidly assess a large number of advanced generation (F3-F7) lines of spring bread wheat under Mega-environment 1 (ME1) which represents diversity for a wide range of latitudes, climates, daylengths, fertility conditions, water management, and (most importantly) disease conditions. The distribution of these nurseries is deliberately biased toward the major spring wheat regions of the world where the diseases of wheat are of high incidence. It is distributed to 180 locations and contains 300-450 entries. (2009)"

  uri <- "hdl:11529/10440"
  group <- "varieties_wheat"
  ff  <- carobiner::get_data(uri, path, group)
  
  meta <- carobiner::get_metadata(uri, path, group, major=4, minor=1,
    data_organization = "CIMMYT",
    publication= NA,
    project="International Bread Wheat Screening Nursery",
    data_type= "experiment",
    carob_contributor= "Robert Hijmans",
    carob_date="2024-10-06",
    response_vars = "yield",
    treatment_vars = "variety_code"
  )
  
  proc_wheat <- carobiner::get_function("proc_wheat", path, group)
  d <- proc_wheat(ff)	

  # Occ 84 (Hissar) has EMERGENCE_DATE (2010-01-03) copied into HARVEST_STARTING_DATE (8 d after sowing)
  i <- which(d$wide$trial_id == "42ND INTL. BREAD WHEAT SN_84" & d$wide$harvest_date == "2010-01-03")
  d$wide$harvest_date[i] <- NA_character_

  # Occ 83 (Rancho Jamaica, Mexico): entire site is systematically inflated (median 13,867, 56/167 plots >15,000,
  # max 28,166.5 kg/ha); YIELD_FACTOR = 16.6666 uses 2 rows x 2 m x 15 cm = 0.60 m2 (ignoring raised-bed furrow
  # width, as confirmed by co-located 30ESWYT_13 and 41IDYN_49 sown the same day with 7.5 m2 bed plots)
  d$wide$yield[which(d$wide$trial_id == "42ND INTL. BREAD WHEAT SN_83")] <- NA_real_

  # Single impossible plot outliers (>19,000 kg/ha) at Nobaria (Occ 515: 20,000 vs next 12,000, median 6,000)
  # and Gemmeiza (Occ 511: 19,800 vs next 15,000, median 10,000)
  i <- which(d$wide$trial_id %in% c("42ND INTL. BREAD WHEAT SN_511", "42ND INTL. BREAD WHEAT SN_515") & d$wide$yield > 19000)
  d$wide$yield[i] <- NA_real_

    carobiner::write_files(path, meta, d$wide, d$long)
}
