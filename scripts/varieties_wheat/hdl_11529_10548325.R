# R script for "carob"
# ISSUE
# 4 stations have 0 minutes in latitude or longitude in the Loc_data file, giving whole-degree coordinates. 
# Giza Res. Inst. (Egypt; source 31N 30E) and Staur Exp. Stn. (Norway) had both axes whole and were re-geocoded to town level (links inline)


carob_script <- function(path) {
  
  "The International Bread Wheat Screening Nursery (IBWSN) is designed to rapidly assess a large number of advanced generation (F3-F7) lines of spring bread wheat under Mega-environment 1 (ME1) which represents diversity for a wide range of latitudes, climates, daylengths, fertility conditions, water management, and (most importantly) disease conditions. The distribution of these nurseries is deliberately biased toward the major spring wheat regions of the world where the diseases of wheat are of high incidence. It is distributed to 180 locations and contains 300-450 entries. (2006)"
  
  uri <- "hdl:11529/10548325"
  group <- "varieties_wheat"
  ff <- carobiner::get_data(uri, path, group)
  
  meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
    project="International Bread Wheat Screening Nursery",
    publication = NA,
    data_organization = "CIMMYT",
    carob_contributor="Mitchelle Njukuya",
    carob_effort = NA,
    carob_date="2024-06-04",   
    data_type="on-station experiment",
    response_vars = "yield",
    treatment_vars = "variety_code"
  )
  
  proc_wheat <- carobiner::get_function("proc_wheat", path, group)
  d <- proc_wheat(ff)
  
  # coordinates with 0 minutes in source become whole degrees; may be missing minutes (up to ~1 degree ~ 111 km)
  d$wide$geo_uncertainty <- as.numeric(NA)
  i <- which(d$wide$latitude %% 1 == 0 | d$wide$longitude %% 1 == 0)
  d$wide$geo_uncertainty[i] <- 111000
  
  i <- d$wide$country == "Egypt" & d$wide$location == "Giza Res. Inst."
  d$wide$latitude[i] <- 30.00944 # https://www.geonames.org/360995
  d$wide$longitude[i] <- 31.20861
  d$wide$geo_from_source[i] <- FALSE
  d$wide$geo_uncertainty[i] <- 5000 # Giza city centre; institute location within Giza not known
  i <- d$wide$country == "Norway" & d$wide$location == "Staur Exp. Stn."
  d$wide$latitude[i] <- 60.71804 # https://en.wikipedia.org/wiki/Stangebyen
  d$wide$longitude[i] <- 11.19414
  d$wide$geo_from_source[i] <- FALSE
  d$wide$geo_uncertainty[i] <- 7000 # Staur farm is ~7 km west of Stange centre (https://snl.no/Staur)
  
  carobiner::write_files(path, meta, d$wide, d$long)
}
