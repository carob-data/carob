# R script for "carob"
# ISSUE
# 6 stations have 0 minutes in latitude or longitude in the Loc_data file, giving whole-degree coordinates. Giza Res. Inst. (Egypt; source 31N 30E, apparently lat/lon swapped) was re-geocoded to Giza city (link inline). Wheat Testing Station, BARI (Bangladesh; 25N 89E) could not be identified and is kept with geo_uncertainty = 111000 m, as are Kulumsa, Misurata, Ain Nzagh and Gachsaran (Gachsaran longitude 50E may be ~80 km west of the actual station).

carob_script <- function(path) {

"Within the framework of SATYN, two types of nurseries are produced: SATYN series with odd numbers are lines for drought-stressed areas, and SATYN series with even numbers are lines for heat stress conditions. These nurseries have been phenotyped in the major wheat-growing mega environments through the International Wheat Improvement Network (IWIN) and the Cereal System Initiative for South Asia (CSISA) network, which included a total of 136 environments (site-year combinations) in major spring wheat-growing countries such as Bangladesh, China, Egypt, India, Iran, Mexico, Nepal, and Pakistan. (2018)"

  uri <- "hdl:11529/10548401"
  group <- "varieties_wheat"
  ff  <- carobiner::get_data(uri, path, group)
  
  meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
    data_organization = "CIMMYT",
    publication= NA,
    project="Stress Adapted Trait Yield Nurseries",
    data_type= "experiment",
    response_vars = "yield",
    treatment_vars = "variety_code;longitude;latitude",
    carob_contributor= "Blessing Dzuda",
    carob_effort = NA,
    carob_date="2024-07-04"
  )
    
  proc_wheat <- carobiner::get_function("proc_wheat", path, group)
  d <- proc_wheat(ff)	
  
  # coordinates with 0 minutes in source become whole degrees; may be missing minutes (up to ~1 degree ~ 111 km)
  d$wide$geo_uncertainty <- as.numeric(NA)
  i <- which(d$wide$latitude %% 1 == 0 | d$wide$longitude %% 1 == 0)
  d$wide$geo_uncertainty[i] <- 111000
  
  i <- d$wide$country == "Egypt" & d$wide$location == "Giza Res. Inst."
  d$wide$latitude[i] <- 30.00944                                         #https://www.geonames.org/360995
  d$wide$longitude[i] <- 31.20861
  d$wide$geo_from_source[i] <- FALSE
  d$wide$geo_uncertainty[i] <- 5000                                      #Giza city centre; institute location within Giza not known
  
  carobiner::write_files(path, meta, d$wide, d$long)
}

