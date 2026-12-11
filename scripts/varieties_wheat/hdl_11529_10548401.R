# R script for "carob"
# ISSUE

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

  # Occ 58 (India, Wheat Res. Unit, sown 2018-11-27, heading ~66 d): 2019-01-04 is a DD/MM swap of 01/04/2019 (2019-04-01)
  d$wide$harvest_date[which(d$wide$trial_id == "8TH STRESS ADAPTIVE TRAIT YN_58" & d$wide$harvest_date == "2019-01-04")] <- "2019-04-01"

  carobiner::write_files(path, meta, d$wide, d$long)
}

