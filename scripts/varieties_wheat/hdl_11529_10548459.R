# R script for "carob"

carob_script <- function(path) {
  
"The International Septoria Observation Nursery (earlier Septoria Monitoring Nursery – SMN) is a single replicate nursery that contains diverse spring bread wheat (Triticum aestivum) germplasm adapted to ME2 (High rainfall environment) and ME4 (Low rainfall, semi-arid environment) with total 50-100 entries and white/red grain color. (2011)"

  uri <- "hdl:11529/10548459"
  group <- "varieties_wheat"
  ff  <- carobiner::get_data(uri, path, group)
  
  meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
    data_organization = "CIMMYT",
    publication= NA,
    project="International Septoria Observation Nursery",
    data_type= "experiment",
    carob_contributor= "Robert Hijmans",
    carob_effort = NA,
    carob_date="2024-09-22",
    response_vars = "yield",
    treatment_vars = "variety_code"
  )
  
  proc_wheat <- carobiner::get_function("proc_wheat", path, group)
  d <- proc_wheat(ff)	

  # Occ 16 (Ocepar-Cascavel, Brazil): SOWING_DATE (2013-06-20) and EMERGENCE_DATE (2013-06-27) are in 2013,
  # so HARVEST_STARTING_DATE "Oct 28 2014" is a +1 year typo for 2013-10-28 (130 d winter-wheat cycle)
  i <- which(d$wide$trial_id == "21ST INTL. SEPTORIA OBS. SN_16" & d$wide$harvest_date == "2014-10-28")
  d$wide$harvest_date[i] <- "2013-10-28"

    carobiner::write_files(path, meta, d$wide, d$long)
}
