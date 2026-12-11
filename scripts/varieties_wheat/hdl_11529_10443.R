# R script for "carob"


carob_script <- function(path) {
  
"The International Bread Wheat Screening Nursery (IBWSN) is designed to rapidly assess a large number of advanced generation (F3-F7) lines of spring bread wheat under Mega-environment 1 (ME1) which represents diversity for a wide range of latitudes, climates, daylengths, fertility conditions, water management, and (most importantly) disease conditions. The distribution of these nurseries is deliberately biased toward the major spring wheat regions of the world where the diseases of wheat are of high incidence. It is distributed to 180 locations and contains 300-450 entries. (2011)"

  uri <- "hdl:11529/10443"
  group <- "varieties_wheat"
  ff  <- carobiner::get_data(uri, path, group)
  
  meta <- carobiner::get_metadata(uri, path, group, major=4, minor=1,
    data_organization = "CIMMYT",
    publication= NA,
    project="International Bread Wheat Screening Nursery",
    data_type= "experiment",
    carob_contributor= "Robert Hijmans",
    carob_effort = NA,
    carob_date="2024-10-06",
    response_vars = "yield",
    treatment_vars = "variety_code"
  )
  
  proc_wheat <- carobiner::get_function("proc_wheat", path, group)
  d <- proc_wheat(ff)	

  # Occ 168 (El Fuerte, Bolivia, rainfed): entire site's yields are corrupted by a wrong YIELD_FACTOR/unit
  # (min 8,048, median 10,264, max 26,720 kg/ha across 283 lines with 79 cm median height; YIELD_FACTOR = 16
  # assumes 1 row x 2.5 m x 25 cm vs 2 rows / YIELD_FACTOR = 8 and 0.4-1.6 t/ha in co-located 22HRWSN_93)
  d$wide$yield[which(d$wide$trial_id == "44TH INTL. BREAD WHEAT SN_168")] <- NA_real_

    carobiner::write_files(path, meta, d$wide, d$long)
}
