# R script for "carob"
# license: GPL (>=3)

## ISSUES

carob_script <- function(path) {
  
  "
Replication Data for: Estimation of outcrossing rates in intraspecific (Oryza sativa) 
and interspecific (Oryza sativa x Oryza glaberrima) rice under field conditions using 
using agro-morphological markers
"

notes <- "
	duplicate_of: the 15 records of 2013 are also in doi:10.7910/DVN/XNNP1X, that has more varieties.
"

  uri <- "doi:10.7910/DVN/GIOAPK"
  group <- "varieties_other"
  ff  <- carobiner::get_data(uri, path, group)
  
  meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
    data_organization = "AfricaRice",
    publication = "doi:10.1007/s10681-017-1872-x",
    related_to = "overlaps:doi_10.7910_DVN_XNNP1X",
    project = NA,
    design = NA,
    data_type = "experiment",
    treatment_vars = "variety",
    response_vars = "plant_height; grain_fill; heading_days", 
    notes = NA,
    carob_contributor = "Kora Simperegui",
    carob_date = "2026-08-18",
    carob_completion = 100,	
    carob_effort = 2
  )
  
  
  f <- ff[basename(ff) == "Outcrossing trial.xlsx"]

  r <- carobiner::read.excel(f)
  
	
  d <- data.frame(
    trial_id = paste(r$Location, r$Year, sep="-"), 
    block_id = as.character(r$Bloc),
    date = as.character(r$Year),
    country = "Benin",
    location = r$Location,
    crop = "rice", 
    variety = r$Cultivar,
    plant_height = r$PHt,
    grain_fill = r$GrnFlg,
    heading_days = r$Heading,
    on_farm = FALSE, 
    is_survey = FALSE, 
    planting_date = as.character(NA)
  )
  
  #adding the coordinates. Observation are all from Cotonou, Benin
  d$longitude <- 2.4182
  d$latitude <- 6.3758
  d$geo_from_source <- FALSE
  
  d$N_fertilizer <- d$P_fertilizer <- d$K_fertilizer <- as.numeric(NA)
  d$irrigated <- d$harvest_date <- d$yield <- d$yield_moisture <- d$yield_isfresh  <- NA
  d$yield_part <- "grain"

  # the plots of 2013; found by variety, block and flowering date
  d$duplicate_of <- ifelse(d$trial_id %in% "Cotonou-2013", "doi_10.7910_DVN_XNNP1X", NA)

  carobiner::write_files(path, meta, d, notes=notes)
}



