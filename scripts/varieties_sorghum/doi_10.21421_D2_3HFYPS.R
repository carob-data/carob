# R script for "carob"
# license: GPL (>=3)

## MISSING
# harvest_date, irrigated, N_fertilizer, P_fertilizer, K_fertilizer

carob_script <- function(path) {
   
"Farmer field level Trail data has been collected under HOPE Project - Farmer Field Trials at Ahmednagar Followup data for Phule Vasudha variety of Sorghum for the season 2009-10 and 2010-11. Grain Yield and Fodder Yield have been recorded in the villages Bhoirepathar, Hivarebajar, Jakhangaon, Pimpalgaonkauda, TakaliKhatgaon of Ahmednagar district of Maharashtra state."
   
   uri <- "doi:10.21421/D2/3HFYPS"
   group <- "varieties_sorghum"
   ff  <- carobiner::get_data(uri, path, group)
   
   meta <- carobiner::get_metadata(uri, path, group, major=1, minor=5, 
      data_organization ="ICRISAT", 
      publication= NA, 
      project= "HOPE", 
      data_type= "experiment", 
      response_vars= "yield;fwy_residue", 
      treatment_vars = "variety", 
      carob_contributor= "Cedric Ngakou", 
      carob_effort = NA,
      carob_date="2024-11-21"
   )
   
   f <- ff[basename(ff)=="Ahmednagar Followup data 2009-10 and 2010-11.xlsx"]
   
   r <- carobiner::read.excel(f, sheet = "Observation", na = c("", "."))
   ### Process paired improved and local varieties (Description sheet: q/acre -> * 247.105 kg/ha)
   d1 <- data.frame(
      trial_id = paste0("F", as.integer(as.factor(trimws(r$Farmer_name)))),
      location = trimws(r$Village),
      variety = trimws(r$Variety),
      variety_type = "improved",
      treatment = trimws(r$Variety),
      yield = as.numeric(r$GY_imp) * 247.105,
      fwy_residue = as.numeric(r$FY_imp) * 247.105,
      latitude = r$Latitude,
      longitude = r$Longitude
   )
   d2 <- data.frame(
      trial_id = paste0("F", as.integer(as.factor(trimws(r$Farmer_name)))),
      location = trimws(r$Village),
      variety = "Local",
      variety_type = "local",
      treatment = "Local",
      yield = as.numeric(r$GY_local) * 247.105,
      fwy_residue = as.numeric(r$Fy_local) * 247.105,
      latitude = r$Latitude,
      longitude = r$Longitude
   )
   d <- rbind(d1, d2)
   
   d$crop <- "sorghum"
   d$country <- "India"
   d$adm1 <- "Maharashtra"
   d$adm2 <- "Ahmednagar"
   d$geo_from_source <- TRUE
   d$planting_date <- "2009"
   d$on_farm <- TRUE
   d$is_survey <- FALSE
   d$inoculated <- FALSE
   d$yield_part <- "grain"

   carobiner::write_files(path, meta, d)
}

