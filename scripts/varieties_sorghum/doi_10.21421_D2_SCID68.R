# R script for "carob"


carob_script <- function(path) {
   
"Farmer field level Trail data has been collected under HOPE Project - Farmer Field Trials at Solapur - Sorghum for the season 2011-12 Grain Yield and Fodder Yield have been recorded in different villages"
   
   uri <- "doi:10.21421/D2/SCID68"
   group <- "varieties_sorghum"
   ff  <- carobiner::get_data(uri, path, group)
   
   meta <- carobiner::get_metadata(uri, path, group, major=1, minor=4, 
      data_organization ="ICRISAT", 
      publication= NA, 
      project= "HOPE", 
      data_type= "experiment", 
      response_vars= "yield;fwy_residue", 
      treatment_vars = "variety", 
      carob_contributor= "Cedric Ngakou", 
      carob_effort = NA,
      carob_date="2024-11-18"
   )
   
   f <- ff[basename(ff)=="Solapur FLD data 2011-12.xlsx"]
   
   r <- carobiner::read.excel(f,sheet = "Observation", na=c("", "."))
   ### Process data
   
   d <- data.frame(
      trial_id= paste0("F", as.integer(as.factor(trimws(r$Farmer_name)))),
      location= trimws(gsub("A/P-", "", r$Village)),
      variety= trimws(r$Variety),
      treatment= trimws(r$Variety),
      yield= as.numeric(r$Grain_Yield)*100,
      fwy_residue= as.numeric(r$Fodder_Yield)*100,
      crop= "sorghum",
      country= "India",
      adm1= "Maharashtra",
      adm2= "Solapur",
      planting_date= "2011"
   )
   
   d <- d[!is.na(d$yield) | !is.na(d$fwy_residue), ]
   d$on_farm <- TRUE
   d$is_survey <- FALSE
   d$inoculated <- FALSE
   d$yield_part <- "grain"
   
   geo <- data.frame(
      location= c("Bandarkapthe Tal SouthSolapur, Dist- Solapur", "Degaon Tal Pandharpur, Dist- Solapur", "Raleras Tal North Solapur, Dist- Solapur", "Maniknal, Tal Jat, Dist: Sangli", "Vaikwak Tal SouthSolapur, Dist- Solapur", "Kombhali, Tal Karjat, Dist. A, Nagar", "Mulegaon Tal South Solapur, Dist- Solapur", "Mangi No.1 Tal Karmala, Dist- Solapur", "Anjangao(khu) Tal Madha, Dist- Solapur", "Bhogaon Tal North Solapur, Dist- Solapur",    
                  "Panmangrul Tal Akhalkot, Dist- Solapur", "Achegaon Tal South Solapur, Dist- Solapur"),
      latitude= c(17.8929601, 17.6659105, 18.00216, 17.163, 17.66570, 18.72285, 17.685554, 18.405339, 17.93644, 17.73297, 17.52479, 17.560),
      longitude= c(75.024468, 75.864956, 75.82378, 75.349, 75.90522, 74.917386, 75.968907, 75.195278, 75.54618, 75.89036, 76.20565, 76.008)
   )
   d$geo_from_source <- FALSE
   
   d <- merge(d, geo, by="location", all.x = TRUE)

   carobiner::write_files(path, meta, d)
}

