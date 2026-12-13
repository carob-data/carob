# R script for "carob"
# license: GPL (>=3)

## ISSUES
# Despite title "Pune FLD data 2011-12", the raw data file contains the exact same 120 Ahmednagar records as doi:10.21421/D2/OVLMYM; candidate for rejection as duplicate.

carob_script <- function(path) {
   
"Farmer field level Trail data has been collected under HOPE Project - Farmer Field Trials at Pune- Sorghum for the season 2011-12 Grain Yield and Fodder Yield have been recorded in different villages"
  
   uri <- "doi:10.21421/D2/UFNY3A"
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
      carob_date="2024-11-14"
   )
   
   f <- ff[basename(ff)=="Pune FLD data 2011-12.xlsx"]
   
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
      adm2= "Ahmednagar",
      planting_date= "2011"
   )
   
   d$on_farm <- TRUE
   d$is_survey <- FALSE
   d$inoculated <- FALSE
   d$yield_part <- "grain"
   
   geo <- data.frame(
      location= c("Vanjarwadi, Tal Jamkhed  Dist- A’Nagar", "Tisgaon, Tal Nagar, Dist- A’Nagar", "Kombali, Tal Karjat,  Dist- A’ Nagar", "Joukhede, Tal Nagar, Dist- A’Nagar",
                  "Datta’s Shingwe, Tal Pathardi Dist-A’Nagar", "Dhamori, Tal Rahuri, Dist- A’Nagar", "Datta’s Shingwe, TalPathardi Dist-A’Nagar", "Datta’s Shingwe, TalPathardi Dist- A’Nagar", "Khare Karjune, Tal Nagar, Dist- A’ Nagar", "Pimpalgaonwaga, Tal. Tal Nagar, Dist- A’ Nagar", "vambori, Tal Rahuri, Dist-A’Nagar", "Chinchole, Tal Rahuri,  Dist- A’ Nagar", "Kolhar,  Tal Pathrdi, Dist- A’ Nagar"),
      latitude= c(18.7384, 19.19108, 18.723009, 19.10279, 19.28088, 19.17653, 19.28082, 19.28082, 19.1624320, 19.064139, 19.290014, 19.370, 19.205724),
      longitude= c(75.31240, 75.07004, 74.916656, 74.7748, 74.90930, 75.176648, 74.909329, 74.909329, 74.630510, 74.609613, 74.73153, 74.660, 74.8893)
   )
   d$geo_from_source <- FALSE
   
   d <- merge(d, geo, by="location", all.x = TRUE)

   carobiner::write_files(path, meta, d)
}

