# R script for "carob"


carob_script <- function(path) {
  
  "CIMMYT annually distributes improved germplasm developed by its researchers and partners in international nurseries trials and experiments. The High Rainfall Wheat Screening Nursery (HRWSN) contains spring bread wheat (Triticum aestivum) germplasm adapted to high rainfall areas (Mega-environment 2). (2017)"
  
  uri <- "hdl:11529/10548048"
  group <- "varieties_wheat"
  ff <- carobiner::get_data(uri, path, group)
  
  meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
    project="High Rainfall Wheat Screening Nursery",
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
  
  # Fix misplaced coordinates sourced from  GeoNames
  # https://www.geonames.org/360993
  # Parsabad, Moghan Ars -Spii (Iran) https://www.geonames.org/121380
  # Allonnes (France) https://www.geonames.org/3038085
  
  geo_fix <- data.frame(
  	country  = c("Egypt", "Iran", "France"),
  	location = c("Gemmeiza A.R.S.", "Parsabad, Moghan Ars -Spii", "Allonnes"),
  	lon_new  = c(31.1256, 47.9175, 1.6561),
  	lat_new  = c(30.7892, 39.6483, 48.3306)
  )
  
  w <- d$wide
  i <- match(paste(w$country, w$location), paste(geo_fix$country, geo_fix$location))
  k <- !is.na(i)
  w$longitude[k] <- geo_fix$lon_new[i[k]]
  w$latitude[k]  <- geo_fix$lat_new[i[k]]
  d$wide <- w
  
  carobiner::write_files(path, meta, d$wide, d$long)
}
