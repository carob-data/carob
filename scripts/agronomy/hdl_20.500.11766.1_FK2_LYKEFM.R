# R script for "carob"

carob_script <- function(path) {

"Final dataset from agronomic experiment in Gumara Maksegnit (2016), as elaborated by GARC researcher in charge for this trial (Baye Ayalew). Please contact author and contact person at ICARDA to obtain more detailed metadata or to propose collaboration."
   
issues <- "
	Only Mandie biomass is divided by 1000; verify biomass units across both farms.
	plant_height is multiplied by 10 although the dictionary already specifies cm.
	Worku coordinates (38.056, 10.401) fall in southern Ethiopia rather than Gumara Maksegnit.
	Verify crop (teff) and planting/harvest date mapping against the source dictionary.
"

notes <- "
	P and K fertilizer rates are not reported in the dataset (stored as NA).
"

   uri <- "hdl:20.500.11766.1/FK2/LYKEFM"
   group <- "agronomy"
   ff <- carobiner::get_data(uri, path, group)
  
   meta <- carobiner::get_metadata(uri, path, group, major=6, minor=0,
      project=NA, 
      publication="hdl:20.500.11766/5084",
      data_organization = "ARARI", 
      data_type="on-farm experiment", 
      carob_contributor="Cedric Ngakou", 
      carob_effort = NA,
      carob_date="2023-11-10",
	  response_vars = "yield",
	  treatment_vars = "N_fertilizer;N_splits",
	  notes = NA
   )
   
  ## process file(s)
    
    r1 <- read.csv(ff[basename(ff)=="Mandie_s_Farm.csv"],sep = ";")
    r2 <- read.csv(ff[basename(ff)=="Worku_s_Farm.csv"],sep = ";") 

    d1 <- data.frame(
        year = r1$Year,
        treatment = r1$Treatment,
        rep = r1$Replicate,
        plant_height = r1$Plant_Height,
        dmy_total = r1$Biomass / 1000,
        yield = r1$Yield,
        site = "Mandie"
    )
    d2 <- data.frame(
        year = r2$Year,
        treatment = r2$Treatment,
        rep = r2$Replicate,
        plant_height = r2$Plant_Height,
        dmy_total = r2$Biomass,
        yield = r2$Yield,
        site = "Worku"
    )
	
    # append d1 and d2
    d <- rbind(d1, d2)
    
    ## process the treatment file 
    r3 <- read.csv(ff[basename(ff)=="Treatment.csv"], sep = ";") 
	r3 <- r3[!is.na(r3$Treatment), ]
	
    d3 <- data.frame(
        treatment = r3$Treatment,
        N_fertilizer = r3$Nitrogen_Rate,
        Treatment1 = paste("plant_till_boot", r3$N_Planting, r3$N_Tillering, r3$N_Booting, sep = "_"),
        N_splits = as.integer(pmax(0, rowSums(r3[, c("N_Planting", "N_Tillering", "N_Booting")] > 0) - 1))
    )
    
    # merge d3 with d
    d <- merge(d, d3, by="treatment", all.x = TRUE)
    d$treatment <- d$Treatment1
    d$planting_date <- ifelse(d$year == 1, "2013-06-03", "2014-06-08")
    d$harvest_date <- ifelse(d$year == 1, "2013-10-25", "2014-10-27")
    d$Treatment1 <- d$year <- NULL
    #add columns
	d$crop <- "teff"
	
	d$country <- "Ethiopia"
	d$location <- "Gumara Maksegnit"
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$irrigated <- FALSE
	d$inoculated <- FALSE
	d$yield_part <- "grain" 
	d$trial_id <- paste(d$site, substr(d$planting_date, 1, 4), sep = "_")
   ## add lon and lat
   # EGB:
   # EPSG:32637 (https://epsg.io/map#srs=32637&x=349106&y=1373852&z=5&layer=streets)
	d$longitude <- 38.056
	d$latitude <- 10.401
	d$longitude[d$site == "Mandie"] <- 37.583
	d$latitude[d$site == "Mandie"] <- 12.421
  d$geo_from_source <- FALSE

	d$P_fertilizer <- d$K_fertilizer <- as.numeric(NA)
   
   ##  fix dmy_total range
   #d$dmy_total[d$dmy_total>20000] <- NA
   ## CN 
   # the plant_height values are very low. The unit is given in cm, but I suppose this is probably an error.
   # assuming it was in dm and convert into cm
   d$plant_height <- d$plant_height * 10
	d$yield_isfresh <- as.numeric(NA) #needs to be checked
	d$yield_moisture <- as.numeric(NA) #needs to be checked

   carobiner::write_files(meta, d, path=path, issues=issues, notes=notes)	
}


