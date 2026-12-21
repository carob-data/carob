# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Final dataset from agronomic experiment in Gumara Maksegnit (2016), as elaborated by GARC researcher in charge for this trial (Baye Ayalew). Please contact author and contact person at ICARDA to obtain more detailed metadata or to propose collaboration."
   
issues <- "
	Mandie Biomass is 1000x larger than Worku (divided by 1000) and equals Yield / 0.9 exactly for all 48 rows; likely a source error.
	Plant_Height (1.0-5.2) and Tillers_N (33.3-79.3) appear swapped and are identical across both farms; omitted until verified.
	Both farm CSVs contain only Year 1 despite DataDictionary_Introduction mentioning two years (2013 and 2014).
"

notes <- "
	Crop set to wheat per DataDictionary_Introduction, DataDictionary_UniqueIdentifier (AGROVOC bread wheat), and publication hdl:20.500.11766/5084 (ElementDescription had a teff typo).
	Biomass mapped to fwy_total and yield_isfresh = TRUE per DataDictionary_ElementDescription (fresh biomass; grain yield not adjusted for moisture).
	Farm coordinates converted from source UTM EPSG:32637 in DataDictionary_Introduction (geo_from_source = TRUE).
	P_fertilizer, K_fertilizer, and yield_moisture are not reported in the dataset.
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
	  treatment_vars = "N_fertilizer;N_splits"
   )
   
  ## process file(s)
    
    r1 <- read.csv(ff[basename(ff)=="Mandie_s_Farm.csv"],sep = ";")
    r2 <- read.csv(ff[basename(ff)=="Worku_s_Farm.csv"],sep = ";") 

    d1 <- data.frame(
        year = r1$Year,
        treatment = r1$Treatment,
        rep = as.integer(r1$Replicate),
        # DataDictionary_ElementDescription: fresh biomass; Mandie is 1000x larger (g/ha vs kg/ha)
        fwy_total = r1$Biomass / 1000,
        yield = r1$Yield,
        site = "Mandie"
    )
    d2 <- data.frame(
        year = r2$Year,
        treatment = r2$Treatment,
        rep = as.integer(r2$Replicate),
        fwy_total = r2$Biomass,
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
	# Bread wheat per DataDictionary_Introduction, UniqueIdentifier (AGROVOC c_14386), and hdl:20.500.11766/5084
	d$crop <- "wheat"
	
	d$country <- "Ethiopia"
	d$location <- "Gumara Maksegnit"
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$irrigated <- FALSE
	d$inoculated <- FALSE
	d$yield_part <- "grain" 
	d$trial_id <- paste(d$site, substr(d$planting_date, 1, 4), sep = "_")
	# Converted from UTM Zone 37N (EPSG:32637) in DataDictionary_Introduction.csv:
	# Worku (349106 E, 1373852 N) and Mandie (346012 E, 1373577 N)
	d$longitude <- 37.6118
	d$latitude <- 12.4242
	d$longitude[d$site == "Mandie"] <- 37.5833
	d$latitude[d$site == "Mandie"] <- 12.4215
	d$geo_from_source <- TRUE

	# DataDictionary_ElementDescription: grain yield not adjusted for moisture during weighing
	d$yield_isfresh <- TRUE

   carobiner::write_files(meta, d, path=path, issues=issues, notes=notes)	
}


