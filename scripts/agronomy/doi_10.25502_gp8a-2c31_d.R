# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Agronomy Data, Kano, Nigeria under KSADP project

A 5-year development project titled; Kano State Agro-Pastoral Development Project (KSADP). The project aims to reach 450,000 smallholder farmers and enhance crop production and livestock productivity in Kano State
"

issues <- "
	Dataset description mentions only Kano State, yet location data includes both Bayero University (Kano) and Zaria (Kaduna).
	Verify whether Zaria was an on-station or on-farm trial (on_farm set to NA for Zaria).
"

notes <- "
	Two physically impossible silking_days values (> maturity_days: Plot 218 = 175 d vs maturity 106 d; Plot 219 = 174 d vs maturity 103 d) and one negative anthesis_days value (Plot 123: D50TAS = -38) are set to NA.
	harvest_date, P_fertilizer, K_fertilizer, fertilizer_type, and irrigated are not reported in the dataset.
"

	uri <- "doi:10.25502/gp8a-2c31/d"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)


	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "Kano State Agro-Pastoral Development Project (KSADP)",
		design = NA,
		data_type = "experiment",
		treatment_vars = "N_fertilizer",
		response_vars = "yield;silking_days;maturity_days;harvest_index", 
		carob_contributor = "Illiana Kwenda",
		carob_date = "2026-09-25",
		carob_completion = 90,	
		carob_effort = 5
	)
	
	f2 <- ff[basename(ff) == "maize-experimental-data.csv"]

	r2 <- read.csv(f2)

	d <- data.frame(
		country = "Nigeria",
		location = r2$loc,
		plot_id = as.character(r2$Plot_No),
		variety = r2$Variety,
		planting_date = as.character(as.Date(r2$Planting_Date, format = "%m/%d/%Y")),
		yield = r2$yield,
		plant_height = r2$PLHT,
		anthesis_days = ifelse(r2$D50TAS > 0, r2$D50TAS, NA),
		silking_days = ifelse(r2$DYSK50 > r2$maturity, NA, r2$DYSK50),
		maturity_days = r2$maturity,
		yield_moisture = r2$MC,
		dmy_stems = r2$stmwt_m2 * 10, # g/m2 -> kg/ha
		dmy_leaves = r2$lvwt_m2 * 10, # g/m2 -> kg/ha
		dmy_total = r2$tdm_m2 * 10, # g/m2 -> kg/ha
		harvest_index = r2$HI,
		rep = r2$rep,
		LAI = r2$LAI,
		IPAR = r2$IPAR,
		seed_weight = r2$swt100 * 10,
		SPAD = r2$SPAD,
		N_fertilizer = as.numeric(sub("N", "", r2$Nrate)),
		crop = "maize"
	)
	
	d$location[d$location == "Buk"] <- "Bayero University"		
	d$trial_id <- ifelse(is.na(d$planting_date), d$location, paste0(d$location, "_", substr(d$planting_date, 1, 4)))
	
	d$on_farm <- ifelse(d$location == "Bayero University", FALSE, NA)
	d$is_survey <- FALSE 

	### The dataset discription says the study was done in Kano state, yet the data has two locations Buk and Zaria. With Buk = University Kano but Zaria is Kuduna State
	 ## 
	geo <- data.frame(
	    adm1 = c("Kaduna", "Kano"),
	    adm2 = c("Zaria", "Kano"),
	    location = c("Zaria", "Bayero University"), # assuming BUK Agricultue Faculty
	    longitude = c(7.7143, 8.423),
	    latitude = c(11.0231, 11.973),
	    geo_uncertainty = c(16966, NA),
	    geo_source = c("GADM 4.1, adm2", "Google Maps")
	)

	d <- merge(d, geo, by = "location", all.x = TRUE) 
	d$geo_from_source <- FALSE
	d$yield_part <- "grain"
   
	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}


