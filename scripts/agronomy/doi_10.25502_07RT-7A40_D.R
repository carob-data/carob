# R script for "carob"

carob_script <- function(path) {
  
"Maize response to N and P. Tofa, A., Kamara, A. Y., Babaji, B. A., Ademulegun, T. D., & Aliyu, K. T. (2021). Maize response to N and P [Data set]. International Institute of Tropical Agriculture (IITA). doi:10.25502/07RT-7A40/D"
    
issues <- "
	Iburu and Zaria lack coordinates in the source file; coordinates are missing.
"

notes <- "
	Fertilizer types and K rates are unreported in the source data and omitted.
"

	uri <- "doi:10.25502/07RT-7A40/d"
	group <- "agronomy"
	ff	 <- carobiner::get_data(uri, path, group)
	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication=NA,
		carob_contributor="Henry Juarez",
		carob_effort = NA,
		carob_date="2022-03-24",
		data_type="experiment",
		project=NA,
		response_vars = "yield",
		treatment_vars = "N_fertilizer;P_fertilizer;variety",
		notes = NA
	)

	f <- ff[grep("^n.and.p.maize.trial_2015_16.csv", basename(ff), ignore.case=TRUE)]
	r <- read.csv(f)
	d <- data.frame(
		location=r$loc,
		variety=r$variety,
		planting_date = as.character(r$year),
		on_farm = TRUE,
		N_fertilizer = as.numeric(r$nrate),
		P_fertilizer = as.numeric(r$prate),
		country = "Nigeria",
		trial_id = paste(r$loc, r$year, sep = "_"),
		# swt500 = Weight of 500 seeds (g)
		seed_weight = r$swt500 * 2, 
		# total biomass (dry matter) to kg/ha
		dmy_total = r$tdmm2 * 10,
		yield = r$yield,
		flowering_days = as.numeric(r$flw50),
		silking_days = r$silk50
	)
	
	d$geo_from_source <- FALSE
	d$treatment <- paste0(d$variety, "_N", d$N_fertilizer, "P", d$P_fertilizer)
	d$is_survey <- FALSE
	d$crop <- "maize"
	d$yield_part <- "grain"
	d$irrigated <- NA
	
	d$yield_isfresh <- as.numeric(NA) #needs to be checked
	d$yield_moisture <- as.numeric(NA) #needs to be checked

	carobiner::write_files(meta, d, path=path, issues=issues, notes=notes)

}	
