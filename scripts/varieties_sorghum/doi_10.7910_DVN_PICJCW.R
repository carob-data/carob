# R script for "carob"
# license: GPL (>=3)


carob_script <- function(path) {

"
High yield potential hybrids at Mieso 2014

Data on agronomic traits of maturity, plant height, grain yield, resistance/tolerance to biotic (insects and disease) and abiotic (drought) stress and plant aspect score collected for 7 selected high yield potential hybrids tested compared to a local hybrid check at Mieso (Western Hararghe, Ethiopia) in 2014
"

	uri <- "doi:10.7910/DVN/PICJCW"
	group <- "varieties_sorghum"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "PURDUE", #Purdue University
		publication = NA,
		project = NA,
		carob_effort = NA,
		carob_date = "2025-08-22",
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;plant_height;flowering_days;maturity_days;plant_density;pest_severity;drought_stress", 
		carob_contributor = "Cedric Ngakou",
		carob_completion = 100,	
		notes = NA
	)
	

	f <- ff[basename(ff) == "High yield potential hybrids at Mieso 2014.xlsx"]

	r <- carobiner::read.excel(f)

	d <- data.frame(
		country = "Ethiopia",
		adm1 = "Oromia",
		adm2 = "West Hararghe",
		adm3 = "Mieso",
		location = r$Site,
		plot_id = as.character(r$Plot),
		variety_type = r$Type,
		rep = as.integer(r$Replicate),
		variety = r$Genotype,
		treatment = r$Genotype,
		variety_pedigree = r$Pedigree,
		planting_date = as.character(r$Sown),
		flowering_days = r$DTF,
		plot_area = r$PlotArea,
		plant_height = r$PHTMean,
		plot_length = r$PlotLength,
		plot_width = r$PlotWidth,
		maturity_days = r$DTM,
		harvest_date = as.character(r$DateHarvest),
		plant_density = (r$StandAtHarv / r$PlotArea) * 10000,
		pest_severity = as.character(r$InsectScore),
		drought_stress = as.character(r$DroughtScore),
		yield = r$`YieldKg/Ha`,
		crop = "sorghum",
		longitude = 40.755,
		latitude = 9.232,
		yield_part = "grain",
		is_survey = FALSE,
		on_farm = NA,
		irrigated = NA,
		yield_moisture = as.numeric(NA),
		yield_isfresh = NA,
		geo_from_source = FALSE,
		trial_id = "1"
	)

	d$N_fertilizer <- d$P_fertilizer <- d$K_fertilizer <- as.numeric(NA)
		
	
	carobiner::write_files(path, meta, d)
}


