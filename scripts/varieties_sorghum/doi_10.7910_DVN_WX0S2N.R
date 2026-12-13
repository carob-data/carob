# R script for "carob"
# license: GPL (>=3)

## ISSUES


carob_script <- function(path) {

"
Drought genetics at Mieso 2014

Data on agronomic traits of maturity, plant height, grain yield, resistance/tolerance to biotic (insects and disease) and abiotic (drought) stress and plant aspect score collected for 408 entries under drought genetic study conducted at Mieso (Western Hararghe, Ethiopia) in 2014
"

	uri <- "doi:10.7910/DVN/WX0S2N"
	group <- "varieties_sorghum"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "PURDUE",
		publication = NA,
		project = NA,
		carob_effort = NA,
		carob_date = "2025-09-08",
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;plant_height;flowering_days;maturity_days;plant_density;head_density;pest_severity;disease_severity;drought_stress", 
		carob_contributor = "Cedric Ngakou",
		carob_completion = 100,	
		notes = NA
	)
	

	f <- ff[basename(ff) == "Drought genetics at Mieso 2014.xlsx"]

	r <- carobiner::read.excel(f, fix_names = TRUE)

	d <- data.frame(
		country = "Ethiopia",
		adm1 = "Oromia",
		adm2 = "West Hararghe",
		adm3 = "Mieso",
		location = r$Site,
		variety_type = r$Type,
		rep = as.integer(r$Replicate),
		variety = as.character(r$Genotype),
		treatment = as.character(r$Genotype),
		variety_pedigree = r$Pedigree,
		planting_date = as.character(r$Sown),
		flowering_days = r$DTF,
		plant_height = r$PHTMean,
		plot_length = r$PlotLength,
		plot_width = r$PlotWidth,
		plot_area = r$PlotArea,
		plant_density = 10000 * r$StandAtHarv / r$PlotArea,
		head_density = 10000 * r$Heads.Plot / r$PlotArea,
		pest_severity = as.character(r$InsectScore),
		disease_severity = as.character(r$DiseaseScore),
		drought_stress = as.character(r$DroughtScore),
		maturity_days = r$DTM,
		harvest_date = as.character(r$DateHarvest),
		plot_id = as.character(r$Plot),
		yield = r$YieldKg.Ha,
		stress = "drought",
		longitude = 40.7538,
		latitude = 9.2333,
		crop = "sorghum",
		yield_part = "grain",
		geo_from_source = FALSE,
		on_farm = NA,
		is_survey = FALSE,
		trial_id = "1",
		yield_moisture = as.numeric(NA),
		yield_isfresh = NA,
		irrigated = NA
	)
	
	d$N_fertilizer <- d$P_fertilizer <- d$K_fertilizer <- as.numeric(NA)

carobiner::write_files(path, meta, d)

}



