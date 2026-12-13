# R script for "carob"
# license: GPL (>=3)

## ISSUES


carob_script <- function(path) {

"
Drought genetics at Kobo 2014

Data on agronomic traits of maturity, plant height, grain yield, resistance/tolerance to biotic (insects and disease) and abiotic (drought) stress and plant aspect score collected for 408 entries under drought genetic study conducted at Kobo (North Wello, Ethiopia) in 2014
"

	uri <- "doi:10.7910/DVN/PBJEZT"
	group <- "varieties_sorghum"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "PURDUE",
		publication = NA,
		project = NA,
		carob_effort = NA,
		carob_date = "2025-09-03",
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;plant_height;flowering_days;maturity_days;plant_density;head_density;pest_severity;disease_severity;drought_stress", 
		carob_contributor = "Cedric Ngakou",
   	carob_completion = 100,	
		notes = NA
	)
	

	f1 <- ff[basename(ff) == "Drought genetics at Kobo 2014.xlsx"]

	r1 <- carobiner::read.excel(f1, sheet="Drought genetics kobo", fix_names = TRUE)

	d <- data.frame(
		country = "Ethiopia",
		adm1 = "Amhara",
		adm2 = "North Wello",
		adm3 = "Kobo",
		location = r1$Site,
		plot_id = as.character(r1$Plot),
		variety_type = r1$Type,
		rep = as.integer(r1$Replicate),
		variety = as.character(r1$Genotype),
		treatment = as.character(r1$Genotype),
		variety_pedigree = r1$Pedigree,
		planting_date = as.character(r1$Sown),
		flowering_days = r1$DTF,
		plant_height = r1$PHTMean,
		plot_length = r1$PlotLength,
		plot_width = r1$PlotWidth,
		plot_area = r1$PlotArea,
		plant_density = 10000 * r1$StandAtHarv / r1$PlotArea,
		head_density = 10000 * r1$Heads.Plot / r1$PlotArea,
		pest_severity = as.character(r1$InsectScore),
		disease_severity = as.character(r1$DiseaseScore),
		drought_stress = as.character(r1$DroughtScore),
		root_lodging = as.character(r1$RootLodging),
		stalk_lodging = as.character(r1$StemLodging),
		bird_damage = as.character(r1$BirdDamage),
		maturity_days = r1$DTM,
		harvest_date = as.character(r1$DateHarvest),
		yield = r1$YieldKg.Ha,
		stress = "drought",
		longitude = 39.643,
		latitude = 12.1038,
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


