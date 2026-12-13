# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Test cross hybrids Mieso 2015

Data on agronomic traits of maturity, plant height, grain yield and plant aspect score collected for 309 experimental test cross hybrids, two hybrid and two OPV checks evaluated at Mieso (Western Hararghe, Ethiopia) in 2015
"

	uri <- "doi:10.7910/DVN/ZCDT5U"
	group <- "varieties_sorghum"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "PURDUE",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "variety",
		response_vars = "yield;seed_weight;plant_height;emergence_days;flowering_days;maturity_days;drought_stress;bird_damage;stalk_lodging;root_lodging;head_density;plant_density", 
		carob_contributor = "Illiana Kwenda",
		carob_date = "2026-07-16",
		carob_completion = 100,	
		carob_effort = 1
	)

	f <- ff[basename(ff) == "Test cross hybrids Mieso 2015.xlsx"]
	r <- carobiner::read.excel(f)
	
	d <- data.frame(
	  country = "Ethiopia",
	  adm2 = "West Hararghe",
	  adm3 = r$Site,
	  plot_id = as.character(r$Plot),
	  planting_date = format(as.Date(r$Sown, format = "%d/%m/%Y"), "%Y-%m-%d"),
	  harvest_date = format(as.Date(r$DateHarvest, format = "%d/%m/%Y"), "%Y-%m-%d"),
	  plot_area = r$PlotArea,
	  treatment = as.character(r$Genotype),
	  variety = as.character(r$Genotype),
	  variety_pedigree = r$Pedigree,
	  variety_type = "test cross hybrids",
	  rep = as.integer(r$Replicate),
	  plant_height = r$PHTMean,
	  maturity_days = r$DTM,
	  flowering_days = r$DTF,
	  emergence_days = as.numeric(r$DTE),
	  yield = r$`YieldKg/Ha`,
	  seed_weight = r$`1000GW`,
	  disease_severity = as.character(r$DiseaseScore),
	  pest_severity = as.character(r$InsectScore),
	  drought_stress = as.character(r$DroughtScore),
	  bird_damage = as.character(r$BirdDamage),
	  stalk_lodging = as.character(r$StemLodging),
	  root_lodging = as.character(r$RootLodging),
	  plant_density = 10000 * r$StandAtHarv / r$PlotArea,
	  head_density = 10000 * r$`Heads/Plot` / r$PlotArea,
	  crop = "sorghum"
	)
	
	d$variety_type[d$variety == "ESH-1"] <- "hybrid"
	d$variety_type[d$variety == "ESH-3"] <- "hybrid"
	d$variety_type[d$variety == "Melkam"] <- "OPV"
	d$variety_type[d$variety == "Dekeba"] <- "OPV"
	
	
	d$trial_id <- r$Type
	d$on_farm <- TRUE 
	d$is_survey <- FALSE 
	d$irrigated <- NA
	
	#coordinates and geo_uncertainty were obtained from adm3 = Mieso
	d$longitude <- 40.5638
	d$latitude <- 9.1779
	d$geo_uncertainty <- 51603 
	d$geo_source <- "GADM 4.1, adm3"
	d$geo_from_source <- FALSE
	
	d$P_fertilizer <- d$K_fertilizer <- d$N_fertilizer <- as.numeric(NA)
	d$fertilizer_type <- NA
	d$yield_part <- "grain"
	d$yield_isfresh <- NA
	d$yield_moisture <- as.numeric(NA)
	
	carobiner::write_files(path, meta, d)
}


