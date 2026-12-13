# R script for "carob"
# license: GPL (>=3)

## ISSUES
# Birds_damage (%) contains "?" which was set to NA.
# Harvested plot areas span 0.73 to 1414 m2 (small and large on-farm plots), triggering out-of-bounds message.
#
## NEW VARIABLES
# panicle_exertion: distance from flag leaf to base of panicle, cm
# seedling_vigor: seedling vigor at 8 DAS, 1-5 scale (1=excellent, 5=bad)
# staygreen: leaf senescence at dough grain stage, 1-5 scale (1=no dead leaves, 5=>75%)
# bird_damage_pct: visual estimate of grain loss due to birds, %
# midge_damage_pct: visual estimate of aborted grains due to sorghum midge, %
# threshing_percentage: grain weight as percentage of panicle weight, %
# grain_number_per_panicle: estimated number of grains per panicle
# head_density: harvested panicles per hectare, panicles/ha
#
## NEW VALUES
# pest_species: Stenodiplosis sorghicola
#
## MISSING
# irrigated, N_fertilizer, P_fertilizer, K_fertilizer


carob_script <- function(path) {

"
Phenotypic dataset for evaluation of sorghum varieties in Nicaragua (Cirad-Ciat project 2002-2008)

Phenotypic dataset of all the evaluation trials of diverse sorghum varieties carried out in Nicaragua from 2002 to 2008 in the framework of the joint Cirad-Ciat project. This dataset include trials managed on-station and on-farm trials
"

	uri <- "doi:10.18167/DVN1/TGNXQV"
	group <- "varieties_sorghum"
	ff  <- carobiner::get_data(uri, path, group)
	
	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIRAD",
		publication = "doi:10.1017/S001447970999041X",
		project = "Cirad-Ciat project 2002-2008",
		carob_effort = NA,
		carob_date = "2026-04-23",
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety;intercrops",
		response_vars = "yield;fwy_residue;plant_height;flowering_days;seed_weight;disease_severity", 
		carob_contributor = "Cedric Ngakou",
		carob_completion = 100,	
		notes = NA
	)
	

	f1 <- ff[basename(ff) == "phenotypic_evaluation_of_grain_and_dual-purpose_sorghum_varieties_in_Nicaragua_PPB_project_2002-2008_V2_mars2026.csv"]

	r1 <- read.csv(f1, sep = ";", na.strings = c("", "NA"))
	
	traits <- paste(
		ifelse(is.na(r1$sorghum.type), "", paste0("type=", r1$sorghum.type)),
		ifelse(is.na(r1$trial_treatment), "", paste0("role=", r1$trial_treatment)),
		ifelse(is.na(r1$country_origin), "", paste0("origin=", r1$country_origin)),
		sep = "; "
	)
	traits <- gsub("(^; |; $)", "", gsub("(; )+", "; ", traits))
	traits[!nzchar(traits)] <- NA

	d1 <- data.frame(
	   trial_id = trimws(r1$trial_code),
	   loc_key = tolower(trimws(r1$location..secteur_commune.)),
	   location = trimws(r1$location..secteur_commune.),
	   site = carobiner::fix_name(gsub("_", " ", trimws(r1$location2..comarca.)), "title"),
	   rain = r1$rainfall_amount.season..mm.,
	   elevation = r1$altitude..m.,
	   soil_texture = ifelse(grepl("clay \\(se encharca=", r1$soil_type), "clay",
	                  ifelse(grepl("sandy", r1$soil_type), "sand", r1$soil_type)) ,
	   intercrops = ifelse(grepl("asocio con maiz", r1$cropping_system), "maize", "none") ,
	   rep = as.integer(r1$rep),
	   block_id = as.character(r1$block),
	   plot_id = as.character(r1$plot_number),
	   variety = trimws(r1$genotype_name),
	   variety_traits = traits,
	   treatment = trimws(r1$genotype_name),
	   planting_date = r1$sowing_date,
	   harvest_date = r1$harvest_date,
	   flowering_date = as.character(as.Date(r1$flowering_date, "%d/%m/%y")),
	   flowering_days = r1$days_to_flowering,
	   disease = ifelse(is.na(r1$leaf_diseases_severity...1.9.scale.), NA, "leaf diseases"),
	   disease_severity = as.character(r1$leaf_diseases_severity...1.9.scale.),
	   severity_scale = ifelse(!is.na(r1$leaf_diseases_severity...1.9.scale.) | !is.na(r1$midge_severity..1.9.scale.), "1-9", NA),
	   pest_species = ifelse(!is.na(r1$midge_damage....) | !is.na(r1$midge_severity..1.9.scale.), "Stenodiplosis sorghicola", NA),
	   pest_severity = as.character(r1$midge_severity..1.9.scale.),
	   midge_damage_pct = r1$midge_damage....,
	   plant_height = r1$plant_height..cm.,
	   panicle_length = r1$panicle_lenght..cm.,
	   panicle_exertion = r1$panicle_exertion..cm.,
	   stalk_lodging = ifelse(is.na(r1$plant.lodging....of.lodged.plants.), NA, paste0(r1$plant.lodging....of.lodged.plants., "%")),
	   seedling_vigor = r1$seedling_vigor..scale.1.5.,
	   staygreen = r1$staygreen_dough.grain_stage..1.5.scale.,
	   bird_damage_pct = as.numeric(ifelse(r1$Birds_damage.... == "?", NA, r1$Birds_damage....)),
	   plot_area = r1$harvested_area..m..,
	   plant_density = ifelse(r1$harvested_area..m.. > 0, 10000 * r1$harvested_plant_number_per_plot / r1$harvested_area..m.., NA),
	   head_density = r1$panicle_number_m. * 10000,
	   threshing_percentage = r1$threshing_percent....,
	   grain_moisture_harvest = r1$grain_moisture_content_harvest.time....,
	   yield_moisture = 14,
	   yield_isfresh = FALSE,
	   yield = r1$grain_yield_14...kg.ha.,
	   seed_weight = r1$X1000_kernel_weight..g.,
	   fwy_residue = r1$Fresh_Stover._yield..t.ha.*1000,
	   country = "Nicaragua",
	   on_farm = r1$trial_type != "experimental station",
	   is_survey = FALSE,
	   crop = "sorghum", 
	   yield_part = "grain",
	   geo_from_source = FALSE
	)

	### Fixing dates
	d1$planting_date <- gsub("mai", "05", d1$planting_date)
	d1$planting_date <- gsub("juin", "06", d1$planting_date)
	d1$planting_date <- gsub("août", "08", d1$planting_date)
	d1$planting_date <- gsub("sept\\.", "09", d1$planting_date)
	d1$planting_date <- gsub("-", "/", d1$planting_date)
	d1$planting_date <- gsub("/03$", "/2003", d1$planting_date)
	d1$planting_date <- gsub("/04$", "/2004", d1$planting_date)	
	d1$planting_date <- as.character(as.Date(d1$planting_date, "%d/%m/%Y"))

	for (y in 2:9) {
		d1$harvest_date <- gsub(paste0("/0", y, "$"), paste0("/200", y), d1$harvest_date)	
	}
	d1$harvest_date <- as.character(as.Date(d1$harvest_date, "%d/%m/%Y"))
	
	### Adding department (adm1), municipality (adm2), and coordinates matching raw latitudes
	geo <- data.frame(
	   loc_key = c("san-dionisio", "ciudad dario", "unile_somoto", "somoto",
	               "cayantu_totogalpa", "santo-domingo_totogalpa", "hornito_totogalpa", "cuje_totogalpa",
	               "la manzana_san lucas", "palacaguina", "pueblo-nuevo", "condega",
	               "villa-nueva", "somotillo", "ceo_posoltega", "cnia_managua", "diriamba", "la_conquista"),
	   adm1 = c("Matagalpa", "Matagalpa", "Madriz", "Madriz",
	            "Madriz", "Madriz", "Madriz", "Madriz",
	            "Madriz", "Madriz", "Estelí", "Estelí",
	            "Chinandega", "Chinandega", "Chinandega", "Managua", "Carazo", "Carazo"),
	   adm2 = c("San Dionisio", "Ciudad Darío", "Somoto", "Somoto",
	            "Totogalpa", "Totogalpa", "Totogalpa", "Totogalpa",
	            "San Lucas", "Palacagüina", "Pueblo Nuevo", "Condega",
	            "Villanueva", "Somotillo", "Posoltega", "Managua", "Diriamba", "La Conquista"),
	   longitude = c(-85.850, -86.124, -86.585, -86.582,
	                 -86.493, -86.493, -86.409, -86.494,
	                 -86.611, -86.406, -86.480, -86.396,
	                 -86.818, -86.905, -86.982, -86.158, -86.239, -86.193),
	   latitude = c(12.760, 12.731, 13.450, 13.481,
	                13.564, 13.531, 13.568, 13.564,
	                13.425, 13.456, 13.380, 13.365,
	                12.965, 13.044, 12.545, 12.142, 11.858, 11.734)
	)
	
	d <- merge(d1, geo, by = "loc_key", all.x = TRUE)
	d$loc_key <- NULL

	carobiner::write_files(path, meta, d)
}


