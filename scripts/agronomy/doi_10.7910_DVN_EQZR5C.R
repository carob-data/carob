# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"International Maize and Wheat Improvement Center (CIMMYT); Zambian Agriculture Research Institute (ZARI), 2021, Pigeonpea Ratooning Trial Under Conservation Agriculture, 2020"

issues <- "
	Fertilizer rates assume 100 kg/ha D-compound and 100 kg/ha urea without a documented source.
"

notes <- "
	Yield moisture and yield_isfresh are not reported in the dataset.
"

	uri <- "doi:10.7910/DVN/EQZR5C"
	group <- "agronomy"

	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT;ZARI",
		publication= NA,
		project="AfricaRISING",
		response_vars = "yield",
		treatment_vars = "intercrops; crop_rotation",
		data_type= "on-station experiment",
		carob_contributor= "Shumirai Manzvera",
		carob_effort = NA,
		carob_date="2024-02-29",
		carob_modified_by = "Siyabusa Mkuhlani",
		carob_last_modified = "2024-07-07"
	)
	
	f <- ff[basename(ff) == "AR_ZAM_CIMMYT_ratooning_onstation_2020.csv"]
	r <- read.csv(f)
	
	d <- data.frame(
		trial_id = (paste0(r$Location, r$Year)), 
		crop=r$Crop, 
		treatment=r$Intercropstrategy,
		rep=r$Rep,
		dmy_residue=r$biomass,
		yield=r$grainyield,
		country = r$Country,
		adm2 = r$District,
		location=r$Location,
		planting_date = as.character(r$Year),
		yield_part = "grain",
		longitude = 32.6447,
		latitude = -13.64451,
		geo_from_source = FALSE
	)

	# Correct crop names
	d$crop <- carobiner::replace_values(d$crop, "pigeonpea", "pigeon pea")
	d$yield_part <- ifelse(d$crop == "pigeon pea", "seed", "grain")

	## Add cropping systems information
	is_rot <- grepl("rotation", d$treatment, ignore.case=TRUE)
	is_ic <- grepl("Mz/Pp", d$treatment, ignore.case=TRUE)
	d$crop_rotation <- ifelse(is_rot, "maize;pigeon pea", "none")
	d$intercrops <- ifelse(is_ic, ifelse(d$crop == "maize", "pigeon pea", "maize"), "none")
		
## about the data
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$irrigated <- FALSE

## Fertilizers
	d$fertilizer_type <- "D-compound;urea"
	d$N_fertilizer <- (10/100 * 100) + 46
	d$P_fertilizer <- (20/100 * 100) * 0.437
	d$K_fertilizer <- (10/100 * 100) * 0.83

	carobiner::write_files(meta, d, path=path, issues=issues, notes=notes)
}


