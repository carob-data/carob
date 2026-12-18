# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {


"Grain yield, biomass, and nutritional values of various cropping systems tested on-station with/without fertilizer application on two soils in Zimbabwe between 2020 and 2023
  
This database contains data on grain, biomass, protein, and calorie yields from on-station trials in Zimbabwe, conducted at the Domboshava Training Centre (DTC) (17.62°S, 31.17°E) and the University of Zimbabwe farm (UZ) (17.73°S, 31.020°E), characterized by different soil types.

The trials tested maize monocropping, maize-legume rotations, and intercropping with various layouts (traditional intercropping and double-row strip cropping), with and without fertilizer application. Two contrasting legumes, cowpea and pigeon pea, were included in the cropping systems. The experiment was established during the 2019/2020 growing season, but data were collected from the 2020/21 to 2022/23 seasons to allow the rotations to develop. It was carried out under Conservation Agriculture and rainfed conditions.

The dataset is divided into three parts:
1) Field measurement, including treatments, grain yields, and crop biomass;
2) Calculations at the cropping system level (total biomass, calories, and proteins);
3) Processed data used to evaluate the stability of each cropping system, as shown in a radar plot presented in the related paper."


## Identifiers
issues <- "
	Fertilized N, P, and K rates are not in the data, so only the unfertilized treatment is set to 0.
"

notes <- "
	NOT PROCESSED
	system_data: cropping-system totals and stability calculations, not plot measurements.
"

	uri <- "doi:10.71682/10549322"
	group <- "agronomy"

## Download data 
	ff  <- carobiner::get_data(uri, path, group)

## metadata 
# change the major and minor versions if you see a warning
	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT;UZIM",
		publication = NA,
		project = NA,
		data_type = "experiment",
		treatment_vars = "crop_rotation;fertilizer_used",
		response_vars = "yield", 
		carob_completion = 100,
		carob_contributor = "Blessing Dzuda",
		carob_effort = NA,
		carob_date = "2025-08-26",
		notes = NA,
		design = NA
	)
	
## read data 

	f <- ff[basename(ff) == "Masamba et al_contrasting legumes and layouts_data.xlsx"]
	r1 <- carobiner::read.excel(f, sheet="yield_data")
	# system_data is not read; see NOT PROCESSED

## select the variables of interest and assign them to the correct name
	d <- data.frame(
	  country="Zimbabwe",
	  planting_date=as.character(as.numeric(r1$year) - 1),
	  harvest_date=as.character(r1$year),
	  location=r1$site,
	  rep=r1$rep,
	  plot_id=r1$plot,
	  crop=r1$crop,
	  crop_rotation=r1$cropping.system,
	  fertilizer_used=r1$fertilizer,
	  dmy_total=r1$biomass.kg.ha,
	  yield=r1$grain.kg.ha,
	  yield_part="grain"
)

	d$longitude <- ifelse(d$location == "DTC", 31.17, 31.020)
	d$latitude  <- ifelse(d$location == "DTC", -17.62, -17.73) 
	d$rep <- as.integer(sub(".*?(\\d+)$", "\\1", d$rep))
	d$location <- gsub("UZ","University of Zimbabwe",d$location)
	d$location <- gsub("DTC","Domboshawa Training Centre",d$location)
	d$crop_rotation <- gsub("MZ-CP","maize;cowpea",d$crop_rotation)
	d$crop_rotation <- gsub("MZ-PP","maize;pigeon pea",d$crop_rotation)
	d$crop_rotation <- gsub("MZCP2","maize_cowpea",d$crop_rotation)
	d$crop_rotation <- gsub("MZPP1|MZPP2","maize_pigeon pea",d$crop_rotation)
	d$crop_rotation <- gsub("MZ","maize",d$crop_rotation)
	d$crop <- gsub("pigeonpea","pigeon pea",d$crop)
	d$trial_id <- as.character(paste0(d$location, "_", d$planting_date))
	d$fertilizer_used <- ifelse(d$fertilizer_used=="Fert-",FALSE,TRUE)
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$irrigated <- FALSE
	d$geo_from_source <- TRUE
	d$N_fertilizer <- ifelse(d$fertilizer_used, NA_real_, 0)
	d$P_fertilizer <- ifelse(d$fertilizer_used, NA_real_, 0)
	d$K_fertilizer <- ifelse(d$fertilizer_used, NA_real_, 0)
	d$yield_moisture <- 12.5
	

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
