# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Agronomy Data, Kano, Nigeria, Under TAMASA project.

TAMASA is a 4-year project seeking to improve productivity and profitability for small-scale
maize farmers in Ethiopia, Nigeria and Tanzania.
"

notes <- "
	Iburu coordinates obtained from Google Maps (10.270535, 7.789725); Zaria from GADM 4.1 adm2.
	Gyieldtha is already in kg/ha despite column name; hi (0-1 proportion) converted to % for harvest_index.
	Topwtha equals tdmm2 * 10 (total aboveground dry matter, cobs + stems + leaves) on every row; omitted to avoid duplicating dmy_total.
	MISSING: harvest_date, yield_moisture, and N/P/K fertilizer rates not reported.
	Not processed: maize-planting-date-experiment.csv: pdatecode, cobwt, nearm2, ngrainm2, gwtm2 (quadrat grain weight), Topwtha (identical to tdmm2 * 10).
"

	uri <- "doi:10.25502/sssg-0b75/d"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "TAMASA",
		design = "Maize planting-date experiment",
		data_type = "on-farm experiment",
		treatment_vars = "planting_date;variety",
		response_vars = "yield;dmy_total;harvest_index;maturity_days",
		carob_contributor = "Stella Muthoni",
		carob_date = "2026-09-16",
		carob_completion = 80,
		carob_effort = 2
	)

	f2 <- ff[basename(ff) == "maize-planting-date-experiment.csv"]
	r2 <- read.csv(f2)

	d <- data.frame(
		plot_id = as.character(r2[["Plotno"]]),
		location = r2[["Loc"]],
		trial_id = paste0(r2[["Year"]], "_", r2[["Loc"]]),
		variety = r2[["Variety"]],
		planting_date = as.character(as.Date(r2[["PlantingDate"]], format = "%m/%d/%Y")),
		rep = as.integer(r2[["Rep"]]),
		tassling_days = r2[["DFFL"]],
		silking_days = r2[["DYSK50"]],
		asi = r2[["ASI"]],
		maturity_days = r2[["Maturity"]],
		SPAD = r2[["spadRLCC"]],
		frac_int_radiation = r2[["ipar"]] / 100,
		LAI = r2[["lai"]],
		plant_height = r2[["PLHT"]],
		ear_height = r2[["E_HT"]],
		dmy_leaves = r2[["lfwtm2"]] * 10, # g/m2 -> kg/ha (oven-dried leaves)
		dmy_stems = r2[["stwtm2"]] * 10, # g/m2 -> kg/ha (oven-dried stems)
		dmy_total = r2[["tdmm2"]] * 10, # g/m2 -> kg/ha (cobs + stems + leaves = Topwtha)
		seed_weight = r2[["swt500"]] * 2, # 500-seed -> 1000-seed
		harvest_index = r2[["hi"]] * 100, # proportion -> %
		yield = r2[["Gyieldtha"]] # already kg/ha
	)

	d$crop <- "maize"
	d$country <- "Nigeria"

	# Iburu location searched on Google Maps: 10.270535, 7.789725
	d$adm1 <- "Kaduna"
	d$longitude <- ifelse(d$location == "Zaria", 7.7143, 7.789725)
	d$latitude <- ifelse(d$location == "Zaria", 11.0231, 10.270535)
	d$geo_uncertainty <- ifelse(d$location == "Zaria", 16966, NA)
	d$geo_source <- ifelse(d$location == "Zaria", "GADM 4.1, adm2", "Google Maps")
	d$geo_from_source <- FALSE
	d$is_survey <- FALSE
	d$on_farm <- TRUE
	d$irrigated <- FALSE
	d$yield_part <- "grain"
	d$yield_isfresh <- NA

	carobiner::write_files(path, meta, d, notes=notes)
}
