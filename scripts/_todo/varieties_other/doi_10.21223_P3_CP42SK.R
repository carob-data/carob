# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# leaf_mass_area: leaf dry mass per unit of leaf area (g/m2).
# carbon_isotope_discrimination: discrimination against 13C in leaves (per mille).

carob_script <- function(path) {

"
Replication data for: Characterizing the diversity of sweetpotato through growth parameters and leaf traits: Precocity and light use efficiency as important ordination factors

The objective of this study was to assess the main factors that explain the functional diversity of eight representative sweetpotato genotypes through a multivariate ordination based on growth parameters and physiological leaf traits. Growth parameters were determined from the biomass (leaves, stems, and storage roots), dry matter fraction and canopy cover assessed in a field experiment at the Kiboko Crop Research Station (Kenya, during 2010). Physiological leaf traits were determined by leaf mass per area (LMA), N and P content in leaves, light response curve parameters and carbon discrimination assessed in potted plants at the CIP-La Molina Experimental Station (Peru, during 2016)
"

issues <- "
	Many dry weights seem to be listed under another replicate than the fresh weights.
	In six rows dry weight exceeds fresh weight; only the means per variety can be trusted.
	The coordinates of Kiboko in the paper are not possible (75 minutes) and are not used.
	The solar radiation unit is not in the codebook; MJ/m2/day is assumed from the values.
"

notes <- "
	Management of the field trial is from the paper.
	yield is the storage root weight at the last of eight harvests, 123 days after planting.
	yield_moisture is computed from the means per variety, not per plot (see issues).
	Each harvest took four plants per plot; storage roots were not weighed at the first harvests.
	Leaf traits are from a second trial, with potted plants in a screen house in Peru.
	Fertilizer P and K were given as P2O5 and K2O and are converted to P and K.
	MISSING: fertilizer and irrigation of the pot trial.
	NOT PROCESSED: light response curves, because they cannot be linked to a plant.
"

	uri <- "doi:10.21223/P3/CP42SK"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP; USDA-ARS; CATIE",
		publication = "doi:10.1016/j.sajb.2017.08.009",
		project = NA,
		design = "field: split-plot in time, 4 replicates; pots: 10 plants per variety",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;fwy_leaves;fwy_stems;fwy_storage;dmy_leaves;dmy_stems;dmy_storage;ground_cover;leaf_N;leaf_P;leaf_mass_area;carbon_isotope_discrimination",
		carob_contributor = NA,
		carob_LLM = "Claude Opus 5.6",
		carob_date = "202?-??-??",
		carob_completion = 95
	)

	f1 <- ff[basename(ff) == "Data.xls"]
	f2 <- ff[basename(ff) == "Material_list.xls"]

	r1 <- carobiner::read.excel(f1, sheet="Biomass & Coverage - Kiboko", fix_names=TRUE, na="NA")
	r2 <- carobiner::read.excel(f1, sheet="Meteorology Data - Kiboko", fix_names=TRUE)
	r3 <- carobiner::read.excel(f1, sheet="Leaf Traits Data - La Molina", fix_names=TRUE, na="NA")
	r4 <- carobiner::read.excel(f2, fix_names=TRUE)

	## field trial, Kenya
	d1 <- data.frame(
		variety = r1$Accession_Name,
		variety_code = gsub(" ", "", r1$INSTN),
		rep = as.integer(r1$REP),
		DAP = as.integer(r1$DAP),
		yield = r1$FMR * 1000,
		dry = r1$DMR * 1000
	)
	# the last harvest
	d1 <- d1[d1$DAP == max(d1$DAP), ]
	d1$harvest_days <- d1$DAP
	moist <- stats::aggregate(cbind(yield, dry) ~ variety, d1, mean)
	moist$yield_moisture <- 100 - 100 * moist$dry / moist$yield
	d1 <- merge(d1, moist[, c("variety", "yield_moisture")], by="variety")
	d1$DAP <- d1$dry <- NULL
	d1$plot_id <- paste(d1$variety, d1$rep, sep="_")
	d1$trial_id <- "Kiboko_2010"
	d1$yield_part <- "roots"
	d1$country <- "Kenya"
	d1$adm1 <- "Makueni"
	d1$location <- "Kiboko"
	d1$latitude <- -2.21
	d1$longitude <- 37.72
	d1$geo_uncertainty <- 5000
	d1$geo_source <- "LLM memory"
	d1$elevation <- 975
	d1$planting_date <- "2010-05-07"
	d1$harvest_date <- as.character(as.Date("2010-05-07") + d1$harvest_days)
	d1$row_spacing <- 100
	d1$plant_spacing <- 30
	d1$plant_density <- 10000 / (1 * 0.3)
	d1$plot_area <- 56
	d1$N_fertilizer <- 100
	d1$P_fertilizer <- 50 / 2.29
	d1$K_fertilizer <- 80 / 1.2051
	d1$fertilizer_dap <- "0;45"
	d1$irrigated <- TRUE
	d1$irrigation_method <- "sprinkler"
	d1$soil_texture <- "sandy clay loam"
	d1$soil_pH <- 8.2
	d1$soil_SOM <- 0.5

	## pot trial, Peru
	d2 <- data.frame(
		variety = r3$Accession_Name,
		variety_code = gsub(" ", "", r3$ISNTN),
		plot_id = paste(r3$Accession_Name, r3$PLANT, sep="_"),
		rep = as.integer(r3$PLANT),
		trial_id = "LaMolina_2016",
		country = "Peru",
		adm1 = "Lima",
		location = "La Molina",
		latitude = -12.0763,
		longitude = -76.9484,
		geo_uncertainty = 1000,
		geo_source = "LLM memory",
		planting_date = "2016-07-11"
	)

	d <- carobiner::bindr(d1, d2)

	pedigree <- data.frame(
		variety_code = r4$Accession_Number,
		variety_pedigree = paste(r4$Female_AcceNumb, r4$Male_AcceNumb, sep=" x ")
	)
	pedigree <- pedigree[!is.na(r4$Female_AcceNumb), ]
	d <- merge(d, pedigree, by="variety_code", all.x=TRUE)
	d <- d[order(d$trial_id, d$variety, d$rep), ]

	d$record_id <- 1:nrow(d)
	d$crop <- "sweetpotato"
	d$treatment <- d$variety
	d$geo_from_source <- FALSE
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	## repeated harvests of the field trial
	long1 <- data.frame(
		trial_id = "Kiboko_2010",
		plot_id = paste(r1$Accession_Name, r1$REP, sep="_"),
		DAP = as.integer(r1$DAP),
		date = as.character(as.Date("2010-05-07") + r1$DAP),
		fwy_leaves = r1$FML * 1000,
		fwy_stems = r1$FMS * 1000,
		fwy_storage = r1$FMR * 1000,
		dmy_leaves = r1$DML * 1000,
		dmy_stems = r1$DMS * 1000,
		dmy_storage = r1$DMR * 1000,
		ground_cover = r1$CC
	)
	## leaf traits of the potted plants
	long2 <- data.frame(
		trial_id = "LaMolina_2016",
		plot_id = paste(r3$Accession_Name, r3$PLANT, sep="_"),
		DAP = 58L,
		date = as.character(as.Date("2016-07-11") + 58),
		leaf_mass_area = r3$LMA,
		carbon_isotope_discrimination = r3$D13,
		leaf_N = r3$Npct * 10,   # % to mg/g
		leaf_P = r3$Ppct * 10
	)
	dlong <- carobiner::bindr(long1, long2)
	dlong <- merge(d[, c("trial_id", "plot_id", "record_id")], dlong, by=c("trial_id", "plot_id"))
	dlong$trial_id <- dlong$plot_id <- NULL

	wth <- data.frame(
		country = "Kenya",
		adm1 = "Makueni",
		location = "Kiboko",
		latitude = -2.21,
		longitude = 37.72,
		geo_from_source = FALSE,
		date = sprintf("%04d-%02d-%02d", r2$YYYY, r2$MM, r2$DD),
		tmax = r2$TMAX,
		tmin = r2$TMIN,
		srad = r2$SR * 1000   # MJ to kJ
	)

	carobiner::write_files(path, meta, d, long=dlong, wth=wth, issues=issues, notes=notes)
}
