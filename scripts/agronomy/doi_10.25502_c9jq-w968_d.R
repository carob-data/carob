# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Cassava storage root yield as affected by planting stake orientation, and variety in two sites in SW Nigeria

An on-station trial at IITA's Ibadan station, Nigeria, testing cassava
planting stake orientation (horizontal, buried 5-7cm; slanted, ~45 degrees;
vertical, ~90 degrees) and variety (TME419 vs TMS0581), across two site x
season combinations (WB_East 2018, WB_West 2019), 3-4 replicates. Stem
counts were tracked from 1 to 11 months after planting (WB_East only), with
survival, root counts, and fresh/dry root yield recorded at final harvest.
"

notes <- "
	Experiment 3 of three in Hauser et al. 2025 (doi:10.29328/journal.jpsp.1001148); coordinates, planting/harvest dates, and 13 MAP harvest timing confirmed from publication.
	Stem density over time (stems/m2 -> stems/ha) is stored in the long table (record_id, DAP, stem_density).
	N, P, K fertilizer rates and irrigation status are not reported in the dataset.
"

	uri <- "doi:10.25502/c9jq-w968/d"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = "10.29328/journal.jpsp.1001148",
		project = "ACAI",
		design = "RCBD (2x3 factorial)",
		data_type = "on-station experiment",
		treatment_vars = "variety;stake_orientation",
		response_vars = "yield;dmy_storage;plant_density;storage_density",
		carob_contributor = "Stella Muthoni",
		carob_date = "2026-07-20",
		carob_completion = 75,
		carob_effort = 2
	)

	f1 <- ff[basename(ff) == "staggered-planting-stake-orientation-expt-3.csv"]
	r1 <- read.csv(f1, na.strings="nd")
	r1 <- r1[!is.na(r1$ID) & r1$ID != "", ]

	d <- data.frame(
		trial_id = r1$Site,
		rep = as.integer(r1$rep),
		country = "Nigeria",
		adm1 = "Oyo",
		adm2 = "Ibadan",
		location = "IITA HQ, Ibadan",
		site = r1$Site, # WB_East / WB_West - specific field within the IITA station
		on_farm = FALSE,
		is_survey = FALSE,
		crop = "cassava",
		variety = r1$variety,
		treatment = paste(r1$variety, r1$orientation),
		stake_orientation = r1$orientation,
		seed_density = 12500, # 30 planted stakes / 24 m2 net plot (1.0 x 0.8 m), confirmed by plants_m2_at_harvest / (Perc_survival / 100)
		plant_density = r1$plants_m2_at_harvest * 10000, # plants/m2 -> plants/ha
		yield = r1$useful_fresh_root_yield_Mg_ha * 1000,
		yield_part = "roots",
		yield_moisture = (1 - r1$ppt_root_DM) * 100,
		dmy_storage = r1$useful_dry_root_yield_Mg_ha * 1000,
		storage_density = r1$no_useful_roots_m2 * 10000
	)

	# Coordinates and dates confirmed from Hauser et al. 2025
	i <- d$site == "WB_East"
	d$longitude <- ifelse(i, 3.88401, 3.88285)
	d$latitude <- ifelse(i, 7.48882, 7.48907)
	d$geo_from_source <- TRUE
	d$planting_date <- ifelse(i, "2018-11-09", "2019-04-01")
	d$harvest_date <- ifelse(i, "2020-01-15", "2020-04-01")
	d$record_id <- seq_len(nrow(d))

	sdens <- r1[, grepl("stems_m2_", names(r1))] * 10000 # stems/m2 -> stems/ha
	dnms <- names(sdens)
	sdens$record_id <- d$record_id
	dlong <- reshape(sdens, varying = dnms, v.names = "stem_density",
		times = dnms, timevar = "DAP", direction = "long")
	dlong$DAP <- gsub("stems_m2_|map", "", dlong$DAP)
	dlong$DAP <- gsub("at_harvest", "13", dlong$DAP) # 13 MAP confirmed from publication
	dlong$DAP <- as.integer(as.numeric(dlong$DAP) * 30.4)
	dlong$id <- NULL
	dlong <- dlong[!is.na(dlong$stem_density), c("record_id", "DAP", "stem_density")]

	carobiner::write_files(path, meta, d, long=dlong, notes=notes)
}
