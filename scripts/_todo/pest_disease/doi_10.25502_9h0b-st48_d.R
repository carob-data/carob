# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# insecticide_dose: dose level of the neem seed oil ("dose 1", "dose 2", "dose 3"; the concentrations are not given)
# plant_number: number of the sampled plant within the plot
# leaf_number: number of leaves of the sampled plant
# leaf_position: position of the sampled leaves ("outer" or "inner")
# pest_stage: life stage or form of the pest ("larva", "pupa", "apterous", "alate")

## NEW VALUES
# insect_species: spider; syrphid; entomopathogen

carob_script <- function(path) {

"
Effect of neem seed oil at different doses on insect pests of cabbage

Prelinimary testing of plant extracts as insecticides in organic cultivation
"

issues <- "
	The concentrations of neem seed oil doses 1, 2 and 3 are not in the dataset.
	The scoring scales are not described. Aphid scores go from 1 to 5; 1 appears to mean no aphids.
	The exact location is not given; the coordinates of the IITA station at Nkolbisson are used.
	The unit of the entomopathogen counts is not clear; most are 0, but some are 100 to 1100.
	There is no yield.
"

notes <- "
	Missing: yield, yield_moisture, irrigated, planting_date, harvest_date, N_fertilizer, P_fertilizer, K_fertilizer
	There is one record per plot; the weekly observations of 5 plants per plot are in the long table.
	The 29 rows without any observation (kale, control, block 4, from week 4) are not in the long table.
	SN 59 was plant 1 for a second time; changed to the missing plant 4.
	SN 1571 and 1576 (both plant 1) are now dose 3 and 2, like the four plants after them; dose 1 had 6 plants.
	Natural enemies (spiders, syrphids, entomopathogens) are in insect_species and insect_abundance.
	Not processed: the totals (Tot, InTot, IncTot) and the 0/1 incidence columns, computed from the other columns.
"

	uri <- "doi:10.25502/9h0b-st48/d"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "Enhancing horticultural productivity, incomes and livelihoods through integrated management of aphid pests on vegetables in sub-Saharan Africa",
		design = "4 blocks; 2 crops x 4 neem seed oil doses (including zero); 5 plants per plot sampled weekly",
		data_type = "experiment",
		treatment_vars = "crop;insecticide_product;insecticide_dose",
		response_vars = "pest_incidence;pest_severity;insect_abundance",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
	)

	f <- ff[basename(ff) == "effect-of-neem-seed-oil-at-different-doses-on-insect-pests-of-cabbage.csv"]
	# the column names have accents, therefore columns 11 to 39 are used by position
	r <- read.csv(f, fileEncoding="latin1")

	crop <- c("chou" = "cabbage", "kale" = "kale")[trimws(r$culture)]
	dose <- trimws(r$pesticides)
	dose[!grepl("dose", dose)] <- "control"
	dose[r$SN == 1571] <- "dose 3"
	dose[r$SN == 1576] <- "dose 2"
	plant <- r$no_de_plante
	plant[r$SN == 59] <- 4

	plot_id <- paste(crop, dose, r$bloc, sep = "_")

	d <- unique(data.frame(
		plot_id = plot_id,
		crop = crop,
		treatment = ifelse(dose == "control", "control", paste("neem seed oil", dose)),
		insecticide_used = dose != "control",
		insecticide_product = ifelse(dose == "control", "none", "margosa oil"),
		insecticide_dose = ifelse(dose == "control", "none", dose),
		block_id = as.character(r$bloc),
		rep = r$bloc
	))
	d$record_id <- 1:nrow(d)

	d$trial_id <- "1"
	d$country <- "Cameroon"
	d$adm1 <- "Centre"
	d$location <- "Nkolbisson"
	d$latitude <- 3.86318
	d$longitude <- 11.46177
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 5000
	d$geo_source <- "IITA station at Nkolbisson"
	d$yield_part <- "leaves"
	d$OM_used <- TRUE
	d$OM_type <- "poultry manure"
	d$on_farm <- NA
	d$is_survey <- FALSE
	d$stress <- "pests"

	stage <- substr(trimws(r$stade_dvlpt), 1, 1)
	base <- data.frame(
		record_id = d$record_id[match(plot_id, d$plot_id)],
		date = as.character(as.Date(r[[2]], "%d/%m/%Y")),
		growth_stage = c("v" = "vegetative", "m" = "mature", "f" = "head formation")[stage],
		plant_number = as.integer(plant),
		leaf_number = r$nbre_de_feuilles
	)

	# what is in columns 11 to 39 of the raw data
	obs <- data.frame(
		column = 11:39,
		type = c(rep("score", 7), rep("count", 4), "enemy", "enemy", rep("count", 3), "enemy",
			rep("score", 4), rep("count", 4), "enemy", "enemy", "count", "enemy"),
		species = c("Hellula", "Plutella", "aphid", "turnip aphid", "turnip aphid", "cabbage aphid", "cabbage aphid",
			"Plutella", "Plutella", "Hellula", "whitefly", "spider", "syrphid", "Spodoptera", "snail", "looper", "entomopathogen",
			"turnip aphid", "turnip aphid", "cabbage aphid", "cabbage aphid",
			"Plutella", "Plutella", "Hellula", "whitefly", "spider", "syrphid", "looper", "entomopathogen"),
		leaf_position = c(NA, NA, NA, rep("outer", 14), rep("inner", 12)),
		pest_stage = c(NA, NA, NA, "apterous", "alate", "apterous", "alate",
			"larva", "pupa", "larva", NA, NA, "larva", "larva", NA, "larva", NA,
			"apterous", "alate", "apterous", "alate",
			"larva", "pupa", "larva", NA, NA, "larva", "larva", NA)
	)

	dd <- vector("list", nrow(obs))
	for (i in 1:nrow(obs)) {
		x <- data.frame(base, leaf_position = obs$leaf_position[i], pest_stage = obs$pest_stage[i])
		value <- r[[obs$column[i]]]
		if (obs$type[i] == "score") {
			x$pest_species <- obs$species[i]
			x$pest_severity <- as.character(value)
			x$severity_scale <- "1-5"
		} else if (obs$type[i] == "count") {
			x$pest_species <- obs$species[i]
			x$pest_incidence <- value
		} else {
			x$insect_species <- obs$species[i]
			x$insect_abundance <- as.character(value)
		}
		dd[[i]] <- x[!is.na(value), ]
	}
	dd <- do.call(carobiner::bindr, dd)

	carobiner::write_files(path, meta, d, long=dd, issues = issues, notes = notes)
}
