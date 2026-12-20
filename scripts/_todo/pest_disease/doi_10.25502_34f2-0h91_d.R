# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# trial_year: trial year (2023 or 2024)
# plant_number: individual plant number (1-12) within each block x treatment plot
# root_number: number of harvested fresh cassava roots per plant (count/plant)
# root_weight: fresh cassava root weight per plant (g/plant)
# months_after_planting: observation time in months after planting (1-6) in the long table
# insect_stage: whitefly life stage (adult or nymph) in the long table

carob_script <- function(path) {

"
Efficacy of botanical oils and cutting dipping in insecticides for control of cassava Bemisia tabaci whitefly

The project evaluated efficacy of crude formulation of neem oil, commercial neem oil in combination with cutting dipping in insecticides solutions for control of whiteflies in cassava.
"

	issues <- "
	Exact trial station (e.g. Chambezi/Bagamoyo vs Dar es Salaam) and planting/harvest dates, variety, spacing need confirmation from Issa et al. (2025, doi:10.1111/jen.70046).
	2023 Month is coded 1-6 without \"MAP\"; treated as months_after_planting matching 2024 (\"1MAP\"-\"6MAP\") — confirm from the paper.
	Root_weight is fresh g/plant with no plant spacing, so it cannot yet be converted to yield (kg/ha).
	"

	notes <- "
	Missing: yield, yield_moisture, N_fertilizer, P_fertilizer, K_fertilizer, irrigated, planting_date, harvest_date
	Two-year cassava whitefly (Bemisia tabaci) management trials (2023–2024; 4 blocks, 12 plants/plot) evaluating neem oil foliar sprays and Mandiplus cutting dip (Issa et al. 2025, doi:10.1111/jen.70046).
	In 2024-whitefly-virus.csv, Block and Treatment headers are swapped relative to the other three files; corrected here.
	All 384 plants preserved in d with per-plant root harvest data; long dd holds monthly adult/nymph counts and 1-5 CMD/CBSD severity scores.
	Georeferenced to Dar es Salaam (data dictionary coverage); CKAN country-centroid coverage not used.
	Not processed: data_dictionary.csv: column documentation only.
	"

	uri <- "doi:10.25502/34f2-0h91/d"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA; Keele",
		publication = "doi:10.1111/jen.70046",
		project = "Novel botanical formulations for control of virus vectors",
		design = "RCBD; 4 blocks; neem oil foliar sprays and insecticide/fungicide cutting dip (Mandiplus)",
		data_type = "experiment",
		treatment_vars = "insecticide_used;insecticide_product;fungicide_used;fungicide_product;seed_treatment",
		response_vars = "pest_incidence;disease_severity;root_weight;root_number",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 85,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "2023-whitefly-virus.csv"]
	f2 <- ff[basename(ff) == "2023-root-yield.csv"]
	f3 <- ff[basename(ff) == "2024-whitefly-virus.csv"]
	f4 <- ff[basename(ff) == "2024-root-yield.csv"]
	r1 <- read.csv(f1, check.names=FALSE)
	r2 <- read.csv(f2, check.names=FALSE)
	r3 <- read.csv(f3, check.names=FALSE)
	r4 <- read.csv(f4, check.names=FALSE)

	align_trt <- function(x) {
		x <- trimws(x)
		x[tolower(x) == "control"] <- "control"
		x[x == "TopNeem"] <- "TopNeem Ultra"
		x[x %in% c("EthaNeem", "EthanolNeem", "Ethanol-Neem")] <- "Ethanol Neem"
		x[x == "Mandiplus+Ethanol-Neem"] <- "Mandiplus & Ethanol Neem"
		x
	}

	make_plants <- function(y, year) {
		trt <- align_trt(y$Treatment)
		# Active ingredients per Issa et al. (2025, doi:10.1111/jen.70046):
		# TopNeem Ultra / Ethanol Neem = neem (margosa) oil foliar spray;
		# Mandiplus cutting dip = thiamethoxam + fludioxonil + metalaxyl-M (mapped to metalaxyl)
		has_neem <- trt %in% c("TopNeem Ultra", "Ethanol Neem", "Mandiplus & Ethanol Neem")
		has_mandi <- trt %in% c("Mandiplus", "Mandiplus & Ethanol Neem")
		ins_prod <- ifelse(has_mandi & has_neem, "thiamethoxam;margosa oil",
			ifelse(has_mandi, "thiamethoxam",
				ifelse(has_neem, "margosa oil", "none")))
		data.frame(
			trial_year = as.integer(year),
			trial_id = paste("Dar_es_Salaam", year, sep="_"),
			block_id = as.character(y$Block),
			treatment = trt,
			plant_number = as.integer(y$Plant),
			insecticide_used = has_neem | has_mandi,
			insecticide_product = ins_prod,
			fungicide_used = has_mandi,
			fungicide_product = ifelse(has_mandi, "fludioxonil;metalaxyl", "none"),
			seed_treatment = ifelse(has_mandi, "Mandiplus (thiamethoxam; fludioxonil; metalaxyl-M) cutting dip", "none"),
			root_number = as.integer(y$Root_numbers),
			root_weight = as.numeric(y$Root_weight)
		)
	}

	d <- rbind(make_plants(r2, 2023), make_plants(r4, 2024))
	d <- d[order(d$trial_year, d$block_id, d$treatment, d$plant_number), ]
	rownames(d) <- NULL
	d$record_id <- seq_len(nrow(d))
	d$crop <- "cassava"
	d$yield_part <- "roots"
	d$yield_isfresh <- TRUE
	d$country <- "Tanzania"
	d$location <- "Dar es Salaam"
	# Georeferenced to Dar es Salaam (data dictionary coverage); 20 km city-level uncertainty
	d$latitude <- -6.7924
	d$longitude <- 39.2083
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 20000
	d$geo_source <- "Dar es Salaam (data dictionary coverage)"
	d$on_farm <- NA
	d$is_survey <- FALSE
	d$stress <- "pests;disease"

	key_d <- paste(d$trial_year, d$block_id, d$treatment, d$plant_number, sep="|")

	make_long <- function(w, year, swapped) {
		trt <- align_trt(if (swapped) w$Block else w$Treatment)
		blk <- as.character(if (swapped) w$Treatment else w$Block)
		plt <- as.integer(w$Rep)
		map_mo <- as.integer(sub("MAP$", "", trimws(as.character(w$Month))))
		rid <- d$record_id[match(paste(year, blk, trt, plt, sep="|"), key_d)]
		stopifnot(!any(is.na(rid)))

		a <- data.frame(
			record_id = rid,
			months_after_planting = map_mo,
			pest_species = "Bemisia tabaci",
			insect_stage = "adult",
			pest_incidence = as.integer(w$Whitefly_number),
			disease = NA_character_,
			disease_severity = NA_character_,
			severity_scale = NA_character_
		)
		n <- data.frame(
			record_id = rid,
			months_after_planting = map_mo,
			pest_species = "Bemisia tabaci",
			insect_stage = "nymph",
			pest_incidence = as.integer(w$Nymph_number),
			disease = NA_character_,
			disease_severity = NA_character_,
			severity_scale = NA_character_
		)
		cmd <- data.frame(
			record_id = rid,
			months_after_planting = map_mo,
			pest_species = NA_character_,
			insect_stage = NA_character_,
			pest_incidence = NA_integer_,
			disease = "cassava mosaic",
			disease_severity = as.character(w$CMD_severity),
			severity_scale = "1-5"
		)
		cbsd <- data.frame(
			record_id = rid,
			months_after_planting = map_mo,
			pest_species = NA_character_,
			insect_stage = NA_character_,
			pest_incidence = NA_integer_,
			disease = "cassava brown streak",
			disease_severity = as.character(w$CBSD_severity),
			severity_scale = "1-5"
		)
		rbind(a, n, cmd, cbsd)
	}

	# 2024 whitefly file has Block and Treatment headers swapped
	dd <- rbind(make_long(r1, 2023, swapped=FALSE), make_long(r3, 2024, swapped=TRUE))

	carobiner::write_files(path, meta, d, long=dd, issues = issues, notes = notes)
}
