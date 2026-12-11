# R script for "carob"
# license: GPL (>=3)

## NOTES
# Field evaluation of maize varieties in Sao Tome (COMPRAN / IITA). The CKAN abstract/notes field describes a parasitoid bioassay and does not match this dataset.
# Used maize-evaluation-in-sao-tome.csv; dropped 751 trailing blank rows and 10 rows that contained only ID and VARIETY with no measurements.
# YIELD (t/ha in raw file, estimated via grain-count method assuming 8 ears/m2, 90,000 kernels/bushel, 25.4 kg/bushel) was multiplied by 1000 to kg/ha.
# BLOCK is replicate (codebook). RL and STEM_LODGING are yes/no responses, not plant counts.
# Values of 0 in E_HT (5 rows), HC (5 rows), EASP (5 rows), PLASP (1 row), and RUST_PUCCINIA_POLYSORA (1 row) occur on rows with 0 harvested ears/plants or missing ear traits (scales start at 1) and were recoded to NA.
# Disease, pest, and Striga scores (1-5 in codebook) are stored in long; Striga is coded as a weed (weed_species = "Striga hermonthica", weed_severity).
# Cob row and longest/shortest row grain counts are kept; AVG_N_GRAINS_PER_ROW and N_GRAIN_PER_COB are derived from them and omitted.

## ISSUES
# No site name, exact coordinates, planting date, harvest date, fertilizer rates, irrigation, on_farm status, or yield moisture in the file. CKAN coverage_x/coverage_y (243721, 377878) are projected coordinates, not degrees; assigned Sao Tome island centroid (0.24, 6.61, geo_from_source = FALSE).
# Country name "Sao Tome and Principe" matches terminag values_country.csv (ASCII), whereas GADM uses "São Tomé and Príncipe", causing a diacritic mismatch in check_lonlat even though (6.61, 0.24) is on Sao Tome island.
# CKAN coverage dates (2025-05-27 to 2025-07-01) are not labelled as planting or harvest and were not used.
# About 125 measured rows have plant/disease/pest observations but missing yield; kept as recorded.
# Striga, FAW, termite, stem borer, ear rot, and Mussidia columns are almost all a single value (1) where recorded; codebook mixes plant counts and 1-5 scores.
# Some variety names repeat with minor spelling/hyphen differences (e.g. "EEPVAH-53" vs "EEPVAH 53", "LY20001-13" vs "LY200001-13"); left as recorded.

## NEW VARIABLES
# kernel_rows_: grain rows on the cob (N_ROW_PER_COB, rows/cob).
# grains_longest_row_: grains on the longest cob row (N_GRAINS_LONGEST_ROW, grains/row).
# grains_shortest_row_: grains on the shortest cob row (N_GRAINS_SHORTEST_ROW, grains/row).

## MISSING
# planting_date, harvest_date, yield_moisture, irrigated, on_farm, N_fertilizer, P_fertilizer, K_fertilizer.

## NOT PROCESSED
# maize-evaluation-in-sao-tome.csv, PL_HARV, N_EARS: per-plot/per-plant harvest counts (PL_HARV is only 0 or 1, N_EARS is 0-3); plot area is unknown so not converted to plant_density or cob_density.
# maize-evaluation-in-sao-tome.csv, LAND_SIZE, HARVEST_AREA, N_EARS_HARVEST_AREA, KERNEL_SIZE, RATE_KG, RATE_TONS: constants (10000, 1, 8, 90000, 25.4, 1000) used in the grain-count yield formula.
# maize-evaluation-in-sao-tome.csv, AVG_N_GRAINS_PER_ROW, N_GRAIN_PER_COB: derived from N_ROW_PER_COB, N_GRAINS_LONGEST_ROW, and N_GRAINS_SHORTEST_ROW.
# maize-evaluation-in-sao-tome.csv, trailing unnamed columns: empty.
# data_dictionary.csv: codebook used to interpret columns.


carob_script <- function(path) {

"
Evaluation of improved varieties of maize for the enhancement of agricultural productivity and food security in São Tomé

Bioassay of parasitoids (natural enemies) of armyworms host range for biological control.
"

	uri <- "doi:10.25502/7gre-fk02/d"
	group <- "varieties_maize"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "Commercialization, Agricultural Production Nutrition Project (COMPRAN)",
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;plant_height;ear_height;root_lodging;stalk_lodging;husk;aspect;ear_aspect;kernel_rows_;grains_longest_row_;grains_shortest_row_;disease_severity;pest_severity;weed_severity",
		carob_contributor = NA,
		carob_date = "2026-12-10",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 75,
		carob_effort = 0,
		notes = NA
	)

	f <- ff[basename(ff) == "maize-evaluation-in-sao-tome.csv"]
	r <- read.csv(f, check.names = FALSE, na.strings = c("", "NA"))
	r <- r[, nzchar(names(r)), drop = FALSE]
	r <- r[!is.na(r$ID), ]

	# drop rows with only ID and VARIETY (no measurements recorded)
	mcols <- setdiff(names(r), c("ID", "VARIETY"))
	has_meas <- apply(r[, mcols, drop = FALSE], 1, function(z) any(!is.na(z) & trimws(as.character(z)) != ""))
	r <- r[has_meas, ]

	yn <- function(x) {
		z <- tolower(trimws(as.character(x)))
		z[is.na(x) | z == ""] <- NA_character_
		z
	}

	# recode 0 to NA where 0 marks missing/no-ear on 1-5 scales or height (verified in raw CSV)
	eht <- as.numeric(r$E_HT)
	eht[eht == 0] <- NA_real_
	hc <- as.numeric(r$HC)
	hc[hc == 0] <- NA_real_
	plasp <- as.numeric(r$PLASP)
	plasp[plasp == 0] <- NA_real_
	easp <- as.numeric(r$EASP)
	easp[easp == 0] <- NA_real_

	variety <- trimws(as.character(r$VARIETY))
	d <- data.frame(
		record_id = as.integer(seq_len(nrow(r))),
		trial_id = "1",
		plot_id = as.character(r$ID),
		rep = as.integer(r$BLOCK),
		variety = variety,
		treatment = variety,
		variety_type = ifelse(tolower(variety) %in% c("local", "var local"), "local", "improved"),
		variety_traits = ifelse(grepl("^CHECK", variety), "check", NA_character_),
		plant_height = as.numeric(r$PLHT),
		ear_height = eht,
		root_lodging = yn(r$RL),
		stalk_lodging = yn(r$STEM_LODGING),
		husk = ifelse(is.na(hc), NA_character_, as.character(hc)),
		aspect = plasp,
		ear_aspect = easp,
		# codebook: YIELD in t/ha
		yield = as.numeric(r$YIELD) * 1000,
		kernel_rows_ = as.numeric(r$N_ROW_PER_COB),
		grains_longest_row_ = as.numeric(r$N_GRAINS_LONGEST_ROW),
		grains_shortest_row_ = as.numeric(r$N_GRAINS_SHORTEST_ROW),
		crop = "maize",
		yield_part = "grain",
		yield_isfresh = NA,
		country = "Sao Tome and Principe",
		location = "Sao Tome",
		latitude = 0.24,
		longitude = 6.61,
		geo_from_source = FALSE,
		geo_uncertainty = 25000,
		geo_source = "Sao Tome island centroid",
		is_survey = FALSE
	)

	# build long table for diseases, pests, and Striga (as weed)
	dis_map <- c(
		RUST_PUCCINIA_POLYSORA = "rust",
		MAIZE_STREAK_VIRUS = "maize streak virus",
		CURVILARIA_LUNATA = "curvularia leaf spot",
		BLIGHT = "maize leaf blight",
		GLS = "gray leaf spot",
		E_ROT = "ear rot"
	)
	pest_map <- c(
		TERMITES = "termites",
		FAW = "Spodoptera frugiperda",
		STEM_BORER = "stem borer",
		MUSSIDIA = "Mussidia nigrivenella"
	)

	parts <- list()
	for (col in names(dis_map)) {
		v <- as.numeric(r[[col]])
		if (col == "RUST_PUCCINIA_POLYSORA") v[v == 0] <- NA_real_
		keep <- !is.na(v)
		parts[[length(parts) + 1L]] <- data.frame(
			record_id = d$record_id[keep],
			disease = dis_map[[col]],
			disease_severity = as.character(v[keep]),
			severity_scale = "1-5",
			pest_species = NA_character_,
			pest_severity = NA_character_,
			weed_species = NA_character_,
			weed_severity = NA_character_
		)
	}
	for (col in names(pest_map)) {
		v <- as.numeric(r[[col]])
		keep <- !is.na(v)
		parts[[length(parts) + 1L]] <- data.frame(
			record_id = d$record_id[keep],
			disease = NA_character_,
			disease_severity = NA_character_,
			severity_scale = "1-5",
			pest_species = pest_map[[col]],
			pest_severity = as.character(v[keep]),
			weed_species = NA_character_,
			weed_severity = NA_character_
		)
	}
	v_str <- as.numeric(r$WEED_STRIGA_HERMONTHICA)
	keep_str <- !is.na(v_str)
	parts[[length(parts) + 1L]] <- data.frame(
		record_id = d$record_id[keep_str],
		disease = NA_character_,
		disease_severity = NA_character_,
		severity_scale = "1-5",
		pest_species = NA_character_,
		pest_severity = NA_character_,
		weed_species = "Striga hermonthica",
		weed_severity = as.character(v_str[keep_str])
	)
	long <- do.call(rbind, parts)

	carobiner::write_files(path, meta, d, long = long)
}
