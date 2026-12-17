# R script for "carob"
# license: GPL (>=3)

## NOTES
# Field evaluation of maize varieties in Sao Tome (COMPRAN / IITA). The CKAN abstract/notes field describes a parasitoid bioassay and does not match this dataset.
# Used maize-evaluation-in-sao-tome.csv; dropped 751 trailing blank rows and 10 rows that contained only ID and VARIETY with no measurements.
# YIELD (t/ha in raw file, estimated via grain-count method assuming 8 ears/m2, 90,000 kernels/bushel, 25.4 kg/bushel) was multiplied by 1000 to kg/ha.
# BLOCK is replicate (codebook). RL and STEM_LODGING are yes/no responses, not plant counts.
# Values of 0 in E_HT (5 rows), HC (5 rows), EASP (5 rows), PLASP (1 row), and RUST_PUCCINIA_POLYSORA (1 row) occur on rows with 0 harvested ears/plants or missing ear traits (scales start at 1) and were recoded to NA.
# Disease, pest, and Striga scores are stored in long; Striga is coded as a weed (weed_species = "Striga hermonthica", weed_severity).
# Cob row and longest/shortest row grain counts are kept; AVG_N_GRAINS_PER_ROW and N_GRAIN_PER_COB are derived from them and omitted.

## ISSUES
# CKAN coverage_x/y (243721, 377878) are not degrees (system unknown); São Tomé island centroid used (geo_from_source = FALSE).
# CKAN coverage dates (2025-05-27 to 2025-07-01) are not labelled as planting or harvest and were not used.
# 125 measured rows have plant/disease/pest observations but missing yield; kept as recorded.
# Termites, Striga, FAW, stem borer, ear rot and Mussidia are all 1; the codebook mixes plant counts and 1-5 scores, and gives no scale for termites, Striga and Curvularia.
# Variety names with a space instead of a hyphen harmonized (EEPVAH-53, 2016 TZE-W DT STR QPM SYN F2); LY20001-13 vs LY200001-13 left as recorded.
# plot_id not set: each row is an individual plant (PL_HARV = 1), although the codebook describes plot averages.
# BLOCK missing for 73 plants; rep NA.
# yield is estimated from one cob per plant (grain count, assuming 8 ears/m2), not a harvested plot yield.

## NEW VARIABLES
# kernel_rows: grain rows on the cob (N_ROW_PER_COB, rows/cob).
# grains_longest_row: grains on the longest cob row (N_GRAINS_LONGEST_ROW, grains/row).
# grains_shortest_row: grains on the shortest cob row (N_GRAINS_SHORTEST_ROW, grains/row).

## MISSING
# planting_date, harvest_date, yield_moisture, irrigated, on_farm, N_fertilizer, P_fertilizer, K_fertilizer.

## NOT PROCESSED
# maize-evaluation-in-sao-tome.csv, PL_HARV: plants harvested (1 per row, one 0); no plot area, so not converted to plant_density.
# maize-evaluation-in-sao-tome.csv, LAND_SIZE, HARVEST_AREA, N_EARS_HARVEST_AREA, KERNEL_SIZE, RATE_KG, RATE_TONS: constants (10000, 1, 8, 90000, 25.4, 1000) used in the grain-count yield formula.
# maize-evaluation-in-sao-tome.csv, AVG_N_GRAINS_PER_ROW, N_GRAIN_PER_COB: derived from N_ROW_PER_COB, N_GRAINS_LONGEST_ROW, and N_GRAINS_SHORTEST_ROW.
# maize-evaluation-in-sao-tome.csv, trailing unnamed columns: empty.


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
		response_vars = "yield;plant_height;ears_plant;ear_height;root_lodging;stalk_lodging;husk;aspect;ear_aspect;kernel_rows;grains_longest_row;grains_shortest_row;disease_severity;pest_severity;weed_severity",
		carob_contributor = "Stella Muthoni",
		carob_date = "2026-12-17",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 90,
		carob_effort = 1,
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
	# same variety written with a space instead of a hyphen
	variety[variety == "EEPVAH 53"] <- "EEPVAH-53"
	variety[variety == "2016 TZE W DT STR QPM SYN F2"] <- "2016 TZE-W DT STR QPM SYN F2"
	
	d <- data.frame(
		record_id = as.integer(seq_len(nrow(r))),
		trial_id = "1",
		rep = as.integer(r$BLOCK),
		variety = variety,
		treatment = variety,
		variety_type = ifelse(tolower(variety) %in% c("local", "var local"), "local", "improved"),
		variety_traits = ifelse(grepl("^CHECK", variety), "check", NA_character_),
		plant_height = as.numeric(r$PLHT),
		ears_plant = as.numeric(r$N_EARS),
		ear_height = eht,
		root_lodging = yn(r$RL),
		stalk_lodging = yn(r$STEM_LODGING),
		husk = ifelse(is.na(hc), NA_character_, as.character(hc)),
		aspect = plasp,
		ear_aspect = easp,
		# codebook: YIELD in t/ha
		yield = as.numeric(r$YIELD) * 1000,
		kernel_rows = as.numeric(r$N_ROW_PER_COB),
		grains_longest_row = as.numeric(r$N_GRAINS_LONGEST_ROW),
		grains_shortest_row = as.numeric(r$N_GRAINS_SHORTEST_ROW),
		crop = "maize",
		yield_part = "grain",
		yield_isfresh = NA,
		country = "São Tomé and Príncipe",
		location = "São Tomé",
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
			severity_scale = ifelse(col == "CURVILARIA_LUNATA", NA, "1-5"),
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
			severity_scale = ifelse(col == "TERMITES", NA, "1-5"),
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
		severity_scale = NA,                #codebook call it count and gives no scale
		pest_species = NA_character_,
		pest_severity = NA_character_,
		weed_species = "Striga hermonthica",
		weed_severity = as.character(v_str[keep_str])
	)
	long <- do.call(rbind, parts)

	carobiner::write_files(path, meta, d, long = long)
}
